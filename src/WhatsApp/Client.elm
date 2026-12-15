module WhatsApp.Client exposing
    ( Client, Status(..), Out(..), Server, Timer(..)
    , whatsApp, load, link, opened, received, closed, timer, elapsed, status
    , chats, sendText
    , Transfer, Request, fetched, resume, sendMedia, download, attachment
    )

{-| A WhatsApp companion device as a pure state machine: linking by QR,
logging in, keeping its pre-keys topped up, and answering the server. Inputs
are socket events and the timer it asks for; outputs are what to do with the socket and
what to persist.

@docs Client, Status, Out, Server, Timer
@docs whatsApp, load, link, opened, received, closed, timer, elapsed, status
@docs chats, sendText
@docs Transfer, Request, fetched, resume, sendMedia, download, attachment

-}

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Curve25519
import Dict
import Drbg
import Json.Decode
import Json.Encode
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Connection as Connection
import WhatsApp.Creds as Creds
import WhatsApp.Device as Device
import WhatsApp.HistorySync as HistorySync
import WhatsApp.Jid as Jid
import WhatsApp.Media as Media
import WhatsApp.MediaCrypto as MediaCrypto
import WhatsApp.Message as Message
import WhatsApp.Messages as Messages
import WhatsApp.Noise as Noise
import WhatsApp.Proto as Proto


type Client
    = Client Model


{-| Where to connect, and the root key its certificate chain must lead back
to. Tests point this at a fake server.
-}
type alias Server =
    { url : String, root : Bytes.Bytes }


whatsApp : Server
whatsApp =
    { url = "wss://web.whatsapp.com/ws/chat", root = Noise.root }


type alias Model =
    { server : Server
    , device : Device.Device
    , store : Messages.Store
    , chats : Chat.Chats
    , media : Media.Store
    , history : HistorySync.Queue
    , clock : Int
    , drbg : Drbg.Drbg
    , session : Session
    }


{-| Where the client is with the server.
-}
type Session
    = Offline
    | Connecting Connection.Connection
    | Live Connected
    | Restarting
    | Waiting
    | Stopped Problem


type alias Connected =
    { connection : Connection.Connection
    , phase : Phase
    , pending : Dict.Dict String Query
    , nextId : Int
    }


type Phase
    = AwaitingRefs
    | ShowingRef { current : String, next : List String, first : Bool }
    | Linked
    | LoggingIn
    | Ready


{-| The iq queries we are waiting on, by id.
-}
type Query
    = PreKeyCount
    | PreKeyUpload
    | Active
    | Ping
    | Devices Messages.Outgoing
    | Bundles Messages.Outgoing (List String)
    | MediaConn


type Problem
    = TransportFailed Connection.Failure
    | PairingFailed String
    | StreamError String
    | LoggedOut
    | QrTimedOut


type Status
    = Unlinked
    | Busy String
    | ShowQr String
    | Online { jid : String, name : Maybe String }
    | Failed String


{-| What the caller does: socket commands, key-value writes (a `Nothing`
value deletes the key), HTTP requests (answer with `fetched`), and `Later`:
call `resume` once the page had a chance to render.
-}
type Out
    = Open String
    | Send Bytes.Bytes
    | Close
    | Save (List ( String, Maybe String ))
    | Fetch Request
    | Later



-- STORAGE KEYS


deviceKey : String
deviceKey =
    "device"


saveDevice : Device.Device -> Out
saveDevice device =
    Save [ ( deviceKey, Just (Json.Encode.encode 0 (Device.encode device)) ) ]



-- INPUTS


{-| Restores the client from storage, or makes fresh keys. A linked device
connects straight away.
-}
load : Server -> Bytes.Bytes -> Dict.Dict String String -> Result String ( Client, List Out )
load server seed entries =
    let
        drbg0 =
            Drbg.fromSeed seed

        store =
            Messages.load entries

        stored =
            entries
                |> Dict.toList
                |> List.filterMap
                    (\( key, value ) ->
                        if String.startsWith "message:" key then
                            Json.Decode.decodeString Chat.decoder value |> Result.toMaybe

                        else
                            Nothing
                    )
                |> List.foldl Chat.insert Chat.empty
    in
    case Dict.get deviceKey entries of
        Just json ->
            case Json.Decode.decodeString Device.decoder json of
                Ok device ->
                    let
                        client =
                            Client { server = server, device = device, store = store, chats = stored, media = Media.load entries, history = HistorySync.empty, clock = 0, drbg = drbg0, session = Offline }
                    in
                    case device of
                        Device.Paired _ _ ->
                            Ok (connect client)

                        Device.Unpaired _ ->
                            Ok ( client, [] )

                Err error ->
                    Err ("stored device is unreadable: " ++ Json.Decode.errorToString error)

        Nothing ->
            case Creds.generate drbg0 of
                Just ( creds, drbg1 ) ->
                    let
                        device =
                            Device.Unpaired creds
                    in
                    Ok ( Client { server = server, device = device, store = Messages.clear, chats = Chat.empty, media = Media.empty, history = HistorySync.empty, clock = 0, drbg = drbg1, session = Offline }, [ saveDevice device ] )

                Nothing ->
                    Err "cannot generate keys"


{-| Start linking this device (or retry after a failure). A device that was
logged out gets fresh keys.
-}
link : Client -> ( Client, List Out )
link ((Client model) as client) =
    case model.session of
        Stopped LoggedOut ->
            case Creds.generate model.drbg of
                Just ( creds, drbg ) ->
                    let
                        device =
                            Device.Unpaired creds
                    in
                    connect (Client { model | device = device, store = Messages.clear, chats = Chat.empty, media = Media.empty, history = HistorySync.empty, drbg = drbg })
                        |> Tuple.mapSecond (\outs -> saveDevice device :: forget model :: outs)

                Nothing ->
                    ( client, [] )

        Connecting _ ->
            ( client, [] )

        Live _ ->
            ( client, [] )

        _ ->
            connect client


{-| Deletes everything a logged-out device knew: keys, sessions, messages.
-}
forget : Model -> Out
forget model =
    Save
        (List.map (\( key, _ ) -> ( key, Nothing ))
            (List.map (\id -> ( Messages.preKey id, () )) (Dict.keys model.store.preKeys)
                ++ List.map (\a -> ( "session:" ++ a, () )) (Dict.keys model.store.sessions)
                ++ List.map (\k -> ( "sender-key:" ++ k, () )) (Dict.keys model.store.senderKeys)
                ++ List.concatMap (\summary -> List.map (\e -> ( Chat.key e, () )) (Chat.messages summary.jid model.chats)) (Chat.summaries model.chats)
                ++ List.map (\k -> ( k, () )) (Dict.keys model.media.attachments)
            )
        )


connect : Client -> ( Client, List Out )
connect (Client model) =
    let
        creds =
            Device.creds model.device

        payload =
            case model.device of
                Device.Unpaired c ->
                    Just (Proto.registrationPayload c)

                Device.Paired _ account ->
                    Jid.parse account.jid
                        |> Maybe.andThen (\jid -> String.toInt jid.user |> Maybe.map (\user -> Proto.loginPayload { user = user, device = jid.device }))
    in
    case ( payload, Creds.keyPair model.drbg ) of
        ( Just p, Just ( ephemeral, drbg ) ) ->
            ( Client { model | drbg = drbg, session = Connecting (Connection.start { static = creds.noise, payload = p, root = model.server.root } ephemeral) }
            , [ Open model.server.url ]
            )

        _ ->
            ( Client { model | session = Stopped (PairingFailed "cannot build the client payload") }, [] )


{-| The socket opened.
-}
opened : Client -> ( Client, List Out )
opened ((Client model) as client) =
    case model.session of
        Connecting connection ->
            let
                ( next, frames ) =
                    Connection.opened connection
            in
            ( Client { model | session = Connecting next }, List.map Send frames )

        _ ->
            ( client, [] )


{-| Bytes arrived on the socket.
-}
received : Bytes.Bytes -> Client -> ( Client, List Out )
received data ((Client model) as client) =
    let
        handle connection afterHandshake =
            let
                ( next, incoming ) =
                    Connection.received data connection
            in
            case Connection.failure next of
                Just failure ->
                    ( Client { model | session = Stopped (TransportFailed failure) }, List.map Send incoming.send ++ [ Close ] )

                Nothing ->
                    List.foldl
                        (\node ( c, outs ) -> Tuple.mapSecond ((++) outs) (handleNode node c))
                        ( Client { model | session = Live (afterHandshake next) }, List.map Send incoming.send )
                        incoming.nodes
    in
    case model.session of
        Connecting connection ->
            handle connection
                (\next ->
                    { connection = next
                    , phase =
                        case model.device of
                            Device.Unpaired _ ->
                                AwaitingRefs

                            Device.Paired _ _ ->
                                LoggingIn
                    , pending = Dict.empty
                    , nextId = 1
                    }
                )

        Live connected ->
            handle connected.connection (\next -> { connected | connection = next })

        _ ->
            ( client, [] )


{-| The socket closed. After a `515 restart required` (the end of linking)
or a dropped session of a linked device, connect again.
-}
closed : { code : Int, reason : String } -> Client -> ( Client, List Out )
closed { code, reason } ((Client model) as client) =
    case model.session of
        Restarting ->
            connect client

        Stopped _ ->
            ( client, [] )

        Offline ->
            ( client, [] )

        Waiting ->
            ( client, [] )

        _ ->
            case model.device of
                Device.Paired _ _ ->
                    ( Client { model | session = Waiting }, [] )

                Device.Unpaired _ ->
                    ( Client { model | session = Stopped (StreamError ("socket closed (" ++ String.fromInt code ++ ") " ++ reason)) }, [] )


{-| The clock the client needs right now, if any: the current QR ref expires
(60 s for the first, 20 s for the rest), a keep-alive ping is due every 30 s,
or a dropped connection is retried after 5 s.
-}
type Timer
    = RotateQr
    | KeepAlive
    | Reconnect


timer : Client -> Maybe { every : Float, timer : Timer }
timer (Client model) =
    case model.session of
        Waiting ->
            Just { every = 5000, timer = Reconnect }

        Live connected ->
            case connected.phase of
                ShowingRef { first } ->
                    Just
                        { every =
                            if first then
                                60000

                            else
                                20000
                        , timer = RotateQr
                        }

                _ ->
                    Just { every = 30000, timer = KeepAlive }

        _ ->
            Nothing


{-| A timer from `timer` went off.
-}
elapsed : Timer -> Client -> ( Client, List Out )
elapsed which ((Client model) as client) =
    case ( which, model.session ) of
        ( Reconnect, Waiting ) ->
            connect client

        ( RotateQr, Live connected ) ->
            case connected.phase of
                ShowingRef ref ->
                    case ref.next of
                        next :: more ->
                            ( Client { model | session = Live { connected | phase = ShowingRef { current = next, next = more, first = False } } }, [] )

                        [] ->
                            ( Client { model | session = Stopped QrTimedOut }, [ Close ] )

                _ ->
                    ( client, [] )

        ( KeepAlive, Live _ ) ->
            query Ping (\id -> iq id "get" "w:p" [ { tag = "ping", attrs = [], content = BinaryNode.Empty } ]) client

        _ ->
            ( client, [] )



-- STANZAS


handleNode : BinaryNode.Node -> Client -> ( Client, List Out )
handleNode node client =
    case node.tag of
        "iq" ->
            handleIq node client

        "success" ->
            loggedIn node client

        "stream:error" ->
            streamError node client

        "failure" ->
            case BinaryNode.attr "reason" node of
                Just "401" ->
                    logOut client

                reason ->
                    stop (StreamError ("login failed (" ++ Maybe.withDefault "?" reason ++ ")")) client

        "ib" ->
            case firstChild node of
                Just "offline_preview" ->
                    send { tag = "ib", attrs = [], content = BinaryNode.Nodes [ { tag = "offline_batch", attrs = [ ( "count", "100" ) ], content = BinaryNode.Empty } ] } client

                _ ->
                    ( client, [] )

        "message" ->
            receiveMessage node client

        "receipt" ->
            send (ack node client) client

        "notification" ->
            send (ack node client) client

        "call" ->
            send (ack node client) client

        _ ->
            ( client, [] )


handleIq : BinaryNode.Node -> Client -> ( Client, List Out )
handleIq node ((Client model) as client) =
    let
        id =
            Maybe.withDefault "" (BinaryNode.attr "id" node)
    in
    case ( BinaryNode.attr "type" node, firstChild node ) of
        ( Just "set", Just "pair-device" ) ->
            pairDevice id node client

        ( _, Just "pair-success" ) ->
            pairSuccess id node client

        ( Just "get", _ ) ->
            if BinaryNode.attr "xmlns" node == Just "urn:xmpp:ping" then
                send { tag = "iq", attrs = [ ( "to", Jid.server ), ( "type", "result" ), ( "id", id ) ], content = BinaryNode.Empty } client

            else
                ( client, [] )

        ( Just kind, _ ) ->
            case model.session of
                Live connected ->
                    case Dict.get id connected.pending of
                        Just pending ->
                            answered pending (kind == "result") node (Client { model | session = Live { connected | pending = Dict.remove id connected.pending } })

                        Nothing ->
                            ( client, [] )

                _ ->
                    ( client, [] )

        _ ->
            ( client, [] )


{-| The reply to one of our queries arrived.
-}
answered : Query -> Bool -> BinaryNode.Node -> Client -> ( Client, List Out )
answered pending ok node client =
    case pending of
        PreKeyCount ->
            let
                available =
                    BinaryNode.child "count" node
                        |> Maybe.andThen (BinaryNode.attr "value")
                        |> Maybe.andThen String.toInt
                        |> Maybe.withDefault 0
            in
            if not ok then
                goActive client

            else if available == 0 then
                uploadPreKeys 812 client

            else if available <= 5 then
                uploadPreKeys 5 client

            else
                goActive client

        PreKeyUpload ->
            goActive client

        Active ->
            ( client, [] )

        Ping ->
            ( client, [] )

        Devices outgoing ->
            if ok then
                withMe client
                    (\me model ->
                        let
                            targets =
                                Messages.devices me node
                        in
                        case Messages.lacking targets model.store of
                            [] ->
                                relay me outgoing targets client

                            missing ->
                                query (Bundles outgoing targets) (Messages.bundlesQuery missing) client
                    )

            else
                ( client, [] )

        Bundles outgoing targets ->
            withMe client
                (\me model ->
                    let
                        ( store, drbg, saves ) =
                            if ok then
                                Messages.start me (Messages.bundles node) model.drbg model.store

                            else
                                ( model.store, model.drbg, [] )
                    in
                    relay me outgoing targets (Client { model | store = store, drbg = drbg })
                        |> Tuple.mapSecond ((::) (Save saves))
                )

        MediaConn ->
            connAnswered ok node client



-- LINKING


pairDevice : String -> BinaryNode.Node -> Client -> ( Client, List Out )
pairDevice id node ((Client model) as client) =
    case model.session of
        Live connected ->
            let
                refs =
                    BinaryNode.child "pair-device" node
                        |> Maybe.map (BinaryNode.children "ref" >> List.filterMap text)
                        |> Maybe.withDefault []
            in
            case refs of
                first :: more ->
                    send (result id [])
                        (Client { model | session = Live { connected | phase = ShowingRef { current = first, next = more, first = True } } })

                [] ->
                    stop (PairingFailed "no QR refs") client

        _ ->
            ( client, [] )


{-| The phone scanned the QR: check that the account it belongs to signed us
in (HMAC with our ADV secret, then the account signature), countersign with
our identity key, and remember the account.
-}
pairSuccess : String -> BinaryNode.Node -> Client -> ( Client, List Out )
pairSuccess id node ((Client model) as client) =
    let
        creds =
            Device.creds model.device

        pair =
            BinaryNode.child "pair-success" node

        attrOf tag name =
            pair |> Maybe.andThen (BinaryNode.child tag) |> Maybe.andThen (BinaryNode.attr name)

        identityBytes =
            pair |> Maybe.andThen (BinaryNode.child "device-identity") |> Maybe.andThen binary

        verified =
            identityBytes
                |> Result.fromMaybe "missing device identity"
                |> Result.andThen (Proto.deviceIdentityHmac >> Result.fromMaybe "bad device identity")
                |> Result.andThen
                    (\hmac ->
                        if same hmac.hmac (Crypto.hmacSha256 creds.advSecret (concat [ prefix hmac.hosted [ 6, 5 ] [], hmac.details ])) then
                            Proto.signedDeviceIdentity hmac.details |> Result.fromMaybe "bad signed identity"

                        else
                            Err "identity HMAC does not match"
                    )
                |> Result.andThen
                    (\signed ->
                        case Proto.deviceIdentity signed.details of
                            Just identity ->
                                if Curve25519.verify { public = signed.accountSignatureKey, message = concat [ prefix identity.hosted [ 6, 5 ] [ 6, 0 ], signed.details, creds.identity.public ], signature = signed.accountSignature } then
                                    Ok ( signed, identity )

                                else
                                    Err "the account did not sign this device"

                            Nothing ->
                                Err "bad device identity details"
                    )

        ( random, drbg ) =
            Drbg.bytes 64 model.drbg
    in
    case ( verified, attrOf "device" "jid" ) of
        ( Ok ( signed, identity ), Just jid ) ->
            case Curve25519.sign { private = creds.identity.private, message = concat [ bytes [ 6, 1 ], signed.details, creds.identity.public, signed.accountSignatureKey ], random = random } of
                Just deviceSignature ->
                    let
                        account =
                            { jid = jid
                            , lid = attrOf "device" "lid"
                            , name = attrOf "biz" "name"
                            , platform = attrOf "platform" "name"
                            , details = signed.details
                            , signatureKey = signed.accountSignatureKey
                            , signature = signed.accountSignature
                            , deviceSignature = deviceSignature
                            , keyIndex = identity.keyIndex
                            }

                        device =
                            Device.Paired creds account

                        reply =
                            result id
                                [ { tag = "pair-device-sign"
                                  , attrs = []
                                  , content =
                                        BinaryNode.Nodes
                                            [ { tag = "device-identity"
                                              , attrs = [ ( "key-index", String.fromInt identity.keyIndex ) ]
                                              , content = BinaryNode.Data (Proto.encodeSignedDeviceIdentity { details = signed.details, accountSignatureKey = Nothing, accountSignature = signed.accountSignature, deviceSignature = deviceSignature })
                                              }
                                            ]
                                  }
                                ]
                    in
                    send reply (Client { model | device = device, drbg = drbg, session = setPhase Linked model.session })
                        |> Tuple.mapSecond ((::) (saveDevice device))

                Nothing ->
                    stop (PairingFailed "cannot sign the device identity") client

        ( Err reason, _ ) ->
            stop (PairingFailed reason) client

        ( _, Nothing ) ->
            stop (PairingFailed "missing device jid") client


setPhase : Phase -> Session -> Session
setPhase phase session =
    case session of
        Live connected ->
            Live { connected | phase = phase }

        _ ->
            session



-- LOGGED IN


loggedIn : BinaryNode.Node -> Client -> ( Client, List Out )
loggedIn node ((Client model) as client) =
    case ( model.session, model.device ) of
        ( Live connected, Device.Paired creds account ) ->
            let
                device =
                    Device.Paired creds { account | lid = Maybe.map Just (BinaryNode.attr "lid" node) |> Maybe.withDefault account.lid }
            in
            query PreKeyCount
                (\id -> iq id "get" "encrypt" [ { tag = "count", attrs = [], content = BinaryNode.Empty } ])
                (Client { model | device = device, clock = max model.clock (timestamp node), session = Live { connected | phase = Ready } })
                |> Tuple.mapSecond ((::) (saveDevice device))

        _ ->
            ( client, [] )


{-| Generates `count` one-time pre-keys, stores their private halves, and
uploads the public halves with our identity and signed pre-key.
-}
uploadPreKeys : Int -> Client -> ( Client, List Out )
uploadPreKeys count (Client model) =
    let
        creds =
            Device.creds model.device

        ids =
            List.range creds.nextPreKeyId (creds.nextPreKeyId + count - 1)

        ( generated, drbg ) =
            List.foldl
                (\keyId ( acc, d ) ->
                    case Creds.keyPair d of
                        Just ( keys, next ) ->
                            ( ( keyId, keys ) :: acc, next )

                        Nothing ->
                            ( acc, d )
                )
                ( [], model.drbg )
                ids

        nextCreds =
            { creds | nextPreKeyId = creds.nextPreKeyId + count }

        device =
            case model.device of
                Device.Paired _ account ->
                    Device.Paired nextCreds account

                Device.Unpaired _ ->
                    Device.Unpaired nextCreds

        ( store, preKeySaves ) =
            Messages.addPreKeys generated model.store

        upload id =
            iq id
                "set"
                "encrypt"
                [ leaf "registration" (bigEndian 4 creds.registrationId)
                , leaf "type" (bytes [ 5 ])
                , leaf "identity" creds.identity.public
                , { tag = "list"
                  , attrs = []
                  , content =
                        BinaryNode.Nodes
                            (List.map
                                (\( keyId, keys ) ->
                                    { tag = "key", attrs = [], content = BinaryNode.Nodes [ leaf "id" (bigEndian 3 keyId), leaf "value" keys.public ] }
                                )
                                (List.reverse generated)
                            )
                  }
                , { tag = "skey"
                  , attrs = []
                  , content =
                        BinaryNode.Nodes
                            [ leaf "id" (bigEndian 3 creds.signedPreKey.id)
                            , leaf "value" creds.signedPreKey.keys.public
                            , leaf "signature" creds.signedPreKey.signature
                            ]
                  }
                ]
    in
    query PreKeyUpload
        upload
        (Client { model | device = device, drbg = drbg, store = store })
        |> Tuple.mapSecond ((::) (Save (( deviceKey, Just (Json.Encode.encode 0 (Device.encode device)) ) :: preKeySaves)))


goActive : Client -> ( Client, List Out )
goActive =
    query Active (\id -> iq id "set" "passive" [ { tag = "active", attrs = [], content = BinaryNode.Empty } ])


streamError : BinaryNode.Node -> Client -> ( Client, List Out )
streamError node ((Client model) as client) =
    case ( BinaryNode.attr "code" node, firstChild node ) of
        ( Just "515", _ ) ->
            ( Client { model | session = Restarting }, [ Close ] )
                |> restartNow

        ( Just "401", _ ) ->
            logOut client

        ( _, Just "conflict" ) ->
            stop (StreamError "another session replaced this one") client

        ( code, child ) ->
            stop (StreamError ("stream error " ++ Maybe.withDefault "" code ++ " " ++ Maybe.withDefault "" child)) client


{-| We close the socket ourselves on a restart, so connect right away rather
than wait for a close event that won't come.
-}
restartNow : ( Client, List Out ) -> ( Client, List Out )
restartNow ( client, outs ) =
    connect client |> Tuple.mapSecond ((++) outs)


logOut : Client -> ( Client, List Out )
logOut =
    stop LoggedOut


stop : Problem -> Client -> ( Client, List Out )
stop problem (Client model) =
    ( Client { model | session = Stopped problem }, [ Close ] )



-- SENDING


send : BinaryNode.Node -> Client -> ( Client, List Out )
send node ((Client model) as client) =
    case model.session of
        Live connected ->
            let
                ( next, frames ) =
                    Connection.send node connected.connection
            in
            ( Client { model | session = Live { connected | connection = next } }, List.map Send frames )

        _ ->
            ( client, [] )


{-| Sends an iq built around a fresh id and remembers what it was for.
-}
query : Query -> (String -> BinaryNode.Node) -> Client -> ( Client, List Out )
query pending build ((Client model) as client) =
    case model.session of
        Live connected ->
            let
                id =
                    "ollapp." ++ String.fromInt connected.nextId
            in
            send (build id)
                (Client { model | session = Live { connected | nextId = connected.nextId + 1, pending = Dict.insert id pending connected.pending } })

        _ ->
            ( client, [] )


iq : String -> String -> String -> List BinaryNode.Node -> BinaryNode.Node
iq id kind xmlns children =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", kind ), ( "xmlns", xmlns ) ]
    , content = BinaryNode.Nodes children
    }


result : String -> List BinaryNode.Node -> BinaryNode.Node
result id children =
    { tag = "iq"
    , attrs = [ ( "to", Jid.server ), ( "type", "result" ), ( "id", id ) ]
    , content =
        if List.isEmpty children then
            BinaryNode.Empty

        else
            BinaryNode.Nodes children
    }


{-| The `<ack>` for a received stanza: its id, `to` its sender, `class` its
tag, plus `participant`, `recipient` and `type` when it had them, and `from`
(our JID) on messages.
-}
ack : BinaryNode.Node -> Client -> BinaryNode.Node
ack node (Client model) =
    let
        copy name =
            BinaryNode.attr name node |> Maybe.map (Tuple.pair name)
    in
    { tag = "ack"
    , attrs =
        List.filterMap identity
            [ copy "id"
            , BinaryNode.attr "from" node |> Maybe.map (Tuple.pair "to")
            , Just ( "class", node.tag )
            , copy "participant"
            , copy "recipient"
            , copy "type"
            , case ( node.tag, model.device ) of
                ( "message", Device.Paired _ account ) ->
                    Just ( "from", account.jid )

                _ ->
                    Nothing
            ]
    , content = BinaryNode.Empty
    }


leaf : String -> Bytes.Bytes -> BinaryNode.Node
leaf tag content =
    { tag = tag, attrs = [], content = BinaryNode.Data content }



-- MESSAGES


{-| A `<message>`: decrypt it, keep what it says, then ack it and confirm
delivery (or ack with an error when nothing decrypted).
-}
receiveMessage : BinaryNode.Node -> Client -> ( Client, List Out )
receiveMessage node ((Client model) as client) =
    case model.device of
        Device.Paired creds account ->
            let
                r =
                    Messages.receive { creds = creds, account = account } node model.drbg model.store

                nextChats =
                    Maybe.map (\e -> Chat.insert e model.chats) r.entry |> Maybe.withDefault model.chats

                entrySave =
                    r.entry |> Maybe.map (\e -> [ ( Chat.key e, Just (Json.Encode.encode 0 (Chat.encode e)) ) ]) |> Maybe.withDefault []

                acked =
                    ack node client
            in
            Client { model | store = r.store, drbg = r.drbg, chats = nextChats, clock = max model.clock (timestamp node) }
                |> send
                    (if r.decrypted then
                        acked

                     else
                        { acked | attrs = acked.attrs ++ [ ( "error", "500" ) ] }
                    )
                |> andThen (\c -> Maybe.map (\receipt -> send receipt c) r.receipt |> Maybe.withDefault ( c, [] ))
                |> andThen (receivedMedia node r)
                |> Tuple.mapSecond ((::) (Save (r.saves ++ entrySave)))

        Device.Unpaired _ ->
            send (ack node client) client


{-| Sends a text: it shows in the chat right away, then the client asks for
the devices to encrypt for (and their pre-keys, for new ones).
-}
sendText : { chat : String, text : String } -> Client -> ( Client, List Out )
sendText outgoing ((Client model) as client) =
    case ( model.device, model.session ) of
        ( Device.Paired creds account, Live _ ) ->
            let
                ( random, drbg ) =
                    Drbg.bytes 16 model.drbg

                id =
                    Message.id random

                entry =
                    { chat = outgoing.chat, id = id, sender = account.jid, name = Nothing, fromMe = True, timestamp = model.clock, text = outgoing.text }

                me =
                    { creds = creds, account = account }
            in
            query (Devices { chat = outgoing.chat, id = id, message = Message.text outgoing.text, mediatype = Nothing })
                (Messages.devicesQuery me outgoing.chat)
                (Client { model | drbg = drbg, chats = Chat.insert entry model.chats })
                |> Tuple.mapSecond ((::) (Save [ ( Chat.key entry, Just (Json.Encode.encode 0 (Chat.encode entry)) ) ]))

        _ ->
            ( client, [] )


relay : Messages.Me -> Messages.Outgoing -> List String -> Client -> ( Client, List Out )
relay me outgoing targets (Client model) =
    let
        encrypted =
            Messages.encrypt me outgoing targets model.drbg model.store
    in
    send encrypted.stanza (Client { model | store = encrypted.store, drbg = encrypted.drbg })
        |> Tuple.mapSecond ((::) (Save encrypted.saves))


withMe : Client -> (Messages.Me -> Model -> ( Client, List Out )) -> ( Client, List Out )
withMe ((Client model) as client) f =
    case model.device of
        Device.Paired creds account ->
            f { creds = creds, account = account } model

        Device.Unpaired _ ->
            ( client, [] )


chats : Client -> Chat.Chats
chats (Client model) =
    model.chats


andThen : (Client -> ( Client, List Out )) -> ( Client, List Out ) -> ( Client, List Out )
andThen f ( client, outs ) =
    f client |> Tuple.mapSecond ((++) outs)


timestamp : BinaryNode.Node -> Int
timestamp node =
    BinaryNode.attr "t" node |> Maybe.andThen String.toInt |> Maybe.withDefault 0



-- STATUS


status : Client -> Status
status (Client model) =
    case model.session of
        Offline ->
            case model.device of
                Device.Unpaired _ ->
                    Unlinked

                Device.Paired _ _ ->
                    Busy "Offline"

        Connecting _ ->
            Busy "Connecting…"

        Restarting ->
            Busy "Restarting…"

        Waiting ->
            Busy "Reconnecting…"

        Live connected ->
            case ( connected.phase, model.device ) of
                ( AwaitingRefs, _ ) ->
                    Busy "Waiting for a QR code…"

                ( ShowingRef { current }, _ ) ->
                    ShowQr (qrData (Device.creds model.device) current)

                ( Linked, _ ) ->
                    Busy "Linked, logging in…"

                ( LoggingIn, _ ) ->
                    Busy "Logging in…"

                ( Ready, Device.Paired _ account ) ->
                    Online { jid = account.jid, name = account.name }

                ( Ready, Device.Unpaired _ ) ->
                    Busy "Logging in…"

        Stopped problem ->
            Failed
                (case problem of
                    TransportFailed (Connection.HandshakeFailed _) ->
                        "The secure handshake failed."

                    TransportFailed (Connection.BadFrame reason) ->
                        "Bad frame: " ++ reason

                    PairingFailed reason ->
                        "Linking failed: " ++ reason

                    StreamError reason ->
                        reason

                    LoggedOut ->
                        "This device was logged out."

                    QrTimedOut ->
                        "The QR code expired."
                )


{-| What the phone's "Link a device" camera reads.
-}
qrData : Creds.Creds -> String -> String
qrData creds ref =
    "https://wa.me/settings/linked_devices#"
        ++ String.join ","
            [ ref
            , Base64.fromBytes creds.noise.public
            , Base64.fromBytes creds.identity.public
            , Base64.fromBytes creds.advSecret
            , "1"
            ]



-- HELPERS


firstChild : BinaryNode.Node -> Maybe String
firstChild node =
    case node.content of
        BinaryNode.Nodes (first :: _) ->
            Just first.tag

        _ ->
            Nothing


text : BinaryNode.Node -> Maybe String
text node =
    case node.content of
        BinaryNode.Text string ->
            Just string

        BinaryNode.Data content ->
            Bytes.Decode.decode (Bytes.Decode.string (Bytes.width content)) content

        _ ->
            Nothing


binary : BinaryNode.Node -> Maybe Bytes.Bytes
binary node =
    case node.content of
        BinaryNode.Data content ->
            Just content

        _ ->
            Nothing


prefix : Bool -> List Int -> List Int -> Bytes.Bytes
prefix condition whenTrue whenFalse =
    bytes
        (if condition then
            whenTrue

         else
            whenFalse
        )


same : Bytes.Bytes -> Bytes.Bytes -> Bool
same a b =
    Base64.fromBytes a == Base64.fromBytes b


bytes : List Int -> Bytes.Bytes
bytes list =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 list))


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


bigEndian : Int -> Int -> Bytes.Bytes
bigEndian width n =
    bytes (List.map (\i -> modBy 256 (n // (256 ^ i))) (List.reverse (List.range 0 (width - 1))))



-- MEDIA


{-| An HTTP request to the media CDN: answer it with `fetched`.
-}
type alias Request =
    { transfer : Transfer, method : String, url : String, body : Bytes.Bytes }


{-| What a request is for: downloading the file of an attachment (by its
storage key), uploading the file of the message with this id, or the blob of
the history chunk announced by this message.
-}
type Transfer
    = Download String
    | Upload String
    | Blob String


{-| A request from `Fetch` was answered with a 2xx body, or failed.
-}
fetched : Transfer -> Result String Bytes.Bytes -> Client -> ( Client, List Out )
fetched transfer response ((Client model) as client) =
    case transfer of
        Download k ->
            case Dict.get k model.media.attachments of
                Just a ->
                    let
                        content =
                            case ( response, a.media.reference ) of
                                ( Ok data, Just reference ) ->
                                    case MediaCrypto.decrypt (Media.cryptoKind a.media.kind) reference data of
                                        Ok plaintext ->
                                            Media.Ready plaintext

                                        Err error ->
                                            Media.Failed (MediaCrypto.errorToString error)

                                ( Ok _, Nothing ) ->
                                    Media.Failed "no media key"

                                ( Err reason, _ ) ->
                                    Media.Failed reason
                    in
                    ( Client { model | media = Media.setContent k content model.media }, [] )

                Nothing ->
                    ( client, [] )

        Upload id ->
            case Dict.get id model.media.uploads of
                Just upload ->
                    case ( upload.stage, response ) of
                        ( Media.Posting (hostname :: _), Ok body ) ->
                            case Media.uploaded hostname body of
                                Ok location ->
                                    sendUploaded upload location client

                                Err reason ->
                                    retryUpload upload reason client

                        ( _, Err reason ) ->
                            retryUpload upload reason client

                        _ ->
                            ( client, [] )

                Nothing ->
                    ( client, [] )

        Blob id ->
            case model.history.current of
                HistorySync.Fetching job ->
                    if job.id == id then
                        let
                            decrypted =
                                case ( response, job.history.blob ) of
                                    ( Ok data, Just reference ) ->
                                        MediaCrypto.decrypt MediaCrypto.History reference data
                                            |> Result.mapError MediaCrypto.errorToString

                                    ( Ok _, Nothing ) ->
                                        Err "no blob"

                                    ( Err reason, _ ) ->
                                        Err reason
                        in
                        importChunk (Result.andThen (HistorySync.items (ownJid model)) decrypted) client

                    else
                        ( client, [] )

                _ ->
                    ( client, [] )


{-| Downloads an entry's file, unless it is here or on its way.
-}
download : Chat.Entry -> Client -> ( Client, List Out )
download entry =
    startDownload (Media.key entry)


startDownload : String -> Client -> ( Client, List Out )
startDownload k ((Client model) as client) =
    case Dict.get k model.media.attachments of
        Just a ->
            case ( a.content, a.media.reference |> Maybe.andThen MediaCrypto.downloadUrl ) of
                ( Media.Downloading, _ ) ->
                    ( client, [] )

                ( Media.Ready _, _ ) ->
                    ( client, [] )

                ( _, Just url ) ->
                    ( Client { model | media = Media.setContent k Media.Downloading model.media }
                    , [ Fetch { transfer = Download k, method = "GET", url = url, body = emptyBytes } ]
                    )

                ( _, Nothing ) ->
                    ( Client { model | media = Media.setContent k (Media.Failed "the message says nowhere to download from") model.media }, [] )

        Nothing ->
            ( client, [] )


attachment : Chat.Entry -> Client -> Maybe Media.Attachment
attachment entry (Client model) =
    Media.attachment entry model.media


{-| A received message's media is kept with its entry; small images and
stickers are downloaded right away. A history-sync notification from our own
phone is acknowledged with a `hist_sync` receipt and queued.
-}
receivedMedia : BinaryNode.Node -> Messages.Received -> Client -> ( Client, List Out )
receivedMedia node r ((Client model) as client) =
    let
        ( withMedia, outs ) =
            case ( r.entry, r.media ) of
                ( Just entry, Just m ) ->
                    let
                        small =
                            List.member m.kind [ Message.Image, Message.Sticker ]
                                && (Maybe.andThen .length m.reference |> Maybe.map (\n -> n <= 1000000) |> Maybe.withDefault False)

                        attached =
                            Client { model | media = Media.attach entry { media = m, content = Media.Remote } model.media }
                    in
                    (if small then
                        startDownload (Media.key entry) attached

                     else
                        ( attached, [] )
                    )
                        |> Tuple.mapSecond ((::) (Save [ Media.save entry m ]))

                _ ->
                    ( client, [] )
    in
    case ( r.history, BinaryNode.attr "id" node ) of
        ( Just history, Just id ) ->
            withMedia
                |> send
                    { tag = "receipt"
                    , attrs = [ ( "id", id ), ( "to", ownUser model ), ( "type", "hist_sync" ) ]
                    , content = BinaryNode.Empty
                    }
                |> andThen (queueHistory { id = id, history = history })
                |> Tuple.mapSecond ((++) outs)

        _ ->
            ( withMedia, outs )


{-| Sends a file: it shows in the chat right away, encrypted under a fresh
media key; it is uploaded once we know where to (`media_conn`), and then the
message referencing it goes out like a text.
-}
sendMedia : { chat : String, name : String, mimetype : String, content : Bytes.Bytes } -> Client -> ( Client, List Out )
sendMedia file ((Client model) as client) =
    case ( model.device, model.session ) of
        ( Device.Paired _ account, Live _ ) ->
            let
                ( mediaKey, drbg1 ) =
                    Drbg.bytes 32 model.drbg

                ( random, drbg2 ) =
                    Drbg.bytes 16 drbg1

                kind =
                    Media.kindOf file.mimetype
            in
            case MediaCrypto.encrypt (Media.cryptoKind kind) mediaKey file.content of
                Just encrypted ->
                    let
                        m =
                            { kind = kind
                            , caption = Nothing
                            , mimetype = Just file.mimetype
                            , name =
                                if kind == Message.Document then
                                    Just file.name

                                else
                                    Nothing
                            , thumbnail = Nothing
                            , reference = Just { key = mediaKey, path = Nothing, url = Nothing, sha256 = Just encrypted.sha256, encSha256 = Just encrypted.encSha256, length = Just encrypted.length }
                            , timestamp = Just model.clock
                            }

                        entry =
                            { chat = file.chat, id = Message.id random, sender = account.jid, name = Nothing, fromMe = True, timestamp = model.clock, text = Messages.text (Message.Media m) |> Maybe.withDefault "" }

                        media =
                            Media.attach entry { media = m, content = Media.Ready file.content } model.media
                    in
                    startUploads
                        (Client
                            { model
                                | drbg = drbg2
                                , chats = Chat.insert entry model.chats
                                , media = { media | uploads = Dict.insert entry.id { chat = file.chat, id = entry.id, media = m, encrypted = encrypted, stage = Media.Waiting } media.uploads }
                            }
                        )
                        |> Tuple.mapSecond ((::) (Save [ ( Chat.key entry, Just (Json.Encode.encode 0 (Chat.encode entry)) ), Media.save entry m ]))

                Nothing ->
                    ( client, [] )

        _ ->
            ( client, [] )


{-| Posts the waiting uploads, or first asks for a media connection when ours
is missing or stale.
-}
startUploads : Client -> ( Client, List Out )
startUploads ((Client model) as client) =
    let
        waiting =
            Dict.values model.media.uploads |> List.filter (\u -> u.stage == Media.Waiting)

        asked =
            case model.session of
                Live connected ->
                    List.any isMediaConn (Dict.values connected.pending)

                _ ->
                    False

        conn =
            model.media.conn
                |> Maybe.andThen
                    (\c ->
                        if Media.fresh model.clock c then
                            Just c

                        else
                            Nothing
                    )
    in
    case ( waiting, conn ) of
        ( [], _ ) ->
            ( client, [] )

        ( _, Just c ) ->
            List.foldl (\u acc -> andThen (postUpload u c.hosts) acc) ( client, [] ) waiting

        ( _, Nothing ) ->
            if asked then
                ( client, [] )

            else
                query MediaConn Media.connQuery client


isMediaConn : Query -> Bool
isMediaConn q =
    case q of
        MediaConn ->
            True

        _ ->
            False


postUpload : Media.Upload -> List String -> Client -> ( Client, List Out )
postUpload upload hosts (Client model) =
    let
        media =
            model.media

        url =
            case ( hosts, model.media.conn ) of
                ( hostname :: _, Just conn ) ->
                    MediaCrypto.uploadUrl { hostname = hostname, kind = Media.cryptoKind upload.media.kind, encSha256 = upload.encrypted.encSha256, auth = conn.auth }

                _ ->
                    Nothing
    in
    case url of
        Just u ->
            ( Client { model | media = { media | uploads = Dict.insert upload.id { upload | stage = Media.Posting hosts } media.uploads } }
            , [ Fetch { transfer = Upload upload.id, method = "POST", url = u, body = upload.encrypted.data } ]
            )

        Nothing ->
            failUpload upload "no host to upload to" (Client model)


{-| An upload failed on one host: try the next.
-}
retryUpload : Media.Upload -> String -> Client -> ( Client, List Out )
retryUpload upload reason client =
    case upload.stage of
        Media.Posting (_ :: next :: rest) ->
            postUpload upload (next :: rest) client

        _ ->
            failUpload upload ("the upload failed: " ++ reason) client


failUpload : Media.Upload -> String -> Client -> ( Client, List Out )
failUpload upload reason (Client model) =
    let
        media =
            Media.setContent (Media.key upload) (Media.Failed reason) model.media
    in
    ( Client { model | media = { media | uploads = Dict.remove upload.id media.uploads } }, [] )


connAnswered : Bool -> BinaryNode.Node -> Client -> ( Client, List Out )
connAnswered ok node ((Client model) as client) =
    let
        parsed =
            if ok then
                Media.conn model.clock node

            else
                Err "the server refused media_conn"
    in
    case parsed of
        Ok conn ->
            let
                media =
                    model.media
            in
            startUploads (Client { model | media = { media | conn = Just conn } })

        Err reason ->
            Dict.values model.media.uploads
                |> List.filter (\u -> u.stage == Media.Waiting)
                |> List.foldl (\u acc -> andThen (failUpload u reason) acc) ( client, [] )


{-| The file is on the CDN: the message now says where, and goes out.
-}
sendUploaded : Media.Upload -> { url : String, path : String } -> Client -> ( Client, List Out )
sendUploaded upload location (Client model) =
    let
        m =
            upload.media

        located =
            { m | reference = m.reference |> Maybe.map (\r -> { r | url = Just location.url, path = Just location.path }) }

        media =
            model.media

        updated =
            Client { model | media = { media | uploads = Dict.remove upload.id media.uploads, attachments = Dict.update (Media.key upload) (Maybe.map (\a -> { a | media = located })) media.attachments } }

        saves =
            Chat.messages upload.chat model.chats
                |> List.filter (\e -> e.id == upload.id)
                |> List.map (\e -> Media.save e located)
    in
    withMe updated
        (\me _ ->
            query (Devices { chat = upload.chat, id = upload.id, message = Message.media located, mediatype = Just (Message.kindToString m.kind) })
                (Messages.devicesQuery me upload.chat)
                updated
                |> Tuple.mapSecond ((::) (Save saves))
        )



-- HISTORY SYNC


queueHistory : HistorySync.Job -> Client -> ( Client, List Out )
queueHistory job ((Client model) as client) =
    let
        history =
            model.history
    in
    if HistorySync.wanted job.history then
        nextChunk (Client { model | history = { history | jobs = history.jobs ++ [ job ] } })

    else
        ( client, [] )


{-| Starts on the next chunk when none is being handled: inline, it is read
right away; otherwise its blob is downloaded.
-}
nextChunk : Client -> ( Client, List Out )
nextChunk ((Client model) as client) =
    case ( model.history.current, model.history.jobs ) of
        ( HistorySync.Idle, job :: rest ) ->
            let
                started current =
                    Client { model | history = { jobs = rest, current = current } }
            in
            case ( job.history.inline, job.history.blob |> Maybe.andThen MediaCrypto.downloadUrl ) of
                ( Just inline, _ ) ->
                    importChunk (HistorySync.items (ownJid model) inline) (started HistorySync.Idle)

                ( Nothing, Just url ) ->
                    ( started (HistorySync.Fetching job), [ Fetch { transfer = Blob job.id, method = "GET", url = url, body = emptyBytes } ] )

                ( Nothing, Nothing ) ->
                    nextChunk (started HistorySync.Idle)

        _ ->
            ( client, [] )


{-| A chunk that didn't download or decode is skipped, as robotina does.
-}
importChunk : Result String (List HistorySync.Item) -> Client -> ( Client, List Out )
importChunk chunk (Client model) =
    let
        history =
            model.history
    in
    case chunk of
        Ok items ->
            resume (Client { model | history = { history | current = HistorySync.Importing items } })

        Err _ ->
            nextChunk (Client { model | history = { history | current = HistorySync.Idle } })


{-| Imports the next batch of history, then asks to be resumed for the rest
(or moves on to the next chunk).
-}
resume : Client -> ( Client, List Out )
resume ((Client model) as client) =
    case model.history.current of
        HistorySync.Importing items ->
            let
                ( now, rest ) =
                    HistorySync.batch items

                history =
                    model.history

                imported =
                    { model
                        | chats = List.foldl (\i -> Chat.insert i.entry) model.chats now
                        , media =
                            List.foldl
                                (\i store ->
                                    case i.media of
                                        Just m ->
                                            Media.attach i.entry { media = m, content = Media.Remote } store

                                        Nothing ->
                                            store
                                )
                                model.media
                                now
                    }

                saves =
                    List.concatMap
                        (\i ->
                            ( Chat.key i.entry, Just (Json.Encode.encode 0 (Chat.encode i.entry)) )
                                :: (i.media |> Maybe.map (\m -> [ Media.save i.entry m ]) |> Maybe.withDefault [])
                        )
                        now
            in
            if List.isEmpty rest then
                nextChunk (Client { imported | history = { history | current = HistorySync.Idle } })
                    |> Tuple.mapSecond ((::) (Save saves))

            else
                ( Client { imported | history = { history | current = HistorySync.Importing rest } }, [ Save saves, Later ] )

        _ ->
            ( client, [] )


ownJid : Model -> String
ownJid model =
    case model.device of
        Device.Paired _ account ->
            account.jid

        Device.Unpaired _ ->
            ""


ownUser : Model -> String
ownUser model =
    Jid.parse (ownJid model) |> Maybe.map Jid.user |> Maybe.withDefault (ownJid model)


emptyBytes : Bytes.Bytes
emptyBytes =
    concat []
