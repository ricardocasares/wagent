module WhatsApp.Client exposing
    ( Client, Status(..), Out(..), Server, Timer(..)
    , whatsApp, load, link, opened, received, closed, timer, elapsed, status
    , chats, sendText, read
    )

{-| A WhatsApp companion device as a pure state machine: linking by QR,
logging in, keeping its pre-keys topped up, and answering the server. Inputs
are socket events and the timer it asks for; outputs are what to do with the socket and
what to persist.

@docs Client, Status, Out, Server, Timer
@docs whatsApp, load, link, opened, received, closed, timer, elapsed, status
@docs chats, sendText, read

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
import WhatsApp.Jid as Jid
import WhatsApp.Message as Message
import WhatsApp.Messages as Messages
import WhatsApp.Noise as Noise
import WhatsApp.Proto as Proto
import WhatsApp.Receipt as Receipt
import WhatsApp.Retry as Retry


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
    , clock : Int
    , drbg : Drbg.Drbg
    , session : Session
    , retries : Retry.Counts
    , resends : Retry.Counts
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
    | PreKeyTopUp
    | Resend Resent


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


{-| What the caller does: socket commands, and key-value writes (a `Nothing`
value deletes the key).
-}
type Out
    = Open String
    | Send Bytes.Bytes
    | Close
    | Save (List ( String, Maybe String ))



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
                            Client { server = server, device = device, store = store, chats = stored, clock = 0, drbg = drbg0, session = Offline, retries = Dict.empty, resends = Dict.empty }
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
                    Ok ( Client { server = server, device = device, store = Messages.clear, chats = Chat.empty, clock = 0, drbg = drbg1, session = Offline, retries = Dict.empty, resends = Dict.empty }, [ saveDevice device ] )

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
                    connect (Client { model | device = device, store = Messages.clear, chats = Chat.empty, drbg = drbg })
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
                |> andThen (receiveReceipt node)

        "ack" ->
            receiveAck node client

        "notification" ->
            send (ack node client) client
                |> andThen (notified node)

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
                uploadPreKeys PreKeyUpload 812 client

            else if available <= 5 then
                uploadPreKeys PreKeyUpload 5 client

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

        PreKeyTopUp ->
            ( client, [] )

        Resend resent ->
            if ok then
                withMe client
                    (\me model ->
                        let
                            ( store, drbg, saves ) =
                                Messages.start me (Messages.bundles node) model.drbg model.store
                        in
                        resendTo me resent (Client { model | store = store, drbg = drbg })
                            |> Tuple.mapSecond ((::) (Save saves))
                    )

            else
                ( client, [] )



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
uploadPreKeys : Query -> Int -> Client -> ( Client, List Out )
uploadPreKeys pending count (Client model) =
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
    query pending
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

                -- Nothing to retry when the server says the content is
                -- unavailable, nor for the phone's peer messages or newsletters.
                newsletter =
                    Maybe.map .server (BinaryNode.attr "from" node |> Maybe.andThen Jid.parse) == Just "newsletter"

                fine =
                    r.decrypted
                        || (BinaryNode.child "unavailable" node /= Nothing)
                        || (BinaryNode.attr "category" node == Just "peer")
                        || newsletter
            in
            Client { model | store = r.store, drbg = r.drbg, chats = nextChats, clock = max model.clock (timestamp node) }
                |> (if fine then
                        \c -> ( c, [] )

                    else
                        requestRetry node
                   )
                |> andThen
                    (send
                        (if fine then
                            acked

                         else
                            { acked | attrs = acked.attrs ++ [ ( "error", "500" ) ] }
                        )
                    )
                |> andThen (\c -> Maybe.map (\receipt -> send receipt c) r.receipt |> Maybe.withDefault ( c, [] ))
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
                    { chat = outgoing.chat, id = id, sender = account.jid, name = Nothing, fromMe = True, timestamp = model.clock, text = outgoing.text, status = Chat.Pending }

                me =
                    { creds = creds, account = account }
            in
            query (Devices { chat = outgoing.chat, id = id, text = outgoing.text })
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



-- RECEIPTS


{-| The user is looking at a chat: what the other side wrote that we haven't
read yet becomes read, and they get `read` receipts for it.
-}
read : String -> Client -> ( Client, List Out )
read chat ((Client model) as client) =
    case ( model.session, Chat.unread chat model.chats ) of
        ( Live { phase }, (_ :: _) as unread ) ->
            if phase == Ready then
                keep (List.map (\e -> { e | status = Chat.Read }) unread) client
                    |> andThen (\c -> List.foldl (\receipt acc -> andThen (send receipt) acc) ( c, [] ) (Receipt.read model.clock unread))

            else
                ( client, [] )

        _ ->
            ( client, [] )


{-| A `<receipt>` (already acked): moves our messages along (or theirs, when
we read them on another device), or sends a message again to the device
that couldn't decrypt it.
-}
receiveReceipt : BinaryNode.Node -> Client -> ( Client, List Out )
receiveReceipt node client =
    withMe client
        (\me model ->
            case Receipt.parse { jid = me.account.jid, lid = me.account.lid } node of
                Just receipt ->
                    case receipt.kind of
                        Receipt.Advance next ->
                            keep
                                (List.filterMap
                                    (\id ->
                                        Chat.get receipt.chat id model.chats
                                            |> Maybe.andThen
                                                (\e ->
                                                    if e.fromMe == receipt.fromMe then
                                                        Chat.advance next e

                                                    else
                                                        Nothing
                                                )
                                    )
                                    receipt.ids
                                )
                                client

                        Receipt.Retry count ->
                            if receipt.fromMe then
                                List.foldl
                                    (\id acc -> andThen (resendRequested me node { chat = receipt.chat, id = id, device = receipt.sender, count = count }) acc)
                                    ( client, [] )
                                    receipt.ids

                            else
                                ( client, [] )

                Nothing ->
                    ( client, [] )
        )


{-| The server took a message of ours (or refused it): it is sent, at the
server's time.
-}
receiveAck : BinaryNode.Node -> Client -> ( Client, List Out )
receiveAck node ((Client model) as client) =
    case Receipt.ack node of
        Just acked ->
            case
                Chat.get acked.chat acked.id model.chats
                    |> Maybe.andThen
                        (\e ->
                            if e.fromMe then
                                Chat.advance acked.status e

                            else
                                Nothing
                        )
            of
                Just entry ->
                    keep [ { entry | timestamp = Maybe.withDefault entry.timestamp acked.timestamp } ] (Client { model | clock = max model.clock (timestamp node) })

                Nothing ->
                    ( client, [] )

        Nothing ->
            ( client, [] )


{-| Keeps changed entries, in memory and in storage.
-}
keep : List Chat.Entry -> Client -> ( Client, List Out )
keep entries (Client model) =
    ( Client { model | chats = List.foldl Chat.insert model.chats entries }
    , if List.isEmpty entries then
        []

      else
        [ Save (List.map (\e -> ( Chat.key e, Just (Json.Encode.encode 0 (Chat.encode e)) )) entries) ]
    )



-- RETRIES


{-| A message of ours to send again, to the one device that asked.
-}
type alias Resent =
    { outgoing : Messages.Outgoing, device : String, count : Int }


{-| Asks the sender of a message we couldn't decrypt to encrypt it again.
The second attempt, and a stanza without any `<enc>`, carry our keys (using
up a fresh one-time pre-key). After `Retry.max` attempts we stop asking.
-}
requestRetry : BinaryNode.Node -> Client -> ( Client, List Out )
requestRetry node ((Client model) as client) =
    case model.device of
        Device.Paired creds account ->
            let
                key =
                    Maybe.withDefault "" (BinaryNode.attr "id" node) ++ ":" ++ Maybe.withDefault "" (BinaryNode.attr "participant" node)

                ( count, retries ) =
                    Retry.bump key model.retries

                ask keys c =
                    Retry.receipt { count = count, registrationId = creds.registrationId, keys = keys } node
                        |> Maybe.map (\receipt -> send receipt c)
                        |> Maybe.withDefault ( c, [] )
            in
            if count > Retry.max then
                ( Client { model | retries = Dict.remove key retries }, [] )

            else if count > 1 || List.isEmpty (BinaryNode.children "enc" node) then
                case Creds.keyPair model.drbg of
                    Just ( pair, drbg ) ->
                        let
                            device =
                                Device.Paired { creds | nextPreKeyId = creds.nextPreKeyId + 1 } account

                            ( store, saves ) =
                                Messages.addPreKeys [ ( creds.nextPreKeyId, pair ) ] model.store
                        in
                        ask (Just (Retry.keys creds account (Just ( creds.nextPreKeyId, pair ))))
                            (Client { model | retries = retries, device = device, drbg = drbg, store = store })
                            |> Tuple.mapSecond ((::) (Save (( deviceKey, Just (Json.Encode.encode 0 (Device.encode device)) ) :: saves)))

                    Nothing ->
                        ask (Just (Retry.keys creds account Nothing)) (Client { model | retries = retries })

            else
                ask Nothing (Client { model | retries = retries })

        Device.Unpaired _ ->
            ( client, [] )


{-| A device couldn't decrypt a message of ours: start a fresh session with it
(from the keys in its retry receipt, else from keys we fetch) and send the
message again to that device alone. Nothing for messages we don't have (or
in groups), and nothing after `Retry.max` resends per message and device.
-}
resendRequested : Messages.Me -> BinaryNode.Node -> { chat : String, id : String, device : String, count : Int } -> Client -> ( Client, List Out )
resendRequested me retry request (Client model) =
    let
        ( attempts, resends ) =
            Retry.bump (request.id ++ ":" ++ request.device) model.resends

        client =
            Client { model | resends = resends }

        group =
            Maybe.map .server (Jid.parse request.chat) == Just "g.us"
    in
    case Chat.get request.chat request.id model.chats of
        Just entry ->
            if attempts > Retry.max || not entry.fromMe || group then
                ( client, [] )

            else
                let
                    resent =
                        { outgoing = { chat = request.chat, id = request.id, text = entry.text }, device = request.device, count = request.count }

                    ( store, drbg, saves ) =
                        case Retry.bundle request.device retry of
                            Just fetched ->
                                Messages.start me [ fetched ] model.drbg model.store

                            Nothing ->
                                ( model.store, model.drbg, [] )
                in
                if List.isEmpty saves then
                    query (Resend resent) (Retry.bundleQuery request.device) client

                else
                    resendTo me resent (Client { model | resends = resends, store = store, drbg = drbg })
                        |> Tuple.mapSecond ((::) (Save saves))

        Nothing ->
            ( client, [] )


resendTo : Messages.Me -> Resent -> Client -> ( Client, List Out )
resendTo me resent ((Client model) as client) =
    let
        encrypted =
            Messages.encrypt me resent.outgoing [ resent.device ] model.drbg model.store

        own =
            List.any (sameAccount resent.device) (me.account.jid :: Maybe.withDefault [] (Maybe.map List.singleton me.account.lid))
    in
    case
        Retry.resend
            { count = resent.count
            , deviceIdentity = Retry.deviceIdentity me.account
            , recipient =
                if own then
                    Just resent.outgoing.chat

                else
                    Nothing
            }
            resent.device
            encrypted.stanza
    of
        Just stanza ->
            send stanza (Client { model | store = encrypted.store, drbg = encrypted.drbg })
                |> Tuple.mapSecond ((::) (Save encrypted.saves))

        Nothing ->
            ( client, [] )


sameAccount : String -> String -> Bool
sameAccount a b =
    case ( Jid.parse a, Jid.parse b ) of
        ( Just x, Just y ) ->
            x.user == y.user && x.server == y.server

        _ ->
            False



-- NOTIFICATIONS


{-| A `<notification>` (already acked). `encrypt` from the server: our stock
of one-time pre-keys runs low, so top it up as after login. `encrypt` from a
contact with `<identity>`: they reinstalled, so their sessions are useless.
`devices`: a contact removed devices, whose sessions go too (the device list
itself is asked for on every send).
-}
notified : BinaryNode.Node -> Client -> ( Client, List Out )
notified node client =
    case ( BinaryNode.attr "type" node, BinaryNode.attr "from" node ) of
        ( Just "encrypt", Just from ) ->
            case ( from == Jid.server, BinaryNode.child "count" node |> Maybe.andThen (BinaryNode.attr "value") |> Maybe.andThen String.toInt, BinaryNode.child "identity" node ) of
                ( True, Just 0, _ ) ->
                    uploadPreKeys PreKeyTopUp 812 client

                ( True, Just available, _ ) ->
                    if available <= 5 then
                        uploadPreKeys PreKeyTopUp 5 client

                    else
                        ( client, [] )

                ( False, _, Just _ ) ->
                    let
                        user =
                            Messages.address from |> Maybe.map accountOf
                    in
                    forgetSessions (\addr -> Just (accountOf addr) == user) client

                _ ->
                    ( client, [] )

        ( Just "devices", Just _ ) ->
            let
                removed =
                    BinaryNode.child "remove" node
                        |> Maybe.map (BinaryNode.children "device")
                        |> Maybe.withDefault []
                        |> List.filterMap (BinaryNode.attr "jid" >> Maybe.andThen Messages.address)
            in
            forgetSessions (\addr -> List.member addr removed) client

        _ ->
            ( client, [] )


{-| The account part of a Signal address (`user[_domain]`).
-}
accountOf : String -> String
accountOf addr =
    String.split "." addr |> List.head |> Maybe.withDefault addr


forgetSessions : (String -> Bool) -> Client -> ( Client, List Out )
forgetSessions drop (Client model) =
    let
        store =
            model.store

        gone =
            List.filter drop (Dict.keys store.sessions)
    in
    ( Client { model | store = { store | sessions = Dict.filter (\addr _ -> not (drop addr)) store.sessions } }
    , if List.isEmpty gone then
        []

      else
        [ Save (List.map (\addr -> ( "session:" ++ addr, Nothing )) gone) ]
    )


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
