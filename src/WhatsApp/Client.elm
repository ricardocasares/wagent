module WhatsApp.Client exposing
    ( Client, Status(..), Out(..), Server, Timer(..)
    , whatsApp, load, link, opened, received, closed, timer, elapsed, status
    , chats, sendText
    , linkWithCode, presence, subscribe, compose, pause, setVisible, setName
    )

{-| A WhatsApp companion device as a pure state machine: linking by QR,
logging in, keeping its pre-keys topped up, and answering the server. Inputs
are socket events and the timer it asks for; outputs are what to do with the socket and
what to persist.

@docs Client, Status, Out, Server, Timer
@docs whatsApp, load, link, opened, received, closed, timer, elapsed, status
@docs chats, sendText
@docs linkWithCode, presence, subscribe, compose, pause, setVisible, setName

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
import WhatsApp.Pairing as Pairing
import WhatsApp.Presence as Presence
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
    , clock : Int
    , drbg : Drbg.Drbg
    , session : Session
    , presences : Dict.Dict String Presence.Presence
    , visible : Bool
    , composing : Maybe String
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
    | CodeRequest
    | CodeFinish


type Problem
    = TransportFailed Connection.Failure
    | PairingFailed String
    | StreamError String
    | LoggedOut
    | QrTimedOut
    | CodeTimedOut


type Status
    = Unlinked
    | Busy String
    | ShowQr String
    | ShowCode String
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
                            Client { server = server, device = device, store = store, chats = stored, clock = 0, drbg = drbg0, session = Offline, presences = Dict.empty, visible = True, composing = Nothing }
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
                    Ok ( Client { server = server, device = device, store = Messages.clear, chats = Chat.empty, clock = 0, drbg = drbg1, session = Offline, presences = Dict.empty, visible = True, composing = Nothing }, [ saveDevice device ] )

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
            case model.device of
                Device.Unpaired creds ->
                    if creds.code == Nothing then
                        connect client

                    else
                        let
                            device =
                                Device.Unpaired { creds | code = Nothing }
                        in
                        connect (Client { model | device = device })
                            |> Tuple.mapSecond ((::) (saveDevice device))

                Device.Paired _ _ ->
                    connect client


{-| Start linking this device with a pairing code for the account behind a
phone number, instead of a QR: the code shows once the server is ready for
linking, and the phone asks for it.
-}
linkWithCode : String -> Client -> ( Client, List Out )
linkWithCode phone client =
    case Pairing.jid phone of
        Just jid ->
            link client
                |> andThen
                    (\(Client model) ->
                        case model.device of
                            Device.Unpaired creds ->
                                let
                                    ( random, drbg ) =
                                        Drbg.bytes 5 model.drbg

                                    device =
                                        Device.Unpaired { creds | code = Just { text = Pairing.code random, jid = jid } }

                                    next =
                                        Client { model | device = device, drbg = drbg }
                                in
                                (case model.session of
                                    Live { phase } ->
                                        case phase of
                                            ShowingRef _ ->
                                                requestCode next

                                            _ ->
                                                ( next, [] )

                                    _ ->
                                        ( next, [] )
                                )
                                    |> Tuple.mapSecond ((::) (saveDevice device))

                            Device.Paired _ _ ->
                                ( Client model, [] )
                    )

        Nothing ->
            ( client, [] )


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
                            if (Device.creds model.device).code == Nothing then
                                ( Client { model | session = Stopped QrTimedOut }, [ Close ] )

                            else
                                ( Client { model | session = Stopped CodeTimedOut }, [ Close ] )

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
            if BinaryNode.attr "type" node == Just "link_code_companion_reg" then
                send (ack node client) client |> andThen (confirmCode node)

            else
                send (ack node client) client

        "presence" ->
            heard node client

        "chatstate" ->
            heard node client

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
            announce client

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

        CodeRequest ->
            if ok then
                ( client, [] )

            else
                stop (PairingFailed "the server refused to send a pairing code") client

        CodeFinish ->
            if ok then
                ( client, [] )

            else
                stop (PairingFailed "the phone did not accept the pairing code") client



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
                        |> andThen requestCode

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
                            Device.Paired { creds | code = Nothing } account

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


andThen : (Client -> ( Client, List Out )) -> ( Client, List Out ) -> ( Client, List Out )
andThen f ( client, outs ) =
    f client |> Tuple.mapSecond ((++) outs)


timestamp : BinaryNode.Node -> Int
timestamp node =
    BinaryNode.attr "t" node |> Maybe.andThen String.toInt |> Maybe.withDefault 0



-- PAIRING CODE


{-| Asks the phone to prompt for our pairing code, if we have one: our
pairing key goes along wrapped under the code.
-}
requestCode : Client -> ( Client, List Out )
requestCode ((Client model) as client) =
    case model.device of
        Device.Unpaired creds ->
            case creds.code of
                Just code ->
                    let
                        ( salt, drbg1 ) =
                            Drbg.bytes 32 model.drbg

                        ( iv, drbg2 ) =
                            Drbg.bytes 16 drbg1

                        wrapped =
                            Pairing.wrap code.text { salt = salt, iv = iv } creds.pairing.public
                    in
                    query CodeRequest
                        (\id -> Pairing.hello { id = id, jid = code.jid, wrapped = wrapped, noise = creds.noise.public })
                        (Client { model | drbg = drbg2 })

                Nothing ->
                    ( client, [] )

        Device.Paired _ _ ->
            ( client, [] )


{-| The phone took our code: answer with our key bundle and switch to the
ADV secret we now share, which its `<pair-success>` will be signed with.
-}
confirmCode : BinaryNode.Node -> Client -> ( Client, List Out )
confirmCode node ((Client model) as client) =
    case ( model.device, Pairing.confirmation node ) of
        ( Device.Unpaired creds, Just confirmed ) ->
            case creds.code of
                Just code ->
                    let
                        ( random, drbg1 ) =
                            Drbg.bytes 32 model.drbg

                        ( salt, drbg2 ) =
                            Drbg.bytes 32 drbg1

                        ( iv, drbg3 ) =
                            Drbg.bytes 12 drbg2
                    in
                    case Pairing.finish { code = code.text, creds = creds } { random = random, salt = salt, iv = iv } confirmed of
                        Just finished ->
                            let
                                device =
                                    Device.Unpaired { creds | advSecret = finished.advSecret }
                            in
                            query CodeFinish
                                (\id -> Pairing.finishNode { id = id, jid = code.jid, identity = creds.identity.public, bundle = finished.bundle, ref = confirmed.ref })
                                (Client { model | device = device, drbg = drbg3 })
                                |> Tuple.mapSecond ((::) (saveDevice device))

                        Nothing ->
                            stop (PairingFailed "cannot read the phone's pairing key") client

                Nothing ->
                    ( client, [] )

        _ ->
            ( client, [] )



-- PRESENCE


{-| What we last heard about a contact's presence.
-}
presence : String -> Client -> Maybe Presence.Presence
presence jid (Client model) =
    Dict.get jid model.presences


heard : BinaryNode.Node -> Client -> ( Client, List Out )
heard node ((Client model) as client) =
    case Presence.parse node of
        Just ( jid, said ) ->
            ( Client { model | presences = Dict.insert jid said model.presences }, [] )

        Nothing ->
            ( client, [] )


{-| Tells the server whether we are here, under our push name (there is
nothing to announce before we have one).
-}
announce : Client -> ( Client, List Out )
announce ((Client model) as client) =
    whenReady client
        (\account ->
            case account.name of
                Just name ->
                    send (Presence.announce { available = model.visible, name = name }) client

                Nothing ->
                    ( client, [] )
        )


{-| The user came back to the page, or left it.
-}
setVisible : Bool -> Client -> ( Client, List Out )
setVisible visible ((Client model) as client) =
    if visible == model.visible then
        ( client, [] )

    else
        announce (Client { model | visible = visible })


{-| Our push name: what contacts see us as. It goes out with our presence.
-}
setName : String -> Client -> ( Client, List Out )
setName name ((Client model) as client) =
    case ( model.device, String.trim name ) of
        ( Device.Paired creds account, trimmed ) ->
            if trimmed == "" then
                ( client, [] )

            else
                let
                    device =
                        Device.Paired creds { account | name = Just trimmed }
                in
                announce (Client { model | device = device })
                    |> Tuple.mapSecond ((::) (saveDevice device))

        ( Device.Unpaired _, _ ) ->
            ( client, [] )


{-| Asks to hear whether a contact is online, e.g. when their chat opens.
-}
subscribe : String -> Client -> ( Client, List Out )
subscribe jid client =
    whenReady client (\_ -> send (Presence.subscribe jid) client)


{-| The user is typing in a chat: tell it once (and stop telling the chat
they were typing in before).
-}
compose : String -> Client -> ( Client, List Out )
compose chat ((Client model) as client) =
    if model.composing == Just chat then
        ( client, [] )

    else
        pause client
            |> andThen
                (\((Client paused) as next) ->
                    whenReady next
                        (\account ->
                            send (Presence.chatstate { from = account.jid, to = chat, composing = True }) (Client { paused | composing = Just chat })
                        )
                )


{-| The user stopped typing (or sent what they typed).
-}
pause : Client -> ( Client, List Out )
pause ((Client model) as client) =
    case model.composing of
        Just chat ->
            let
                cleared =
                    Client { model | composing = Nothing }
            in
            whenReady cleared (\account -> send (Presence.chatstate { from = account.jid, to = chat, composing = False }) cleared)

        Nothing ->
            ( client, [] )


{-| Runs only once logged in, with our account.
-}
whenReady : Client -> (Device.Account -> ( Client, List Out )) -> ( Client, List Out )
whenReady ((Client model) as client) f =
    case ( model.session, model.device ) of
        ( Live connected, Device.Paired _ account ) ->
            if connected.phase == Ready then
                f account

            else
                ( client, [] )

        _ ->
            ( client, [] )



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
                    case (Device.creds model.device).code of
                        Just code ->
                            ShowCode code.text

                        Nothing ->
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

                    CodeTimedOut ->
                        "The pairing code expired."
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
