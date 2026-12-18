module WhatsApp.Client exposing
    ( Client, Status(..), Out(..), Server, Timer(..)
    , whatsApp, load, link, opened, received, closed, timer, elapsed, status, linkedTo
    , chats, sendText, sendPoll, subject, groupInfo, read, sendReply, react, edit, revoke
    , Transfer, Request, fetched, resume, sendMedia, download, attachment
    , appState, modify
    , linkWithCode, presence, subscribe, compose, pause, setVisible, setName
    , Creation(..), createGroup, creation, knownGroups
    )

{-| A WhatsApp companion device as a pure state machine: linking by QR,
logging in, keeping its pre-keys topped up, and answering the server. Inputs
are socket events and the timer it asks for; outputs are what to do with the socket and
what to persist.

@docs Client, Status, Out, Server, Timer
@docs whatsApp, load, link, opened, received, closed, timer, elapsed, status, linkedTo
@docs chats, sendText, sendPoll, subject, groupInfo, read, sendReply, react, edit, revoke
@docs Transfer, Request, fetched, resume, sendMedia, download, attachment
@docs appState, modify
@docs linkWithCode, presence, subscribe, compose, pause, setVisible, setName
@docs Creation, createGroup, creation, knownGroups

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
import Set
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Change as Change
import WhatsApp.Chat as Chat
import WhatsApp.Connection as Connection
import WhatsApp.Creds as Creds
import WhatsApp.Device as Device
import WhatsApp.Group as Group
import WhatsApp.HistorySync as HistorySync
import WhatsApp.Jid as Jid
import WhatsApp.Media as Media
import WhatsApp.MediaCrypto as MediaCrypto
import WhatsApp.Message as Message
import WhatsApp.Messages as Messages
import WhatsApp.Noise as Noise
import WhatsApp.Pairing as Pairing
import WhatsApp.Presence as Presence
import WhatsApp.Proto as Proto
import WhatsApp.Receipt as Receipt
import WhatsApp.Retry as Retry
import WhatsApp.Sync as Sync


type Client
    = Client Model


{-| Where to connect, the root key its certificate chain must lead back to,
and the PBKDF2 rounds its clients stretch a pairing code with. Tests point
this at a fake server, with few rounds: each takes time.
-}
type alias Server =
    { url : String, root : Bytes.Bytes, rounds : Int }


whatsApp : Server
whatsApp =
    { url = "wss://web.whatsapp.com/ws/chat", root = Noise.root, rounds = 131072 }


type alias Model =
    { server : Server
    , device : Device.Device
    , store : Messages.Store
    , chats : Chat.Chats
    , groups : Dict.Dict String Group.Group
    , media : Media.Store
    , history : HistorySync.Queue
    , sync : Sync.Sync
    , clock : Int
    , drbg : Drbg.Drbg
    , session : Session
    , retries : Retry.Counts
    , resends : Retry.Counts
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
    , fetched : Set.Set String
    , jobs : Sync.Jobs
    , creation : Maybe Creation
    }


{-| The group last asked for on this connection: whether the server created
it, and who it didn't add.
-}
type Creation
    = Requested
    | Created { refused : List String }
    | Rejected String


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
    | Metadata String
    | AllMetadata
    | GroupCreation
    | Members Messages.Outgoing
    | PreKeyTopUp
    | Resend Resent
    | MediaConn
    | AppStateSync Sync.Round
    | AppStatePatch Sync.Sent
    | KeyBundle (List String)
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
    | Online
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

        groups =
            entries
                |> Dict.toList
                |> List.filterMap
                    (\( key, value ) ->
                        if String.startsWith "group:" key then
                            Json.Decode.decodeString Group.decoder value |> Result.toMaybe |> Maybe.map (\g -> ( g.id, g ))

                        else
                            Nothing
                    )
                |> Dict.fromList
    in
    case Dict.get deviceKey entries of
        Just json ->
            case Json.Decode.decodeString Device.decoder json of
                Ok device ->
                    let
                        -- What was stored before names and numbers were kept
                        -- still tells: messages carry their author's name, and
                        -- groups their members' two addresses.
                        sync =
                            Sync.load entries
                                |> Sync.learn (Dict.values groups |> List.concatMap .participants |> List.filterMap (\member -> Maybe.andThen (Jid.numbered member.jid) member.lid))
                                |> Tuple.first

                        told =
                            Dict.values stored
                                |> List.concatMap Dict.values
                                |> List.sortBy .timestamp
                                |> namesIn
                                |> unheard sync

                        client =
                            Client { server = server, device = device, store = store, chats = stored, groups = groups, media = Media.load entries, history = HistorySync.empty, sync = Sync.named told sync |> Tuple.first, clock = 0, drbg = drbg0, session = Offline, retries = Dict.empty, resends = Dict.empty, presences = Dict.empty, visible = True, composing = Nothing }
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
                    Ok ( Client { server = server, device = device, store = Messages.clear, chats = Chat.empty, groups = Dict.empty, media = Media.empty, history = HistorySync.empty, sync = Sync.empty, clock = 0, drbg = drbg1, session = Offline, retries = Dict.empty, resends = Dict.empty, presences = Dict.empty, visible = True, composing = Nothing }, [ saveDevice device ] )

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
                    connect (Client { model | device = device, store = Messages.clear, chats = Chat.empty, groups = Dict.empty, media = Media.empty, history = HistorySync.empty, sync = Sync.empty, presences = Dict.empty, drbg = drbg })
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
                ++ List.map (\g -> ( "own-sender-key:" ++ g, () )) (Dict.keys model.store.mine)
                ++ List.map (\g -> ( "sender-key-memory:" ++ g, () )) (Dict.keys model.store.holders)
                ++ List.map (\g -> ( Group.key g, () )) (Dict.keys model.groups)
                ++ List.concatMap (\summary -> List.map (\e -> ( Chat.key e, () )) (Chat.messages summary.jid model.chats)) (Chat.summaries model.chats)
                ++ List.map (\k -> ( k, () )) (Dict.keys model.media.attachments)
                ++ List.map (\k -> ( k, () )) (Sync.stored model.sync)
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
                    , fetched = Set.empty
                    , jobs = Sync.idle
                    , creation = Nothing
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
                |> andThen (receiveReceipt node)

        "ack" ->
            receiveAck node client

        "notification" ->
            send (ack node client) client
                |> andThen
                    (case BinaryNode.attr "type" node of
                        Just "w:gp2" ->
                            groupChanged node

                        Just "server_sync" ->
                            requestSync (AppState.serverSync node)

                        Just "link_code_companion_reg" ->
                            confirmCode node

                        _ ->
                            notified node
                    )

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
                uploadPreKeys PreKeyUpload 812 client

            else if available <= 5 then
                uploadPreKeys PreKeyUpload 5 client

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
                        case Messages.lacking (Messages.recipients outgoing targets model.store) model.store of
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

        Metadata group ->
            learned group ok node client

        AllMetadata ->
            learnedAll node client

        GroupCreation ->
            case Group.parse node of
                Ok group ->
                    learned group.id ok node (setCreation (Created { refused = Group.refused node }) client)

                Err reason ->
                    ( setCreation (Rejected reason) client, [] )

        Members outgoing ->
            learned outgoing.chat ok node client
                |> andThen
                    (\c ->
                        withMe c
                            (\me model ->
                                if Dict.member outgoing.chat model.groups then
                                    askDevices me outgoing c

                                else
                                    ( c, [] )
                            )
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

        MediaConn ->
            connAnswered ok node client

        AppStateSync round ->
            synced round ok node client

        AppStatePatch sent ->
            patched sent ok client

        KeyBundle ids ->
            withMe client
                (\me model ->
                    let
                        ( store, drbg, saves ) =
                            if ok then
                                Messages.start me (Messages.bundles node) model.drbg model.store

                            else
                                ( model.store, model.drbg, [] )
                    in
                    sendKeyRequest ids (Client { model | store = store, drbg = drbg })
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
                |> andThen syncOnLogin
                |> andThen lookUpAll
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
                    "wagent." ++ String.fromInt connected.nextId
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

                updated =
                    List.filterMap identity [ r.entry, Maybe.andThen (\c -> Change.apply c model.chats) r.change ]

                nextChats =
                    List.foldl Chat.insert model.chats updated

                entrySave =
                    List.map (\e -> ( Chat.key e, Just (Json.Encode.encode 0 (Chat.encode e)) )) updated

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
                |> andThen (\c -> Maybe.map (\e -> lookUp e.chat c) r.entry |> Maybe.withDefault ( c, [] ))
                |> andThen (learnNumbers (Messages.numbers node))
                |> andThen (learnNames (introduction node))
                |> andThen (receivedMedia node r)
                |> andThen (shareKeys r.keys)
                |> Tuple.mapSecond ((::) (Save (r.saves ++ entrySave)))

        Device.Unpaired _ ->
            send (ack node client) client


{-| Sends a text: it shows in the chat right away, then the client asks for
the devices to encrypt for (and their pre-keys, for new ones). A group's
members come from its metadata, fetched once per connection.
-}
sendText : { chat : String, text : String } -> Client -> ( Client, List Out )
sendText outgoing client =
    write outgoing.chat outgoing.text Nothing client


{-| Sends a text that replies to (quotes) the chat's message `id`.
-}
sendReply : { chat : String, id : String, text : String } -> Client -> ( Client, List Out )
sendReply outgoing ((Client model) as client) =
    case Dict.get outgoing.chat model.chats |> Maybe.andThen (Dict.get outgoing.id) of
        Just quoted ->
            write outgoing.chat outgoing.text (Just quoted) client

        Nothing ->
            ( client, [] )


{-| Reacts to the chat's message `id` with an emoji; an empty one takes our
reaction back.
-}
react : { chat : String, id : String, emoji : String } -> Client -> ( Client, List Out )
react target ((Client model) as client) =
    alter target (Change.React target.emoji) (\key -> Message.reaction { key = key, text = target.emoji, timestamp = model.clock * 1000 }) client


{-| Gives one of our messages new text.
-}
edit : { chat : String, id : String, text : String } -> Client -> ( Client, List Out )
edit target ((Client model) as client) =
    alter { chat = target.chat, id = target.id } (Change.Edit target.text) (\key -> Message.edit { key = key, text = target.text, timestamp = model.clock * 1000 }) client


{-| Deletes one of our messages for everyone.
-}
revoke : { chat : String, id : String } -> Client -> ( Client, List Out )
revoke target client =
    alter target Change.Revoke Message.revoke client


write : String -> String -> Maybe Chat.Entry -> Client -> ( Client, List Out )
write chat said quoted ((Client model) as client) =
    dispatch chat
        (\account id ->
            Just
                ( Message.words
                    { text = said
                    , quote =
                        quoted
                            |> Maybe.map
                                (\q ->
                                    { id = q.id
                                    , participant = Just (userJid q.sender)
                                    , message = Just (Message.Text q.text)
                                    }
                                )
                    , expiration = Chat.timer chat model.chats
                    }
                , { chat = chat
                  , id = id
                  , sender = account.jid
                  , name = Nothing
                  , fromMe = True
                  , timestamp = model.clock
                  , text = said
                  , kind = Chat.Said
                  , status = Chat.Pending
                  , quote = quoted |> Maybe.map (\q -> { id = q.id, sender = Just q.sender, text = Just q.text })
                  , reactions = Dict.empty
                  , revision = Chat.Original
                  , timer = Nothing
                  }
                )
        )
        client


{-| Sends a poll, like a text. Its answers and secret stay with the entry, to
send the same poll again to a device that couldn't read it.
-}
sendPoll : { chat : String, question : String, options : List String, multiple : Bool } -> Client -> ( Client, List Out )
sendPoll { chat, question, options, multiple } (Client model) =
    let
        ( secret, drbg ) =
            Drbg.bytes 32 model.drbg

        poll =
            { options = options, multiple = multiple, secret = secret }
    in
    dispatch chat
        (\account id ->
            Just
                ( Message.poll { text = question, poll = poll, expiration = Chat.timer chat model.chats }
                , { chat = chat
                  , id = id
                  , sender = account.jid
                  , name = Nothing
                  , fromMe = True
                  , timestamp = model.clock
                  , text = question
                  , kind = Chat.Poll poll Dict.empty
                  , status = Chat.Pending
                  , quote = Nothing
                  , reactions = Dict.empty
                  , revision = Chat.Original
                  , timer = Nothing
                  }
                )
        )
        (Client { model | drbg = drbg })


{-| Sends what changes an earlier message, once it changes our copy: the
message's key, as we hold it, goes into the message that changes it.
-}
alter : { a | chat : String, id : String } -> Change.Action -> (Message.Key -> Message.Encoded) -> Client -> ( Client, List Out )
alter target action encode ((Client model) as client) =
    dispatch target.chat
        (\account _ ->
            Dict.get target.chat model.chats
                |> Maybe.andThen (Dict.get target.id)
                |> Maybe.andThen
                    (\entry ->
                        Change.apply { chat = target.chat, id = target.id, by = userJid account.jid, fromMe = True, action = action } model.chats
                            |> Maybe.map
                                (Tuple.pair
                                    (encode
                                        { chat = entry.chat
                                        , fromMe = entry.fromMe
                                        , id = entry.id
                                        , participant =
                                            if not entry.fromMe && String.endsWith "@g.us" entry.chat then
                                                Just entry.sender

                                            else
                                                Nothing
                                        }
                                    )
                                )
                    )
        )
        client


{-| Sends a message under a fresh id: the entry it makes or changes shows
right away, then the client asks for the devices to encrypt for.
-}
dispatch : String -> (Device.Account -> String -> Maybe ( Message.Encoded, Chat.Entry )) -> Client -> ( Client, List Out )
dispatch chat build ((Client model) as client) =
    case ( model.device, model.session ) of
        ( Device.Paired creds account, Live connected ) ->
            let
                ( random, drbg ) =
                    Drbg.bytes 16 model.drbg

                id =
                    Message.id random

                me =
                    { creds = creds, account = account }
            in
            case build account id of
                Just ( encoded, entry ) ->
                    let
                        message =
                            { chat = chat, id = id, message = encoded }

                        next =
                            Client { model | drbg = drbg, chats = Chat.insert entry model.chats }
                    in
                    deliver me connected message next
                        |> Tuple.mapSecond ((::) (Save [ ( Chat.key entry, Just (Json.Encode.encode 0 (Chat.encode entry)) ) ]))

                Nothing ->
                    ( client, [] )

        _ ->
            ( client, [] )


{-| Sends a message on its way: a group's members come from its metadata,
fetched once per connection; then the devices to encrypt for.
-}
deliver : Messages.Me -> Connected -> Messages.Outgoing -> Client -> ( Client, List Out )
deliver me connected message ((Client model) as client) =
    if Jid.isGroup message.chat && not (Set.member message.chat connected.fetched && Dict.member message.chat model.groups) then
        query (Members message) (Group.query message.chat) client

    else
        askDevices me message client


{-| Asks for the devices a text goes to: the chat's and ours, or every
member's of a group.
-}
askDevices : Messages.Me -> Messages.Outgoing -> Client -> ( Client, List Out )
askDevices me outgoing ((Client model) as client) =
    query (Devices outgoing)
        (case Dict.get outgoing.chat model.groups of
            Just group ->
                Messages.membersQuery (List.map .jid group.participants)

            Nothing ->
                Messages.devicesQuery me outgoing.chat
        )
        client


userJid : String -> String
userJid jid =
    Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid


relay : Messages.Me -> Messages.Outgoing -> List String -> Client -> ( Client, List Out )
relay me outgoing targets ((Client model) as client) =
    let
        sent encrypted =
            send encrypted.stanza (Client { model | store = encrypted.store, drbg = encrypted.drbg })
                |> Tuple.mapSecond ((::) (Save encrypted.saves))
    in
    case ( Jid.isGroup outgoing.chat, Dict.get outgoing.chat model.groups ) of
        ( False, _ ) ->
            sent (Messages.encrypt me outgoing targets model.drbg model.store)

        ( True, Just group ) ->
            sent (Messages.encryptGroup me group.addressing outgoing targets model.drbg model.store)

        ( True, Nothing ) ->
            ( client, [] )



-- GROUPS


{-| A group's metadata arrived: keep it (and save it) for the chat list and
for sending. When someone we knew as a member is gone, our sender key is
replaced so they can't read on.
-}
learned : String -> Bool -> BinaryNode.Node -> Client -> ( Client, List Out )
learned jid ok node ((Client model) as client) =
    case ( ok, Group.parse node, model.session ) of
        ( True, Ok group, Live connected ) ->
            let
                gone =
                    Dict.get jid model.groups
                        |> Maybe.map (\old -> List.any (\p -> not (List.any (\q -> q.jid == p.jid) group.participants)) old.participants)
                        |> Maybe.withDefault False

                ( store, keySaves ) =
                    if gone then
                        Messages.rekey jid model.store

                    else
                        ( model.store, [] )
            in
            ( Client { model | store = store, groups = Dict.insert jid group model.groups, session = Live { connected | fetched = Set.insert jid connected.fetched } }
            , [ Save (keySaves ++ [ ( Group.key jid, Just (Json.Encode.encode 0 (Group.encode group)) ) ]) ]
            )
                |> andThen (learnNumbers (Group.numbers node))

        _ ->
            ( client, [] )


{-| The metadata of every group we are in arrived: keep that of the ones we
know nothing of. The others' is asked for when we write to them.
-}
learnedAll : BinaryNode.Node -> Client -> ( Client, List Out )
learnedAll node (Client model) =
    let
        new =
            Group.parseAll node |> List.filter (\group -> not (Dict.member group.id model.groups))
    in
    ( Client { model | groups = List.foldl (\group -> Dict.insert group.id group) model.groups new }
    , [ Save (List.map (\group -> ( Group.key group.id, Just (Json.Encode.encode 0 (Group.encode group)) )) new) ]
    )
        |> andThen (learnNumbers (Group.numbers node))


{-| Creates a group with these members, besides us; `creation` says what came
of it.
-}
createGroup : { subject : String, members : List { a | jid : String, phone : String } } -> Client -> ( Client, List Out )
createGroup group client =
    query GroupCreation (Group.create group) (setCreation Requested client)


{-| `Nothing` without a request on this connection: losing it loses the
answer too.
-}
creation : Client -> Maybe Creation
creation (Client model) =
    case model.session of
        Live connected ->
            connected.creation

        _ ->
            Nothing


setCreation : Creation -> Client -> Client
setCreation next ((Client model) as client) =
    case model.session of
        Live connected ->
            Client { model | session = Live { connected | creation = Just next } }

        _ ->
            client


{-| Asks for a group's metadata when we know nothing of it and haven't asked
yet.
-}
lookUp : String -> Client -> ( Client, List Out )
lookUp jid ((Client model) as client) =
    case model.session of
        Live connected ->
            if Jid.isGroup jid && not (Dict.member jid model.groups) && not (List.member (Metadata jid) (Dict.values connected.pending)) then
                query (Metadata jid) (Group.query jid) client

            else
                ( client, [] )

        _ ->
            ( client, [] )


{-| Asks for the metadata of all our groups at once when there are chats of
groups we know nothing of, as history leaves them.
-}
lookUpAll : Client -> ( Client, List Out )
lookUpAll ((Client model) as client) =
    if List.any (\jid -> Jid.isGroup jid && not (Dict.member jid model.groups)) (Dict.keys model.chats) then
        query AllMetadata Group.queryAll client

    else
        ( client, [] )


{-| A `<notification type=w:gp2>`: the group changed. Its metadata follows
(or is fetched, when we have none), every change shows as a line in the
chat, and when someone leaves, our sender key is replaced so they can't read
on.
-}
groupChanged : BinaryNode.Node -> Client -> ( Client, List Out )
groupChanged node client =
    client
        |> learnNumbers (Group.numbers node)
        |> andThen (learnNames (introduction node))
        |> andThen (noteChanges node)


noteChanges : BinaryNode.Node -> Client -> ( Client, List Out )
noteChanges node ((Client model) as client) =
    case ( BinaryNode.attr "from" node, model.device ) of
        ( Just jid, Device.Paired _ account ) ->
            let
                author =
                    BinaryNode.attr "participant" node |> Maybe.withDefault jid

                notify =
                    BinaryNode.attr "notify" node

                changes =
                    Group.changes node

                own other =
                    sameUser other account.jid || Maybe.withDefault False (Maybe.map (sameUser other) account.lid)

                name other =
                    if own other then
                        "You"

                    else
                        Sync.called other model.sync |> Maybe.withDefault (Sync.address other model.sync)

                id =
                    Maybe.withDefault "" (BinaryNode.attr "id" node)

                entries =
                    List.indexedMap
                        (\i change ->
                            { chat = jid
                            , id =
                                if i == 0 then
                                    id

                                else
                                    id ++ "-" ++ String.fromInt i
                            , sender = author
                            , name = notify
                            , fromMe = own author
                            , timestamp = timestamp node
                            , text = Group.describe name author change
                            , kind = Chat.Info
                            , status = Chat.Read
                            , quote = Nothing
                            , reactions = Dict.empty
                            , revision = Chat.Original
                            , timer = Nothing
                            }
                        )
                        changes

                group =
                    case Dict.get jid model.groups of
                        Just known ->
                            Just (List.foldl Group.apply known changes)

                        Nothing ->
                            List.filterMap
                                (\change ->
                                    case change of
                                        Group.Created created ->
                                            Just created

                                        _ ->
                                            Nothing
                                )
                                changes
                                |> List.head

                leaving =
                    List.any
                        (\change ->
                            case change of
                                Group.Removed _ ->
                                    True

                                Group.Left _ ->
                                    True

                                _ ->
                                    False
                        )
                        changes

                ( store, keySaves ) =
                    if leaving then
                        Messages.rekey jid model.store

                    else
                        ( model.store, [] )
            in
            ( Client
                { model
                    | store = store
                    , chats = List.foldl Chat.insert model.chats entries
                    , groups = Maybe.map (\g -> Dict.insert jid g model.groups) group |> Maybe.withDefault model.groups
                    , clock = max model.clock (timestamp node)
                }
            , [ Save
                    (keySaves
                        ++ List.map (\e -> ( Chat.key e, Just (Json.Encode.encode 0 (Chat.encode e)) )) entries
                        ++ (group |> Maybe.map (\g -> [ ( Group.key jid, Just (Json.Encode.encode 0 (Group.encode g)) ) ]) |> Maybe.withDefault [])
                    )
              ]
            )
                |> andThen (lookUp jid)

        _ ->
            ( client, [] )


{-| A group's subject, when we know it.
-}
subject : String -> Client -> Maybe String
subject jid =
    groupInfo jid >> Maybe.map .subject


{-| The groups we know, by JID, also those nobody wrote in yet.
-}
knownGroups : Client -> Dict.Dict String Group.Group
knownGroups (Client model) =
    model.groups


{-| What we know of a group: its subject and members.
-}
groupInfo : String -> Client -> Maybe Group.Group
groupInfo jid (Client model) =
    Dict.get jid model.groups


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
server's time. A refused group message makes us forget who holds our sender
key, so the next one hands it to everybody again.
-}
receiveAck : BinaryNode.Node -> Client -> ( Client, List Out )
receiveAck node client =
    case Receipt.ack node of
        Just acked ->
            if acked.status == Chat.Failed && Jid.isGroup acked.chat then
                forgetHolders acked.chat client
                    |> andThen (receivedAck node acked)

            else
                receivedAck node acked client

        Nothing ->
            ( client, [] )


forgetHolders : String -> Client -> ( Client, List Out )
forgetHolders group (Client model) =
    let
        store =
            model.store
    in
    ( Client { model | store = { store | holders = Dict.remove group store.holders } }
    , [ Save [ ( "sender-key-memory:" ++ group, Nothing ) ] ]
    )


receivedAck : BinaryNode.Node -> Receipt.Ack -> Client -> ( Client, List Out )
receivedAck node acked ((Client model) as client) =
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
                        { outgoing =
                            { chat = request.chat
                            , id = request.id
                            , message =
                                case ( Media.attachment entry model.media, entry.kind ) of
                                    ( Just a, _ ) ->
                                        Message.media a.media

                                    ( Nothing, Chat.Poll poll _ ) ->
                                        Message.poll { text = entry.text, poll = poll, expiration = Chat.timer request.chat model.chats }

                                    ( Nothing, _ ) ->
                                        Message.words { text = entry.text, quote = Nothing, expiration = Chat.timer request.chat model.chats }
                            }
                        , device = request.device
                        , count = request.count
                        }

                    ( store, drbg, saves ) =
                        case Retry.bundle request.device retry of
                            Just bundle ->
                                Messages.start me [ bundle ] model.drbg model.store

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



-- APP STATE


{-| What app-state sync says about chats and contacts.
-}
appState : Client -> Sync.Sync
appState (Client model) =
    model.sync


{-| Changes a chat on every device of the account: the change waits for a
sync of its collection, then goes out as a patch on the server's version.
Nothing happens before the phone has shared an app-state key.
-}
modify : String -> AppState.Modification -> Client -> ( Client, List Out )
modify jid modification ((Client model) as client) =
    case ( model.session, model.sync.own ) of
        ( Live connected, Just _ ) ->
            let
                input =
                    AppState.patchFor jid modification (model.clock * 1000)

                jobs =
                    connected.jobs
            in
            drain (Client { model | session = Live { connected | jobs = { jobs | queued = jobs.queued ++ [ input.collection ], patches = jobs.patches ++ [ input ] } } })

        _ ->
            ( client, [] )


withJobs : (Sync.Jobs -> Sync.Jobs) -> Client -> Client
withJobs f ((Client model) as client) =
    case model.session of
        Live connected ->
            Client { model | session = Live { connected | jobs = f connected.jobs } }

        _ ->
            client


{-| A device that already holds an app-state key catches up on every
collection; a newly linked one waits for the phone to share one.
-}
syncOnLogin : Client -> ( Client, List Out )
syncOnLogin ((Client model) as client) =
    case model.sync.own of
        Just _ ->
            requestSync AppState.collections (withJobs (\jobs -> { jobs | synced = True }) client)

        Nothing ->
            ( client, [] )


requestSync : List AppState.Collection -> Client -> ( Client, List Out )
requestSync collections client =
    if List.isEmpty collections then
        ( client, [] )

    else
        drain (withJobs (\jobs -> { jobs | queued = jobs.queued ++ collections }) client)


{-| One app-state query at a time: the collections waiting for a sync go
first, then our own patches.
-}
drain : Client -> ( Client, List Out )
drain ((Client model) as client) =
    case model.session of
        Live connected ->
            let
                jobs =
                    connected.jobs

                withJobsSet changed =
                    Client { model | session = Live { connected | jobs = changed } }
            in
            case ( jobs.busy, jobs.queued, jobs.patches ) of
                ( False, (_ :: _) as queued, _ ) ->
                    let
                        round =
                            Sync.start queued model.sync
                    in
                    query (AppStateSync round) (Sync.query round model.sync) (withJobsSet { jobs | busy = True, queued = [] })

                ( False, [], input :: rest ) ->
                    let
                        ( iv, drbg ) =
                            Drbg.bytes 16 model.drbg
                    in
                    case Sync.publish input iv model.sync of
                        Just ( sent, build ) ->
                            query (AppStatePatch sent) build (Client { model | drbg = drbg, session = Live { connected | jobs = { jobs | busy = True, patches = rest } } })

                        Nothing ->
                            drain (withJobsSet { jobs | patches = rest })

                _ ->
                    ( client, [] )

        _ ->
            ( client, [] )


done : Client -> ( Client, List Out )
done client =
    drain (withJobs (\jobs -> { jobs | busy = False }) client)


{-| A sync reply: apply it, then ask again for what is left, and the phone
for keys we lack.
-}
synced : Sync.Round -> Bool -> BinaryNode.Node -> Client -> ( Client, List Out )
synced round ok node client =
    if ok then
        applySync round Dict.empty node Nothing client

    else
        done client


{-| Applies a sync reply with the blobs downloaded for it. Collections whose
snapshot or patches are on the media CDN wait while the blobs download (the
next round waits with them); then the same reply is applied to them again.
-}
applySync : Sync.Round -> Dict.Dict String Bytes.Bytes -> BinaryNode.Node -> Maybe Sync.Round -> Client -> ( Client, List Out )
applySync round downloaded node earlier (Client model) =
    let
        outcome =
            Sync.receive round downloaded node model.chats model.sync

        next =
            Sync.merge earlier outcome.next

        updated =
            Client { model | sync = outcome.sync, chats = outcome.chats }
                |> withJobs (\jobs -> { jobs | blocked = jobs.blocked ++ outcome.blocked })
    in
    (case ( outcome.waiting, next ) of
        ( Just waiting, _ ) ->
            fetchBlobs { round = waiting, reply = node, wanted = outcome.blobs, downloaded = downloaded, failed = False, next = next } updated

        ( Nothing, Just again ) ->
            query (AppStateSync again) (Sync.query again outcome.sync) updated

        ( Nothing, Nothing ) ->
            done updated
    )
        |> andThen (requestKeys outcome.missing)
        |> Tuple.mapSecond ((::) (Save outcome.saves))


{-| Downloads the blobs a sync reply needs (`AppStateBlob` transfers, by
direct path). A blob the reference gives no URL for can't be had.
-}
fetchBlobs : Sync.Fetching -> Client -> ( Client, List Out )
fetchBlobs fetching client =
    let
        requests =
            List.filterMap
                (\blob ->
                    MediaCrypto.downloadUrl (blobReference blob)
                        |> Maybe.map (\url -> Fetch { transfer = AppStateBlob blob.directPath, method = "GET", url = url, body = emptyBytes })
                )
                fetching.wanted
    in
    if List.length requests == List.length fetching.wanted then
        ( withJobs (\jobs -> { jobs | fetching = Just fetching }) client, requests )

    else
        blobsDone { fetching | wanted = [], failed = True } client


{-| A blob of a sync reply arrived (or didn't): decrypted and kept, and once
none is left the reply is applied again.
-}
fetchedBlob : String -> Result String Bytes.Bytes -> Client -> ( Client, List Out )
fetchedBlob path response ((Client model) as client) =
    case model.session of
        Live connected ->
            case ( connected.jobs.fetching, List.filter (\blob -> blob.directPath == path) (Maybe.map .wanted connected.jobs.fetching |> Maybe.withDefault []) ) of
                ( Just fetching, blob :: _ ) ->
                    let
                        decrypted =
                            Result.andThen (MediaCrypto.decrypt MediaCrypto.AppState (blobReference blob) >> Result.mapError MediaCrypto.errorToString) response

                        wanted =
                            List.filter (\b -> b.directPath /= path) fetching.wanted

                        progressed =
                            case decrypted of
                                Ok data ->
                                    { fetching | wanted = wanted, downloaded = Dict.insert path data fetching.downloaded }

                                Err _ ->
                                    { fetching | wanted = wanted, failed = True }
                    in
                    if List.isEmpty progressed.wanted then
                        blobsDone progressed client

                    else
                        ( withJobs (\jobs -> { jobs | fetching = Just progressed }) client, [] )

                _ ->
                    ( client, [] )

        _ ->
            ( client, [] )


{-| Every blob is in: the waiting collections are applied. When one could
not be had they wait for the next sync, as robotina skips them.
-}
blobsDone : Sync.Fetching -> Client -> ( Client, List Out )
blobsDone fetching client =
    let
        idle =
            withJobs (\jobs -> { jobs | fetching = Nothing }) client
    in
    if fetching.failed then
        case fetching.next of
            Just again ->
                withMe idle (\_ model -> query (AppStateSync again) (Sync.query again model.sync) idle)

            Nothing ->
                done idle

    else
        applySync fetching.round fetching.downloaded fetching.reply fetching.next idle


{-| Where an app-state blob is, as the media CDN takes it.
-}
blobReference : AppState.Blob -> MediaCrypto.Reference
blobReference blob =
    { key = blob.mediaKey, path = Just blob.directPath, url = Nothing, sha256 = blob.sha256, encSha256 = blob.encSha256, length = blob.size }


{-| The server took our patch, or refused it (another device wrote first):
then the collection syncs again and the change is dropped.
-}
patched : Sync.Sent -> Bool -> Client -> ( Client, List Out )
patched sent ok ((Client model) as client) =
    if ok then
        let
            applied =
                Sync.published sent model.chats model.sync
        in
        done (Client { model | sync = applied.sync, chats = applied.chats })
            |> Tuple.mapSecond ((::) (Save applied.saves))

    else
        drain (withJobs (\jobs -> { jobs | busy = False, queued = jobs.queued ++ [ sent.collection ] }) client)


{-| Our phone shared app-state keys. The first share on a connection syncs
everything; later ones sync what waited for a key.
-}
shareKeys : List Message.SharedKey -> Client -> ( Client, List Out )
shareKeys keys ((Client model) as client) =
    if List.isEmpty keys then
        ( client, [] )

    else
        let
            ( sync, saves ) =
                Sync.share keys model.sync

            ids =
                List.map (.id >> Base64.fromBytes) keys
        in
        case model.session of
            Live connected ->
                let
                    jobs =
                        connected.jobs
                in
                requestSync
                    (if jobs.synced then
                        jobs.blocked

                     else
                        AppState.collections
                    )
                    (Client { model | sync = sync, session = Live { connected | jobs = { jobs | synced = True, blocked = [], requested = List.filter (\id -> not (List.member id ids)) jobs.requested } } })
                    |> Tuple.mapSecond ((::) (Save saves))

            _ ->
                ( Client { model | sync = sync }, [ Save saves ] )


{-| Asks our phone for app-state keys we lack, each once per connection,
starting a session with it first if we have none.
-}
requestKeys : List String -> Client -> ( Client, List Out )
requestKeys ids ((Client model) as client) =
    case ( model.session, model.device ) of
        ( Live connected, Device.Paired _ account ) ->
            let
                jobs =
                    connected.jobs

                fresh =
                    List.foldl
                        (\id acc ->
                            if List.member id acc || List.member id jobs.requested then
                                acc

                            else
                                acc ++ [ id ]
                        )
                        []
                        ids

                next =
                    Client { model | session = Live { connected | jobs = { jobs | requested = jobs.requested ++ fresh } } }

                phone =
                    ourPhone account
            in
            if List.isEmpty fresh then
                ( client, [] )

            else if List.isEmpty (Messages.lacking [ phone ] model.store) then
                sendKeyRequest fresh next

            else
                query (KeyBundle fresh) (Messages.bundlesQuery [ phone ]) next

        _ ->
            ( client, [] )


{-| Our phone as peer messages reach it: device 0 of our LID once we have
one (the phone keeps its sessions with our devices there), else of our
number.
-}
ourPhone : Device.Account -> String
ourPhone account =
    Maybe.withDefault account.jid account.lid
        |> Jid.parse
        |> Maybe.map Jid.user
        |> Maybe.withDefault account.jid


sendKeyRequest : List String -> Client -> ( Client, List Out )
sendKeyRequest ids client =
    withMe client
        (\me model ->
            let
                ( random, drbg ) =
                    Drbg.bytes 16 model.drbg

                request =
                    { recipient = ourPhone me.account
                    , to = Jid.parse me.account.jid |> Maybe.map Jid.user |> Maybe.withDefault me.account.jid
                    , id = Message.id random
                    , attrs = [ ( "push_priority", "high" ) ]
                    , message = AppState.keyRequest (List.filterMap Base64.toBytes ids)
                    }
            in
            case Messages.peer me request drbg model.store of
                Just sent ->
                    send sent.stanza (Client { model | store = sent.store, drbg = sent.drbg })
                        |> Tuple.mapSecond ((::) (Save sent.saves))

                Nothing ->
                    ( Client { model | drbg = drbg }, [] )
        )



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
                            Pairing.wrap model.server.rounds code.text { salt = salt, iv = iv } creds.pairing.public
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
                    case Pairing.finish { rounds = model.server.rounds, code = code.text, creds = creds } { random = random, salt = salt, iv = iv } confirmed of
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


{-| What we last heard about a contact's presence. Nothing while we aren't
connected, as it is news no more.
-}
presence : String -> Client -> Maybe Presence.Presence
presence jid ((Client model) as client) =
    if status client == Online then
        Dict.get jid model.presences

    else
        Nothing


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
            case model.sync.pushName |> Maybe.map Just |> Maybe.withDefault account.name of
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

                    sync =
                        model.sync
                in
                -- the synced push name (shown, and announced) changes too
                announce (Client { model | device = device, sync = { sync | pushName = Just trimmed } })
                    |> Tuple.mapSecond ((++) [ saveDevice device, Save [ ( "push-name", Just trimmed ) ] ])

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

                ( Ready, Device.Paired _ _ ) ->
                    Online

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


{-| The account this device is linked to, online or not; `Nothing` before it
is linked and once it was logged out.
-}
linkedTo : Client -> Maybe { jid : String, lid : Maybe String, name : Maybe String }
linkedTo (Client model) =
    case ( model.session, model.device ) of
        ( Stopped LoggedOut, _ ) ->
            Nothing

        ( _, Device.Paired _ linked ) ->
            Just { jid = linked.jid, lid = linked.lid, name = model.sync.pushName |> orElse linked.name }

        ( _, Device.Unpaired _ ) ->
            Nothing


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


sameUser : String -> String -> Bool
sameUser a b =
    case ( Jid.parse a, Jid.parse b ) of
        ( Just x, Just y ) ->
            x.user == y.user && x.server == y.server

        _ ->
            False


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback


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
storage key), uploading the file of the message with this id, the blob of
the history chunk announced by this message, or an app-state snapshot or
patch (by direct path).
-}
type Transfer
    = Download String
    | Upload String
    | Blob String
    | AppStateBlob String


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
                        case decrypted of
                            Ok compressed ->
                                ( Client { model | history = { jobs = model.history.jobs, current = HistorySync.Inflating compressed } }, [ Later ] )

                            Err _ ->
                                -- A chunk that doesn't download or decrypt is skipped, as robotina does.
                                nextChunk (Client { model | history = { jobs = model.history.jobs, current = HistorySync.Idle } })

                    else
                        ( client, [] )

                _ ->
                    ( client, [] )

        AppStateBlob path ->
            fetchedBlob path response client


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
sendMedia : { chat : String, name : String, mimetype : String, content : Bytes.Bytes, caption : Maybe String, voice : Maybe Message.Voice } -> Client -> ( Client, List Out )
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
                            , caption = file.caption
                            , mimetype = Just file.mimetype
                            , name =
                                if kind == Message.Document then
                                    Just file.name

                                else
                                    Nothing
                            , thumbnail = Nothing
                            , reference = Just { key = mediaKey, path = Nothing, url = Nothing, sha256 = Just encrypted.sha256, encSha256 = Just encrypted.encSha256, length = Just encrypted.length }
                            , timestamp = Just model.clock
                            , voice = file.voice
                            }

                        entry =
                            { chat = file.chat
                            , id = Message.id random
                            , sender = account.jid
                            , name = Nothing
                            , fromMe = True
                            , timestamp = model.clock
                            , text = Messages.text (Message.Media m) |> Maybe.withDefault ""
                            , kind = Chat.Said
                            , status = Chat.Pending
                            , quote = Nothing
                            , reactions = Dict.empty
                            , revision = Chat.Original
                            , timer = Nothing
                            }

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
            case model.session of
                Live connected ->
                    deliver me connected { chat = upload.chat, id = upload.id, message = Message.media located } updated
                        |> Tuple.mapSecond ((::) (Save saves))

                _ ->
                    ( updated, [ Save saves ] )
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


{-| Starts on the next chunk when none is being handled: inline, it is there
to inflate; otherwise its blob is downloaded.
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
                    ( started (HistorySync.Inflating inline), [ Later ] )

                ( Nothing, Just url ) ->
                    ( started (HistorySync.Fetching job), [ Fetch { transfer = Blob job.id, method = "GET", url = url, body = emptyBytes } ] )

                ( Nothing, Nothing ) ->
                    nextChunk (started HistorySync.Idle)

        _ ->
            ( client, [] )


{-| The next step of the chunk being handled, then asks to be resumed for the
one after (or moves on to the next chunk): inflate it, open it, then, time
after time, read some conversations and import a batch of their messages. A
chunk that doesn't inflate or decode is skipped, as robotina does, and so is a
conversation that doesn't.
-}
resume : Client -> ( Client, List Out )
resume ((Client model) as client) =
    let
        history =
            model.history

        skip =
            nextChunk (Client { model | history = { history | current = HistorySync.Idle } })
    in
    case model.history.current of
        HistorySync.Inflating compressed ->
            case HistorySync.inflate compressed of
                Ok inflated ->
                    ( Client { model | history = { history | current = HistorySync.Opening inflated } }, [ Later ] )

                Err _ ->
                    skip

        HistorySync.Opening inflated ->
            case HistorySync.open inflated of
                Ok chunk ->
                    Client { model | history = { history | current = HistorySync.Importing { conversations = chunk.conversations, items = [], names = Dict.fromList chunk.names } } }
                        |> learnNumbers chunk.numbers
                        |> andThen resume

                Err _ ->
                    skip

        HistorySync.Importing state ->
            let
                ( reading, waiting ) =
                    if List.length state.items < 500 then
                        HistorySync.slice state.conversations

                    else
                        ( [], state.conversations )

                threads =
                    List.filterMap (HistorySync.conversation (ownJid model)) reading

                ( now, rest ) =
                    HistorySync.batch (state.items ++ List.concatMap .items threads)

                -- Old names: kept for the end of the chunk, when the last of several for somebody is known.
                names =
                    List.foldl (\( jid, name ) -> Dict.insert jid name)
                        state.names
                        (List.concatMap (\c -> c.names ++ namesIn (List.map .entry c.items)) threads)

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

                stepped current =
                    ( Client { imported | history = { history | current = current } }, [ Save saves ] )
                        |> andThen (learnNumbers (List.concatMap .numbers threads))
            in
            if List.isEmpty rest && List.isEmpty waiting then
                stepped HistorySync.Idle
                    |> andThen (\((Client after) as done_) -> learnNames (unheard after.sync (Dict.toList names)) done_)
                    |> andThen nextChunk

            else
                stepped (HistorySync.Importing { conversations = waiting, items = rest, names = names })
                    |> Tuple.mapSecond (\outs -> outs ++ [ Later ])

        _ ->
            ( client, [] )


{-| Keeps the phone numbers of LIDs: the server wants them to add somebody to
a group.
-}
learnNumbers : List ( String, String ) -> Client -> ( Client, List Out )
learnNumbers pairs ((Client model) as client) =
    case Sync.learn pairs model.sync of
        ( _, [] ) ->
            ( client, [] )

        ( sync, saves ) ->
            ( Client { model | sync = sync }, [ Save saves ] )


{-| Keeps what people call themselves, by their JID.
-}
learnNames : List ( String, String ) -> Client -> ( Client, List Out )
learnNames pairs ((Client model) as client) =
    case Sync.named pairs model.sync of
        ( _, [] ) ->
            ( client, [] )

        ( sync, saves ) ->
            ( Client { model | sync = sync }, [ Save saves ] )


{-| What the author of a stanza calls themselves.
-}
introduction : BinaryNode.Node -> List ( String, String )
introduction node =
    Maybe.map2 Tuple.pair
        (BinaryNode.attr "participant" node |> orElse (BinaryNode.attr "from" node))
        (BinaryNode.attr "notify" node)
        |> Maybe.map List.singleton
        |> Maybe.withDefault []
        |> List.filter (Tuple.first >> Jid.isGroup >> not)


{-| What the authors of these messages called themselves.
-}
namesIn : List Chat.Entry -> List ( String, String )
namesIn =
    List.filter (not << .fromMe) >> List.filterMap (\entry -> Maybe.map (Tuple.pair entry.sender) entry.name)


{-| Old names, without those of people we have a name from already: theirs may
be newer. The last of several for somebody is kept.
-}
unheard : Sync.Sync -> List ( String, String ) -> List ( String, String )
unheard sync =
    List.filter (\( jid, _ ) -> not (Dict.member (Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid) sync.names)) >> Dict.fromList >> Dict.toList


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
