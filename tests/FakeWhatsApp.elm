module FakeWhatsApp exposing
    ( Output(..)
    , Server
    , anaJid
    , config
    , connect
    , contactForgets
    , contactReceipt
    , contactReinstalls
    , contactRemovesDevice
    , contactRetries
    , contactSends
    , contactSendsUnreadable
    , disconnect
    , inbox
    , new
    , phoneJid
    , preKeys
    , receive
    , received
    , scanQr
    , serverCountsPreKeys
    )

{-| A WhatsApp chat server (and the phone that links to it) small enough to
test against: the Noise responder with its own certificate chain, QR linking,
login, the iq queries a fresh device makes, and two people with real Signal
sessions: Ana, a contact, and the account's phone. Pure, like the client.
-}

import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Curve25519
import Dict
import Drbg
import Protobuf.Decode
import Protobuf.Encode
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Client as Client
import WhatsApp.Creds as Creds
import WhatsApp.Message as Message
import WhatsApp.Signal as Signal


type Server
    = Server Model


type alias Model =
    { drbg : Drbg.Drbg
    , root : Creds.KeyPair
    , intermediate : Creds.KeyPair
    , static : Creds.KeyPair
    , account : Creds.KeyPair
    , connection : Connection
    , preKeys : Int
    , received : List BinaryNode.Node
    , nextId : Int
    , bundle : Maybe Signal.Bundle
    , parties : Dict.Dict String Party
    , clock : Int
    }


{-| Someone with a WhatsApp device of their own: their keys, their session with
our client, and the texts they got from it (with the chat it was meant for,
for copies on the phone). When they can't decrypt a message they send a
retry receipt (with their keys if `keys`); `failures` counts them by message
id. `outbox` holds what they wrote by id, to send again when asked.
-}
type alias Party =
    { creds : Creds.Creds
    , preKey : Creds.KeyPair
    , session : Maybe Signal.Session
    , drbg : Drbg.Drbg
    , inbox : List { id : String, chat : Maybe String, text : String }
    , keys : Bool
    , failures : Dict.Dict String Int
    , outbox : Dict.Dict String String
    }


type Connection
    = Closed
    | AwaitingHello
    | AwaitingFinish Handshake
    | Open Transport


type alias Handshake =
    { hash : Bytes.Bytes, chainKey : Bytes.Bytes, key : Bytes.Bytes, ephemeral : Creds.KeyPair }


type alias Transport =
    { read : Bytes.Bytes, write : Bytes.Bytes, readCounter : Int, writeCounter : Int, buffer : Bytes.Bytes }


{-| What the server does on the socket.
-}
type Output
    = Reply Bytes.Bytes
    | Hangup


new : Server
new =
    let
        drbg0 =
            Drbg.fromSeed (bytes (List.range 100 163))

        ( keys, drbg ) =
            List.foldl
                (\_ ( acc, d ) ->
                    case Creds.keyPair d of
                        Just ( k, next ) ->
                            ( acc ++ [ k ], next )

                        Nothing ->
                            ( acc, d )
                )
                ( [], drbg0 )
                (List.range 1 4)
    in
    case keys of
        [ root, intermediate, static, account ] ->
            Server
                { drbg = drbg
                , root = root
                , intermediate = intermediate
                , static = static
                , account = account
                , connection = Closed
                , preKeys = 0
                , received = []
                , nextId = 1
                , bundle = Nothing
                , parties = Dict.fromList [ ( anaJid, party 21 ), ( ownerJid, party 22 ) ]
                , clock = 1765700000
                }

        _ ->
            Debug.todo "cannot make server keys"


party : Int -> Party
party n =
    let
        drbg0 =
            Drbg.fromSeed (bytes (List.repeat 32 n))
    in
    case Creds.generate drbg0 |> Maybe.andThen (\( c, d ) -> Creds.keyPair d |> Maybe.map (\( k, d2 ) -> ( c, k, d2 ))) of
        Just ( c, k, d ) ->
            { creds = c, preKey = k, session = Nothing, drbg = d, inbox = [], keys = False, failures = Dict.empty, outbox = Dict.empty }

        Nothing ->
            Debug.todo "party keys"


anaJid : String
anaJid =
    "4915550001@s.whatsapp.net"


{-| The account's own phone (device 0 of the account we link to).
-}
ownerJid : String
ownerJid =
    "15551234567@s.whatsapp.net"


{-| What someone received from our client, oldest first: `(chat, text)`;
the chat is set on copies of our own messages.
-}
inbox : String -> Server -> List ( Maybe String, String )
inbox jid (Server model) =
    Dict.get jid model.parties |> Maybe.map (.inbox >> List.reverse >> List.map (\m -> ( m.chat, m.text ))) |> Maybe.withDefault []


{-| Where the client should connect, trusting this server's root key.
-}
config : Server -> Client.Server
config (Server model) =
    { url = "wss://whatsapp.test/ws/chat", root = model.root.public }


phoneJid : String
phoneJid =
    "15551234567:7@s.whatsapp.net"


{-| Every node the server got, oldest first.
-}
received : Server -> List BinaryNode.Node
received (Server model) =
    List.reverse model.received


{-| How many one-time pre-keys the client uploaded.
-}
preKeys : Server -> Int
preKeys (Server model) =
    model.preKeys


connect : Server -> Server
connect (Server model) =
    Server { model | connection = AwaitingHello }


disconnect : Server -> Server
disconnect (Server model) =
    Server { model | connection = Closed }



-- RECEIVING


receive : Bytes.Bytes -> Server -> ( Server, List Output )
receive data ((Server model) as server) =
    case model.connection of
        AwaitingHello ->
            -- "WA\6\3", then the framed ClientHello
            case frames (drop 4 data) of
                ( [ hello ], _ ) ->
                    case decodeField 2 hello |> Maybe.andThen (decodeField 1) of
                        Just clientEphemeral ->
                            serverHello clientEphemeral server

                        Nothing ->
                            ( server, [ Hangup ] )

                _ ->
                    ( server, [ Hangup ] )

        AwaitingFinish handshake ->
            case frames data of
                ( [ finish ], _ ) ->
                    clientFinish handshake finish server

                _ ->
                    ( server, [ Hangup ] )

        Open transport ->
            let
                ( complete, rest ) =
                    frames (concat [ transport.buffer, data ])
            in
            List.foldl
                (\encrypted ( s, outs ) ->
                    let
                        ( next, more ) =
                            decryptFrame encrypted s
                    in
                    ( next, outs ++ more )
                )
                ( Server { model | connection = Open { transport | buffer = rest } }, [] )
                complete

        Closed ->
            ( server, [] )


serverHello : Bytes.Bytes -> Server -> ( Server, List Output )
serverHello clientEphemeral (Server model) =
    case Creds.keyPair model.drbg of
        Just ( ephemeral, drbg ) ->
            let
                h0 =
                    mixHash (mixHash (mixHash protocolName header) clientEphemeral) ephemeral.public

                s1 =
                    mixKey { hash = h0, chainKey = protocolName, key = empty, ephemeral = ephemeral } (dh ephemeral.private clientEphemeral)

                ( encryptedStatic, s2 ) =
                    encryptAndHash 0 model.static.public s1

                s3 =
                    mixKey s2 (dh model.static.private clientEphemeral)

                ( encryptedChain, s4 ) =
                    encryptAndHash 0 (certificateChain (Server model)) s3

                hello =
                    message [ ( 3, field (message [ ( 1, field ephemeral.public ), ( 2, field encryptedStatic ), ( 3, field encryptedChain ) ]) ) ]
            in
            ( Server { model | drbg = drbg, connection = AwaitingFinish s4 }, [ Reply (frame hello) ] )

        Nothing ->
            ( Server model, [ Hangup ] )


{-| The client proves its static key and sends its `ClientPayload`: a
registration (field 19) gets QR refs, a login gets `<success>`.
-}
clientFinish : Handshake -> Bytes.Bytes -> Server -> ( Server, List Output )
clientFinish handshake finish (Server model) =
    let
        parts =
            decodeField 4 finish
    in
    case ( Maybe.andThen (decodeField 1) parts, Maybe.andThen (decodeField 2) parts ) of
        ( Just encryptedStatic, Just encryptedPayload ) ->
            case decryptAndHash 1 encryptedStatic handshake of
                Just ( clientStatic, s1 ) ->
                    let
                        s2 =
                            mixKey s1 (dh handshake.ephemeral.private clientStatic)
                    in
                    case decryptAndHash 0 encryptedPayload s2 of
                        Just ( payload, s3 ) ->
                            let
                                keys =
                                    Crypto.hkdf { salt = s3.chainKey, info = empty, length = 64 } empty

                                open =
                                    Server { model | connection = Open { read = slice 0 32 keys, write = slice 32 32 keys, readCounter = 0, writeCounter = 0, buffer = empty } }
                            in
                            case decodeField 19 payload of
                                Just _ ->
                                    sendNode
                                        (\id ->
                                            { tag = "iq"
                                            , attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "set" ), ( "id", id ) ]
                                            , content = nodes [ { tag = "pair-device", attrs = [], content = nodes (List.map (\ref -> textNode "ref" ref) [ "ref-1", "ref-2" ]) } ]
                                            }
                                        )
                                        open

                                Nothing ->
                                    -- Like the real server, several stanzas in one socket message:
                                    -- the client answers each, and every frame must arrive in order.
                                    together
                                        [ \_ -> { tag = "success", attrs = [ ( "t", "1765700000" ), ( "lid", "98765:7@lid" ) ], content = BinaryNode.Empty }
                                        , \id -> { tag = "notification", attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "server_sync" ), ( "id", id ) ], content = BinaryNode.Empty }
                                        , \_ -> { tag = "ib", attrs = [], content = nodes [ { tag = "offline_preview", attrs = [], content = BinaryNode.Empty } ] }
                                        ]
                                        open

                        Nothing ->
                            ( Server model, [ Hangup ] )

                Nothing ->
                    ( Server model, [ Hangup ] )

        _ ->
            ( Server model, [ Hangup ] )


decryptFrame : Bytes.Bytes -> Server -> ( Server, List Output )
decryptFrame ciphertext ((Server model) as server) =
    case model.connection of
        Open transport ->
            case Crypto.aesGcmDecrypt { key = transport.read, iv = nonce transport.readCounter, aad = empty } ciphertext |> Maybe.andThen (BinaryNode.decode >> Result.toMaybe) of
                Just node ->
                    respond node (Server { model | connection = Open { transport | readCounter = transport.readCounter + 1 }, received = node :: model.received })

                Nothing ->
                    ( server, [ Hangup ] )

        _ ->
            ( server, [] )


{-| What the server says back to a node.
-}
respond : BinaryNode.Node -> Server -> ( Server, List Output )
respond node ((Server model) as server) =
    let
        id =
            Maybe.withDefault "" (BinaryNode.attr "id" node)

        result children =
            sendNode (\_ -> { tag = "iq", attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "result" ), ( "id", id ) ], content = nodes children })
    in
    case ( node.tag, BinaryNode.attr "xmlns" node, firstChild node ) of
        ( "iq", Just "encrypt", Just "count" ) ->
            result [ { tag = "count", attrs = [ ( "value", String.fromInt model.preKeys ) ], content = BinaryNode.Empty } ] server

        ( "iq", Just "encrypt", Just "registration" ) ->
            let
                uploaded =
                    BinaryNode.child "list" node |> Maybe.map (BinaryNode.children "key") |> Maybe.withDefault []
            in
            result [] (Server { model | preKeys = model.preKeys + List.length uploaded, bundle = uploadedBundle node })

        ( "iq", Just "encrypt", Just "key" ) ->
            let
                users =
                    BinaryNode.child "key" node |> Maybe.map (BinaryNode.children "user") |> Maybe.withDefault []
            in
            result
                [ { tag = "list"
                  , attrs = []
                  , content =
                        nodes
                            (List.filterMap
                                (\user ->
                                    BinaryNode.attr "jid" user
                                        |> Maybe.andThen (\jid -> Dict.get jid model.parties |> Maybe.map (bundleNode jid))
                                )
                                users
                            )
                  }
                ]
                server

        ( "iq", Just "usync", _ ) ->
            let
                users =
                    BinaryNode.child "usync" node
                        |> Maybe.andThen (BinaryNode.child "list")
                        |> Maybe.map (BinaryNode.children "user")
                        |> Maybe.withDefault []
                        |> List.filterMap (BinaryNode.attr "jid")

                device n keyIndex =
                    { tag = "device", attrs = ( "id", String.fromInt n ) :: keyIndex, content = BinaryNode.Empty }

                devicesOf jid =
                    if jid == ownerJid then
                        -- the phone, and this linked device
                        [ device 0 [], device 7 [ ( "key-index", "1" ) ] ]

                    else if Dict.member jid model.parties then
                        [ device 0 [] ]

                    else
                        []
            in
            result
                [ { tag = "usync"
                  , attrs = []
                  , content =
                        nodes
                            [ { tag = "list"
                              , attrs = []
                              , content =
                                    nodes
                                        (List.map
                                            (\jid ->
                                                { tag = "user"
                                                , attrs = [ ( "jid", jid ) ]
                                                , content = nodes [ { tag = "devices", attrs = [], content = nodes [ { tag = "device-list", attrs = [], content = nodes (devicesOf jid) } ] } ]
                                                }
                                            )
                                            users
                                        )
                              }
                            ]
                  }
                ]
                server

        ( "message", _, _ ) ->
            deliverToParties node server

        ( "receipt", _, _ ) ->
            if BinaryNode.attr "type" node == Just "retry" then
                contactResends node server

            else
                ( server, [] )

        ( "iq", Just "passive", _ ) ->
            result [] server

        ( "iq", Just "w:p", _ ) ->
            result [] server

        ( "iq", _, Just "pair-device-sign" ) ->
            -- Linked: the server restarts the stream so the device logs in.
            sendNode (\_ -> { tag = "stream:error", attrs = [ ( "code", "515" ) ], content = BinaryNode.Empty }) server

        _ ->
            ( server, [] )



-- MESSAGES


{-| Ana writes to our client: a `pkmsg` that starts a session from the
uploaded bundle the first time, a `msg` after that.
-}
contactSends : String -> Server -> ( Server, List Output )
contactSends said ((Server model) as server) =
    case ( Dict.get anaJid model.parties, model.bundle ) of
        ( Just ana, Just clientBundle ) ->
            let
                started =
                    case ana.session of
                        Just session ->
                            Just ( session, ana.drbg )

                        Nothing ->
                            Signal.initiate ana.creds clientBundle ana.drbg Nothing |> Result.toMaybe
            in
            case started of
                Just ( session, drbg ) ->
                    let
                        ( random, drbg2 ) =
                            Drbg.bytes 1 drbg

                        ( encrypted, next ) =
                            Signal.encrypt ana.creds (Message.pad (firstByte random) (Message.text said)) session

                        ( kind, ciphertext ) =
                            case encrypted of
                                Signal.Pkmsg b ->
                                    ( "pkmsg", b )

                                Signal.Msg b ->
                                    ( "msg", b )

                        clock =
                            model.clock + 60
                    in
                    sendNode
                        (\id ->
                            { tag = "message"
                            , attrs = [ ( "from", anaJid ), ( "id", "ANA" ++ id ), ( "t", String.fromInt clock ), ( "type", "text" ), ( "notify", "Ana" ) ]
                            , content = nodes [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ) ], content = BinaryNode.Data ciphertext } ]
                            }
                        )
                        (Server { model | clock = clock, parties = Dict.insert anaJid { ana | session = Just next, drbg = drbg2 } model.parties })

                Nothing ->
                    ( server, [] )

        _ ->
            ( server, [] )


{-| Ana writes something our client can't decrypt (a `msg` without a
session), under `id`. She keeps the text to send again when asked.
-}
contactSendsUnreadable : { id : String, text : String } -> Server -> ( Server, List Output )
contactSendsUnreadable said ((Server model) as server) =
    case Dict.get anaJid model.parties of
        Just ana ->
            let
                clock =
                    model.clock + 60
            in
            sendNode
                (\_ ->
                    { tag = "message"
                    , attrs = [ ( "from", anaJid ), ( "id", said.id ), ( "t", String.fromInt clock ), ( "type", "text" ), ( "notify", "Ana" ) ]
                    , content = nodes [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", "msg" ) ], content = BinaryNode.Data (bytes (List.repeat 48 7)) } ]
                    }
                )
                (Server { model | clock = clock, parties = Dict.insert anaJid { ana | outbox = Dict.insert said.id said.text ana.outbox } model.parties })

        Nothing ->
            ( server, [] )


{-| Our client asked for a message again: Ana starts a fresh session from the
keys in its retry receipt (else from the bundle it uploaded) and sends the
text again as a `pkmsg`, with the retry `count`.
-}
contactResends : BinaryNode.Node -> Server -> ( Server, List Output )
contactResends receipt ((Server model) as server) =
    let
        id =
            BinaryNode.attr "id" receipt |> Maybe.withDefault ""

        count =
            BinaryNode.child "retry" receipt |> Maybe.andThen (BinaryNode.attr "count") |> Maybe.withDefault "1"

        clientBundle =
            case retryBundle receipt of
                Just fromKeys ->
                    Just fromKeys

                Nothing ->
                    model.bundle
    in
    case ( Dict.get anaJid model.parties, clientBundle ) of
        ( Just ana, Just b ) ->
            case ( Dict.get id ana.outbox, Signal.initiate ana.creds b ana.drbg Nothing ) of
                ( Just said, Ok ( session, drbg ) ) ->
                    let
                        ( random, drbg2 ) =
                            Drbg.bytes 1 drbg

                        ( encrypted, next ) =
                            Signal.encrypt ana.creds (Message.pad (firstByte random) (Message.text said)) session

                        ( kind, ciphertext ) =
                            case encrypted of
                                Signal.Pkmsg c ->
                                    ( "pkmsg", c )

                                Signal.Msg c ->
                                    ( "msg", c )

                        clock =
                            model.clock + 1
                    in
                    sendNode
                        (\_ ->
                            { tag = "message"
                            , attrs = [ ( "from", anaJid ), ( "id", id ), ( "t", String.fromInt clock ), ( "type", "text" ), ( "notify", "Ana" ) ]
                            , content = nodes [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ), ( "count", count ) ], content = BinaryNode.Data ciphertext } ]
                            }
                        )
                        (Server { model | clock = clock, parties = Dict.insert anaJid { ana | session = Just next, drbg = drbg2 } model.parties })

                _ ->
                    ( server, [] )

        _ ->
            ( server, [] )


{-| The bundle in the `<keys>` of our client's retry receipt.
-}
retryBundle : BinaryNode.Node -> Maybe Signal.Bundle
retryBundle receipt =
    BinaryNode.child "keys" receipt
        |> Maybe.andThen
            (\keys ->
                let
                    bytesOf tag parent =
                        BinaryNode.child tag parent
                            |> Maybe.andThen
                                (\n ->
                                    case n.content of
                                        BinaryNode.Data b ->
                                            Just b

                                        _ ->
                                            Nothing
                                )

                    skey =
                        BinaryNode.child "skey" keys
                in
                Maybe.map4
                    (\registrationId identity signedId ( public, signature ) ->
                        { registrationId = registrationId
                        , identity = identity
                        , signedPreKey = { id = signedId, public = public, signature = signature }
                        , preKey =
                            BinaryNode.child "key" keys
                                |> Maybe.andThen (\k -> Maybe.map2 (\i p -> { id = i, public = p }) (bytesOf "id" k |> Maybe.andThen bigEndian) (bytesOf "value" k))
                        }
                    )
                    (bytesOf "registration" receipt |> Maybe.andThen bigEndian)
                    (bytesOf "identity" keys)
                    (skey |> Maybe.andThen (bytesOf "id") |> Maybe.andThen bigEndian)
                    (skey |> Maybe.andThen (\k -> Maybe.map2 Tuple.pair (bytesOf "value" k) (bytesOf "signature" k)))
            )


{-| Ana loses her session with our client and the one-time pre-key it was
started from (say, she restored an old backup): she can't read what it sends
next and asks for it again, with her keys when `keys`.
-}
contactForgets : { keys : Bool } -> Server -> Server
contactForgets { keys } ((Server model) as server) =
    case Dict.get anaJid model.parties |> Maybe.andThen (\ana -> Creds.keyPair ana.drbg |> Maybe.map (Tuple.pair ana)) of
        Just ( ana, ( preKey, drbg ) ) ->
            Server { model | parties = Dict.insert anaJid { ana | session = Nothing, preKey = preKey, drbg = drbg, keys = keys } model.parties }

        Nothing ->
            server


{-| Ana asks for a message of ours again.
-}
contactRetries : { id : String, count : Int, keys : Bool } -> Server -> ( Server, List Output )
contactRetries { id, count, keys } ((Server model) as server) =
    case Dict.get anaJid model.parties of
        Just ana ->
            sendNode (\_ -> retryReceipt anaJid { ana | keys = keys } id count model.clock) server

        Nothing ->
            ( server, [] )


retryReceipt : String -> Party -> String -> Int -> Int -> BinaryNode.Node
retryReceipt jid p id count clock =
    let
        leaf tag content =
            { tag = tag, attrs = [], content = BinaryNode.Data content }
    in
    { tag = "receipt"
    , attrs = [ ( "from", jid ), ( "id", id ), ( "t", String.fromInt clock ), ( "type", "retry" ) ]
    , content =
        nodes
            ([ { tag = "retry", attrs = [ ( "count", String.fromInt count ), ( "id", id ), ( "t", String.fromInt clock ), ( "v", "1" ), ( "error", "0" ) ], content = BinaryNode.Empty }
             , leaf "registration" (bigEndianBytes 4 p.creds.registrationId)
             ]
                ++ (if p.keys then
                        [ { tag = "keys"
                          , attrs = []
                          , content =
                                nodes
                                    [ leaf "type" (bytes [ 5 ])
                                    , leaf "identity" p.creds.identity.public
                                    , { tag = "key", attrs = [], content = nodes [ leaf "id" (bigEndianBytes 3 1), leaf "value" p.preKey.public ] }
                                    , { tag = "skey", attrs = [], content = nodes [ leaf "id" (bigEndianBytes 3 p.creds.signedPreKey.id), leaf "value" p.creds.signedPreKey.keys.public, leaf "signature" p.creds.signedPreKey.signature ] }
                                    , leaf "device-identity" empty
                                    ]
                          }
                        ]

                    else
                        []
                   )
            )
    }


{-| Ana's device confirms our messages to her: delivered (`Nothing`), `read`
or `played`, the first id as `id` and the rest in a `<list>`.
-}
contactReceipt : Maybe String -> Server -> ( Server, List Output )
contactReceipt kind ((Server model) as server) =
    let
        ids =
            Dict.get anaJid model.parties
                |> Maybe.map (.inbox >> List.reverse >> List.filter (\m -> m.chat == Nothing) >> List.map .id)
                |> Maybe.withDefault []
                |> List.foldl
                    (\id acc ->
                        if List.member id acc then
                            acc

                        else
                            acc ++ [ id ]
                    )
                    []
    in
    case ids of
        first :: rest ->
            sendNode
                (\_ ->
                    { tag = "receipt"
                    , attrs = [ ( "from", anaJid ), ( "id", first ), ( "t", String.fromInt model.clock ) ] ++ (kind |> Maybe.map (\k -> [ ( "type", k ) ]) |> Maybe.withDefault [])
                    , content =
                        if List.isEmpty rest then
                            BinaryNode.Empty

                        else
                            nodes [ { tag = "list", attrs = [], content = nodes (List.map (\i -> { tag = "item", attrs = [ ( "id", i ) ], content = BinaryNode.Empty }) rest) } ]
                    }
                )
                server

        [] ->
            ( server, [] )


{-| Ana reinstalls WhatsApp: new keys, and the server tells our client her
identity changed.
-}
contactReinstalls : Server -> ( Server, List Output )
contactReinstalls (Server model) =
    let
        fresh =
            party 31
    in
    sendNode
        (\id ->
            { tag = "notification"
            , attrs = [ ( "from", anaJid ), ( "id", id ), ( "t", String.fromInt model.clock ), ( "type", "encrypt" ) ]
            , content = nodes [ { tag = "identity", attrs = [], content = BinaryNode.Data fresh.creds.identity.public } ]
            }
        )
        (Server { model | parties = Dict.insert anaJid fresh model.parties })


{-| Ana unlinks a device of hers (here the one our client has a session with).
-}
contactRemovesDevice : Server -> ( Server, List Output )
contactRemovesDevice ((Server model) as server) =
    sendNode
        (\id ->
            { tag = "notification"
            , attrs = [ ( "from", anaJid ), ( "id", id ), ( "t", String.fromInt model.clock ), ( "type", "devices" ) ]
            , content = nodes [ { tag = "remove", attrs = [], content = nodes [ { tag = "device", attrs = [ ( "jid", anaJid ) ], content = BinaryNode.Empty } ] } ]
            }
        )
        server


{-| The server tells our client how many of its one-time pre-keys are left.
-}
serverCountsPreKeys : Int -> Server -> ( Server, List Output )
serverCountsPreKeys count ((Server model) as server) =
    sendNode
        (\id ->
            { tag = "notification"
            , attrs = [ ( "from", "s.whatsapp.net" ), ( "id", id ), ( "t", String.fromInt model.clock ), ( "type", "encrypt" ) ]
            , content = nodes [ { tag = "count", attrs = [ ( "value", String.fromInt count ) ], content = BinaryNode.Empty } ]
            }
        )
        server


{-| A message from our client: each participant decrypts their copy (a
resend to one device carries a bare `<enc>`), then the server acks it. Whoever
can't decrypt theirs asks for it again.
-}
deliverToParties : BinaryNode.Node -> Server -> ( Server, List Output )
deliverToParties node (Server model) =
    let
        messageId =
            BinaryNode.attr "id" node |> Maybe.withDefault ""

        participants =
            case BinaryNode.child "participants" node of
                Just list ->
                    BinaryNode.children "to" list

                Nothing ->
                    [ { node | attrs = [ ( "jid", BinaryNode.attr "to" node |> Maybe.withDefault "" ) ] } ]

        ( parties, failed ) =
            List.foldl
                (\to ( acc, lost ) ->
                    let
                        jid =
                            BinaryNode.attr "jid" to |> Maybe.withDefault ""

                        enc =
                            BinaryNode.child "enc" to
                    in
                    case ( Dict.get jid acc, Maybe.andThen (BinaryNode.attr "type") enc, Maybe.map .content enc ) of
                        ( Just p, Just kind, Just (BinaryNode.Data ciphertext) ) ->
                            let
                                incoming =
                                    if kind == "pkmsg" then
                                        Signal.Pkmsg ciphertext

                                    else
                                        Signal.Msg ciphertext

                                lookup id =
                                    if id == 1 then
                                        Just p.preKey

                                    else
                                        Nothing
                            in
                            case Signal.decrypt p.creds lookup incoming p.drbg p.session of
                                Ok d ->
                                    case Message.unpad d.plaintext |> Maybe.andThen Message.decode of
                                        Just decoded ->
                                            case decoded.body of
                                                Message.Text t ->
                                                    ( Dict.insert jid { p | session = Just d.session, drbg = d.drbg, inbox = { id = messageId, chat = decoded.destination, text = t } :: p.inbox } acc, lost )

                                                _ ->
                                                    ( Dict.insert jid { p | session = Just d.session, drbg = d.drbg } acc, lost )

                                        Nothing ->
                                            ( acc, lost )

                                Err _ ->
                                    let
                                        count =
                                            Maybe.withDefault 0 (Dict.get messageId p.failures) + 1

                                        asking =
                                            { p | failures = Dict.insert messageId count p.failures }
                                    in
                                    ( Dict.insert jid asking acc, lost ++ [ ( jid, asking, count ) ] )

                        _ ->
                            ( acc, lost )
                )
                ( model.parties, [] )
                participants

        clock =
            model.clock + 1
    in
    together
        ((\_ ->
            { tag = "ack"
            , attrs = [ ( "class", "message" ), ( "id", messageId ), ( "t", String.fromInt clock ), ( "from", BinaryNode.attr "to" node |> Maybe.withDefault "" ) ]
            , content = BinaryNode.Empty
            }
         )
            :: List.map (\( jid, p, count ) -> \_ -> retryReceipt jid p messageId count clock) failed
        )
        (Server { model | parties = parties, clock = clock })


{-| The bundle our client uploaded, with its first one-time pre-key.
-}
uploadedBundle : BinaryNode.Node -> Maybe Signal.Bundle
uploadedBundle node =
    let
        bytesOf tag parent =
            BinaryNode.child tag parent
                |> Maybe.andThen
                    (\n ->
                        case n.content of
                            BinaryNode.Data b ->
                                Just b

                            _ ->
                                Nothing
                    )

        numberOf tag parent =
            bytesOf tag parent |> Maybe.andThen bigEndian

        skey =
            BinaryNode.child "skey" node

        firstKey =
            BinaryNode.child "list" node |> Maybe.andThen (BinaryNode.child "key")
    in
    Maybe.map5
        (\registrationId identity signedId ( public, signature ) oneTime ->
            { registrationId = registrationId
            , identity = identity
            , signedPreKey = { id = signedId, public = public, signature = signature }
            , preKey = Just oneTime
            }
        )
        (numberOf "registration" node)
        (bytesOf "identity" node)
        (skey |> Maybe.andThen (numberOf "id"))
        (skey |> Maybe.andThen (\k -> Maybe.map2 Tuple.pair (bytesOf "value" k) (bytesOf "signature" k)))
        (firstKey |> Maybe.andThen (\k -> Maybe.map2 (\id public -> { id = id, public = public }) (numberOf "id" k) (bytesOf "value" k)))


bundleNode : String -> Party -> BinaryNode.Node
bundleNode jid p =
    let
        leaf tag content =
            { tag = tag, attrs = [], content = BinaryNode.Data content }
    in
    { tag = "user"
    , attrs = [ ( "jid", jid ) ]
    , content =
        nodes
            [ leaf "registration" (bigEndianBytes 4 p.creds.registrationId)
            , leaf "type" (bytes [ 5 ])
            , leaf "identity" p.creds.identity.public
            , { tag = "skey", attrs = [], content = nodes [ leaf "id" (bigEndianBytes 3 p.creds.signedPreKey.id), leaf "value" p.creds.signedPreKey.keys.public, leaf "signature" p.creds.signedPreKey.signature ] }
            , { tag = "key", attrs = [], content = nodes [ leaf "id" (bigEndianBytes 3 1), leaf "value" p.preKey.public ] }
            ]
    }


firstByte : Bytes.Bytes -> Int
firstByte b =
    Bytes.Decode.decode Bytes.Decode.unsignedInt8 b |> Maybe.withDefault 0


bigEndian : Bytes.Bytes -> Maybe Int
bigEndian b =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width b, 0 )
            (\( n, acc ) ->
                if n == 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done acc)

                else
                    Bytes.Decode.map (\x -> Bytes.Decode.Loop ( n - 1, acc * 256 + x )) Bytes.Decode.unsignedInt8
            )
        )
        b


bigEndianBytes : Int -> Int -> Bytes.Bytes
bigEndianBytes width n =
    bytes (List.map (\i -> modBy 256 (n // (256 ^ i))) (List.reverse (List.range 0 (width - 1))))



-- THE PHONE


{-| The phone scanned the QR: the server tells the device who it now belongs
to, signed by the account (`identity` and `advSecret` come from the QR).
-}
scanQr : { identity : Bytes.Bytes, advSecret : Bytes.Bytes } -> Server -> ( Server, List Output )
scanQr { identity, advSecret } ((Server model) as server) =
    let
        ( random, drbg ) =
            Drbg.bytes 64 model.drbg

        details =
            message [ ( 1, Protobuf.Encode.uint32 7 ), ( 3, Protobuf.Encode.uint32 1 ) ]

        accountSignature =
            Curve25519.sign { private = model.account.private, message = concat [ bytes [ 6, 0 ], details, identity ], random = random }
                |> Maybe.withDefault empty

        signed =
            message [ ( 1, field details ), ( 2, field model.account.public ), ( 3, field accountSignature ) ]

        withHmac =
            message [ ( 1, field signed ), ( 2, field (Crypto.hmacSha256 advSecret signed) ) ]
    in
    sendNode
        (\id ->
            { tag = "iq"
            , attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "set" ), ( "id", id ) ]
            , content =
                nodes
                    [ { tag = "pair-success"
                      , attrs = []
                      , content =
                            nodes
                                [ { tag = "device-identity", attrs = [], content = BinaryNode.Data withHmac }
                                , { tag = "device", attrs = [ ( "jid", phoneJid ), ( "lid", "98765:7@lid" ) ], content = BinaryNode.Empty }
                                , { tag = "platform", attrs = [ ( "name", "android" ) ], content = BinaryNode.Empty }
                                ]
                      }
                    ]
            }
        )
        (Server { model | drbg = drbg })



-- SENDING


sendNode : (String -> BinaryNode.Node) -> Server -> ( Server, List Output )
sendNode build ((Server model) as server) =
    case model.connection of
        Open transport ->
            case Crypto.aesGcmEncrypt { key = transport.write, iv = nonce transport.writeCounter, aad = empty } (BinaryNode.encode (build ("server." ++ String.fromInt model.nextId))) of
                Just ciphertext ->
                    ( Server { model | nextId = model.nextId + 1, connection = Open { transport | writeCounter = transport.writeCounter + 1 } }
                    , [ Reply (frame ciphertext) ]
                    )

                Nothing ->
                    ( server, [ Hangup ] )

        _ ->
            ( server, [] )


{-| Several nodes in one socket message.
-}
together : List (String -> BinaryNode.Node) -> Server -> ( Server, List Output )
together builds server =
    List.foldl
        (\build ( srv, chunks ) ->
            case sendNode build srv of
                ( next, [ Reply chunk ] ) ->
                    ( next, chunks ++ [ chunk ] )

                ( next, _ ) ->
                    ( next, chunks )
        )
        ( server, [] )
        builds
        |> Tuple.mapSecond (\chunks -> [ Reply (concat chunks) ])


{-| The root signs the intermediate, the intermediate signs the leaf, the
leaf certifies our static key.
-}
certificateChain : Server -> Bytes.Bytes
certificateChain (Server model) =
    let
        ( random1, drbg1 ) =
            Drbg.bytes 64 model.drbg

        ( random2, _ ) =
            Drbg.bytes 64 drbg1

        certificate signer random details =
            message
                [ ( 1, field details )
                , ( 2, field (Curve25519.sign { private = signer.private, message = details, random = random } |> Maybe.withDefault empty) )
                ]

        intermediateDetails =
            message [ ( 1, Protobuf.Encode.uint32 1 ), ( 2, Protobuf.Encode.uint32 0 ), ( 3, field model.intermediate.public ) ]

        leafDetails =
            message [ ( 1, Protobuf.Encode.uint32 2 ), ( 2, Protobuf.Encode.uint32 1 ), ( 3, field model.static.public ) ]
    in
    message
        [ ( 1, field (certificate model.intermediate random2 leafDetails) )
        , ( 2, field (certificate model.root random1 intermediateDetails) )
        ]



-- NOISE


protocolName : Bytes.Bytes
protocolName =
    Bytes.Encode.encode (Bytes.Encode.string "Noise_XX_25519_AESGCM_SHA256\u{0000}\u{0000}\u{0000}\u{0000}")


header : Bytes.Bytes
header =
    bytes [ 87, 65, 6, 3 ]


mixHash : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
mixHash hash data =
    Crypto.sha256 (concat [ hash, data ])


mixKey : Handshake -> Bytes.Bytes -> Handshake
mixKey state material =
    let
        output =
            Crypto.hkdf { salt = state.chainKey, info = empty, length = 64 } material
    in
    { state | chainKey = slice 0 32 output, key = slice 32 32 output }


encryptAndHash : Int -> Bytes.Bytes -> Handshake -> ( Bytes.Bytes, Handshake )
encryptAndHash counter plaintext state =
    let
        ciphertext =
            Crypto.aesGcmEncrypt { key = state.key, iv = nonce counter, aad = state.hash } plaintext |> Maybe.withDefault empty
    in
    ( ciphertext, { state | hash = mixHash state.hash ciphertext } )


decryptAndHash : Int -> Bytes.Bytes -> Handshake -> Maybe ( Bytes.Bytes, Handshake )
decryptAndHash counter ciphertext state =
    Crypto.aesGcmDecrypt { key = state.key, iv = nonce counter, aad = state.hash } ciphertext
        |> Maybe.map (\plaintext -> ( plaintext, { state | hash = mixHash state.hash ciphertext } ))


dh : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
dh private public =
    Curve25519.sharedSecret private public |> Maybe.withDefault empty


nonce : Int -> Bytes.Bytes
nonce counter =
    Bytes.Encode.encode (Bytes.Encode.sequence [ Bytes.Encode.unsignedInt32 Bytes.BE 0, Bytes.Encode.unsignedInt32 Bytes.BE 0, Bytes.Encode.unsignedInt32 Bytes.BE counter ])



-- FRAMES AND PROTOBUF


frame : Bytes.Bytes -> Bytes.Bytes
frame payload =
    let
        n =
            Bytes.width payload
    in
    Bytes.Encode.encode (Bytes.Encode.sequence [ Bytes.Encode.unsignedInt8 (n // 65536), Bytes.Encode.unsignedInt16 Bytes.BE (modBy 65536 n), Bytes.Encode.bytes payload ])


frames : Bytes.Bytes -> ( List Bytes.Bytes, Bytes.Bytes )
frames buffer =
    let
        step ( remaining, acc ) =
            if remaining < 3 then
                Bytes.Decode.map (\rest -> Bytes.Decode.Done ( List.reverse acc, rest )) (Bytes.Decode.bytes remaining)

            else
                Bytes.Decode.map2 (\hi lo -> hi * 65536 + lo) Bytes.Decode.unsignedInt8 (Bytes.Decode.unsignedInt16 Bytes.BE)
                    |> Bytes.Decode.andThen
                        (\length ->
                            if remaining - 3 >= length then
                                Bytes.Decode.map (\f -> Bytes.Decode.Loop ( remaining - 3 - length, f :: acc )) (Bytes.Decode.bytes length)

                            else
                                Bytes.Decode.fail
                        )
    in
    Bytes.Decode.decode (Bytes.Decode.loop ( Bytes.width buffer, [] ) step) buffer
        |> Maybe.withDefault ( [], buffer )


message : List ( Int, Protobuf.Encode.Encoder ) -> Bytes.Bytes
message fields =
    Protobuf.Encode.encode (Protobuf.Encode.message fields)


field : Bytes.Bytes -> Protobuf.Encode.Encoder
field =
    Protobuf.Encode.bytes


{-| A length-delimited field's bytes, if present.
-}
decodeField : Int -> Bytes.Bytes -> Maybe Bytes.Bytes
decodeField number =
    Protobuf.Decode.decode (Protobuf.Decode.message Nothing [ Protobuf.Decode.optional number (Protobuf.Decode.map Just Protobuf.Decode.bytes) always ])
        >> Maybe.andThen identity



-- NODES AND BYTES


nodes : List BinaryNode.Node -> BinaryNode.Content
nodes =
    BinaryNode.Nodes


textNode : String -> String -> BinaryNode.Node
textNode tag text =
    { tag = tag, attrs = [], content = BinaryNode.Data (Bytes.Encode.encode (Bytes.Encode.string text)) }


firstChild : BinaryNode.Node -> Maybe String
firstChild node =
    case node.content of
        BinaryNode.Nodes (first :: _) ->
            Just first.tag

        _ ->
            Nothing


bytes : List Int -> Bytes.Bytes
bytes list =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 list))


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


empty : Bytes.Bytes
empty =
    concat []


slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length data =
    Bytes.Decode.decode (Bytes.Decode.bytes offset |> Bytes.Decode.andThen (\_ -> Bytes.Decode.bytes length)) data
        |> Maybe.withDefault empty


drop : Int -> Bytes.Bytes -> Bytes.Bytes
drop n data =
    slice n (Bytes.width data - n) data
