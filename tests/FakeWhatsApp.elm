module FakeWhatsApp exposing
    ( Output(..)
    , Server
    , addMember
    , anaJid
    , bobJid
    , carlaJid
    , carlaLid
    , config
    , connect
    , contactForgets
    , contactOnline
    , contactReceipt
    , contactReinstalls
    , contactRemovesDevice
    , contactRetries
    , contactSends
    , contactSendsMedia
    , contactSendsMessage
    , contactSendsUnreadable
    , contactTyping
    , disconnect
    , download
    , enterCode
    , forgetMedia
    , groupJid
    , http
    , inbox
    , keyRequests
    , leaves
    , media
    , memberSends
    , memberSendsMessage
    , messages
    , new
    , phoneChanges
    , phoneChangesTampered
    , phoneJid
    , phoneSendsHistory
    , phoneSharesKey
    , polls
    , preKeys
    , published
    , receive
    , received
    , refuseNext
    , removeMember
    , renameGroup
    , rotateKey
    , scanQr
    , sends
    , serverCountsPreKeys
    , servesSnapshots
    , syncRequests
    )

{-| A WhatsApp chat server (and the phone that links to it) small enough to
test against: the Noise responder with its own certificate chain, QR linking,
login, the iq queries a fresh device makes, and people with real Signal
sessions: Ana and Bob, contacts, and the account's phone. The three of them
and our client are a group, whose members write with sender keys of their
own. The phone also keeps the account's app-state collections, shares their
key, and the server serves them. Pure, like the client. A media CDN answers
HTTP (`http`): uploads authorised by the `media_conn` it hands out, and
downloads of what was uploaded.
-}

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Curve25519
import Dict
import Drbg
import Flate
import Protobuf.Decode
import Protobuf.Encode
import Protobuf.Types.Int64
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Client as Client
import WhatsApp.Creds as Creds
import WhatsApp.MediaCrypto as MediaCrypto
import WhatsApp.Message as Message
import WhatsApp.SenderKey as SenderKey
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
    , oneTime : List { id : Int, public : Bytes.Bytes }
    , parties : Dict.Dict String Party
    , group : { subject : String, members : List String }
    , clock : Int
    , refuse : Bool
    , cdn : Dict.Dict String Bytes.Bytes
    , appKeys : List { id : Bytes.Bytes, data : Bytes.Bytes }
    , collections : Dict.Dict String Collection
    , published : List ( String, AppState.Action )
    , syncRequests : List (List (List ( String, String )))
    , keyRequests : List (List String)
    , snapshots : Bool
    , linking : Maybe Linking
    , anaOnline : Bool
    }


{-| A device asked to link with a pairing code: the phone number it named, its
wrapped pairing key, and, once the user typed the code on the phone, the
phone's pairing key pair and the device's (unwrapped with what was typed).
-}
type alias Linking =
    { jid : String
    , wrapped : Bytes.Bytes
    , ref : Bytes.Bytes
    , typed : Maybe { ephemeral : Creds.KeyPair, companion : Bytes.Bytes }
    }


{-| Someone with a WhatsApp device of their own: their keys, their session with
our client, and the texts they got from it (with the chat it was meant for,
for copies on the phone and group messages). In the group they have a sender
key of their own, and our client's once it handed it over. When they can't
decrypt a message they send a retry receipt (with their keys if `keys`);
`failures` counts them by message id. `outbox` holds what they wrote by id,
to send again when asked. `got` is every message they decrypted, newest first.
-}
type alias Party =
    { name : String
    , creds : Creds.Creds
    , preKey : Creds.KeyPair
    , session : Maybe Signal.Session
    , drbg : Drbg.Drbg
    , inbox : List { id : String, chat : Maybe String, text : String }
    , senderKey : Maybe SenderKey.Mine
    , clientKey : Maybe SenderKey.Theirs
    , keys : Bool
    , failures : Dict.Dict String Int
    , outbox : Dict.Dict String String
    , got : List Message.Message
    , plain : List Bytes.Bytes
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
                , oneTime = []
                , parties = Dict.fromList [ ( anaJid, party 21 "Ana" ), ( ownerJid, party 22 "Me" ), ( ownerLid, party 22 "Me" ), ( bobJid, party 23 "Bob" ), ( carlaLid, party 24 "Carla" ) ]
                , group = { subject = "Weekend plans", members = [ anaJid, bobJid, ownerJid ] }
                , clock = 1765700000
                , refuse = False
                , cdn = Dict.empty
                , appKeys = [ appKey ]
                , collections = Dict.empty
                , published = []
                , syncRequests = []
                , keyRequests = []
                , snapshots = False
                , linking = Nothing
                , anaOnline = False
                }

        _ ->
            Debug.todo "cannot make server keys"


party : Int -> String -> Party
party n name =
    let
        drbg0 =
            Drbg.fromSeed (bytes (List.repeat 32 n))
    in
    case Creds.generate drbg0 |> Maybe.andThen (\( c, d ) -> Creds.keyPair d |> Maybe.map (\( k, d2 ) -> ( c, k, d2 ))) of
        Just ( c, k, d ) ->
            { name = name, creds = c, preKey = k, session = Nothing, drbg = d, inbox = [], senderKey = Nothing, clientKey = Nothing, keys = False, failures = Dict.empty, outbox = Dict.empty, got = [], plain = [] }

        Nothing ->
            Debug.todo "party keys"


anaJid : String
anaJid =
    "4915550001@s.whatsapp.net"


bobJid : String
bobJid =
    "4915550002@s.whatsapp.net"


groupJid : String
groupJid =
    "120363000000000001@g.us"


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


{-| Every message someone decrypted from our client, oldest first.
-}
messages : String -> Server -> List Message.Message
messages jid (Server model) =
    Dict.get jid model.parties |> Maybe.map (.got >> List.reverse) |> Maybe.withDefault []


{-| The PBKDF2 rounds a pairing code is stretched with here: WhatsApp's
131072 take over a second each time.
-}
rounds : Int
rounds =
    2


{-| Where the client should connect, trusting this server's root key.
-}
config : Server -> Client.Server
config (Server model) =
    { url = "wss://whatsapp.test/ws/chat", root = model.root.public, rounds = rounds }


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
            result [] (Server { model | preKeys = model.preKeys + List.length uploaded, bundle = uploadedBundle node, oneTime = List.filterMap oneTimeKey uploaded })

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
            if BinaryNode.attr "category" node == Just "peer" then
                peerMessage node server

            else
                deliverToParties node server

        ( "iq", Just "w:sync:app:state", _ ) ->
            appStateQuery node server

        ( "iq", Just "w:g2", Just "create" ) ->
            if model.refuse then
                -- never answers
                ( Server { model | refuse = False }, [] )

            else
                createGroup id node server

        ( "iq", Just "w:g2", Just "participating" ) ->
            -- of the groups in `history`, we are still in one
            result
                [ { tag = "groups"
                  , attrs = []
                  , content =
                        nodes
                            [ { tag = "group"
                              , attrs = [ ( "id", "120363000000000000" ), ( "subject", "Family 2.0" ), ( "creator", anaJid ) ]
                              , content = nodes [ { tag = "participant", attrs = [ ( "jid", anaJid ) ], content = BinaryNode.Empty } ]
                              }
                            ]
                  }
                ]
                server

        ( "iq", Just "w:g2", _ ) ->
            sendNode
                (\_ ->
                    { tag = "iq"
                    , attrs = [ ( "from", groupJid ), ( "type", "result" ), ( "id", id ) ]
                    , content =
                        nodes
                            [ { tag = "group"
                              , attrs = [ ( "id", "120363000000000001" ), ( "subject", model.group.subject ), ( "creator", anaJid ), ( "creation", "1765600000" ), ( "addressing_mode", "pn" ) ]
                              , content =
                                    nodes
                                        (List.map
                                            (\member ->
                                                { tag = "participant"
                                                , attrs =
                                                    ( "jid", member )
                                                        :: (if member == anaJid then
                                                                [ ( "type", "superadmin" ) ]

                                                            else
                                                                []
                                                           )
                                                , content = BinaryNode.Empty
                                                }
                                            )
                                            model.group.members
                                        )
                              }
                            ]
                    }
                )
                server

        ( "receipt", _, _ ) ->
            if BinaryNode.attr "type" node == Just "retry" then
                contactResends node server

            else
                ( server, [] )

        ( "iq", Just "passive", _ ) ->
            result [] server

        ( "iq", Just "w:p", _ ) ->
            result [] server

        ( "iq", Just "w:m", Just "media_conn" ) ->
            result
                [ { tag = "media_conn"
                  , attrs = [ ( "auth", cdnAuth ), ( "ttl", "300" ) ]
                  , content = nodes [ { tag = "host", attrs = [ ( "hostname", "mmg.whatsapp.net" ) ], content = BinaryNode.Empty } ]
                  }
                ]
                server

        ( "iq", _, Just "pair-device-sign" ) ->
            -- Linked: the server restarts the stream so the device logs in.
            sendNode (\_ -> { tag = "stream:error", attrs = [ ( "code", "515" ) ], content = BinaryNode.Empty }) server

        ( "iq", Just "md", Just "link_code_companion_reg" ) ->
            linkCode id node server

        ( "presence", _, _ ) ->
            if BinaryNode.attr "type" node == Just "subscribe" && BinaryNode.attr "to" node == Just anaJid then
                sendNode (\_ -> anaPresence model) server

            else
                ( server, [] )

        _ ->
            ( server, [] )



-- MESSAGES


{-| Ana writes to our client: a `pkmsg` that starts a session from the
uploaded bundle the first time, a `msg` after that.
-}
contactSends : String -> Server -> ( Server, List Output )
contactSends said =
    contactSendsMessage (Message.text said)


{-| Ana sends any encoded `Message`: a reaction, an edit, a reply, …
-}
contactSendsMessage : Bytes.Bytes -> Server -> ( Server, List Output )
contactSendsMessage =
    sends anaJid [ ( "notify", "Ana" ) ]


{-| Someone (Ana, or the phone) sends our client a message.
-}
sends : String -> List ( String, String ) -> Bytes.Bytes -> Server -> ( Server, List Output )
sends from extra plaintext ((Server model) as server) =
    case ( Dict.get from model.parties, model.bundle ) of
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
                            Signal.encrypt ana.creds (Message.pad (firstByte random) plaintext) session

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
                            , attrs = [ ( "from", from ), ( "id", "ANA" ++ id ), ( "t", String.fromInt clock ), ( "type", "text" ) ] ++ extra
                            , content = nodes [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ) ], content = BinaryNode.Data ciphertext } ]
                            }
                        )
                        (Server { model | clock = clock, parties = Dict.insert from { ana | session = Just next, drbg = drbg2 } model.parties })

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
            party 31 "Ana"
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


{-| The server refuses the next message our client sends: an `<ack>` with an
error, and nobody gets it.
-}
refuseNext : Server -> ( Server, List Output )
refuseNext (Server model) =
    ( Server { model | refuse = True }, [] )


{-| A message from our client: each participant decrypts their copy (a
resend to one device carries a bare `<enc>`), then the server acks it. Whoever
can't decrypt theirs asks for it again.
-}
deliverToParties : BinaryNode.Node -> Server -> ( Server, List Output )
deliverToParties node ((Server model) as server) =
    if model.refuse then
        sendNode
            (\_ ->
                { tag = "ack"
                , attrs = [ ( "class", "message" ), ( "id", BinaryNode.attr "id" node |> Maybe.withDefault "" ), ( "from", BinaryNode.attr "to" node |> Maybe.withDefault "" ), ( "error", "479" ) ]
                , content = BinaryNode.Empty
                }
            )
            (Server { model | refuse = False })

    else
        delivered node server


delivered : BinaryNode.Node -> Server -> ( Server, List Output )
delivered node (Server model) =
    let
        messageId =
            BinaryNode.attr "id" node |> Maybe.withDefault ""

        participants =
            case BinaryNode.child "participants" node of
                Just list ->
                    BinaryNode.children "to" list

                Nothing ->
                    [ { node | attrs = [ ( "jid", BinaryNode.attr "to" node |> Maybe.withDefault "" ) ] } ]

        ( direct, failed ) =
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
                            if kind == "pkmsg" || kind == "msg" then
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
                                                ( Dict.insert jid (took messageId decoded.destination decoded { p | session = Just d.session, drbg = d.drbg, plain = d.plaintext :: p.plain }) acc, lost )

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

                            else
                                ( acc, lost )

                        _ ->
                            ( acc, lost )
                )
                ( model.parties, [] )
                participants

        skmsg =
            BinaryNode.children "enc" node
                |> List.filter (\enc -> BinaryNode.attr "type" enc == Just "skmsg")
                |> List.filterMap
                    (\enc ->
                        case enc.content of
                            BinaryNode.Data ciphertext ->
                                Just ciphertext

                            _ ->
                                Nothing
                    )
                |> List.head

        parties =
            case ( BinaryNode.attr "to" node == Just groupJid, skmsg ) of
                ( True, Just ciphertext ) ->
                    -- every member reads the group message with our client's sender key
                    List.foldl
                        (\member acc ->
                            case Dict.get member acc |> Maybe.andThen (\p -> p.clientKey |> Maybe.map (Tuple.pair p)) of
                                Just ( p, theirs ) ->
                                    case SenderKey.decrypt ciphertext theirs of
                                        Ok ( plaintext, next ) ->
                                            case Message.unpad plaintext |> Maybe.andThen Message.decode of
                                                Just decoded ->
                                                    Dict.insert member (took messageId (Just groupJid) decoded { p | clientKey = Just next, plain = plaintext :: p.plain }) acc

                                                Nothing ->
                                                    acc

                                        Err _ ->
                                            acc

                                Nothing ->
                                    acc
                        )
                        direct
                        model.group.members

                _ ->
                    direct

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


{-| A party takes in a message from our client: the group sender key it
hands over, and what it says (`chat` set on copies and group messages).
-}
took : String -> Maybe String -> Message.Message -> Party -> Party
took messageId chat decoded p0 =
    let
        p =
            { p0 | got = decoded :: p0.got }

        keyed =
            case decoded.distribution of
                Just d ->
                    case SenderKey.process d.bytes p.clientKey of
                        Ok theirs ->
                            { p | clientKey = Just theirs }

                        Err _ ->
                            p

                Nothing ->
                    p
    in
    case decoded.body of
        Message.Text t ->
            { keyed | inbox = { id = messageId, chat = chat, text = t } :: keyed.inbox }

        _ ->
            keyed



-- THE GROUP


{-| A member writes to the group: one `skmsg` under their sender key, with
the key itself for our client the first time (over their 1:1 session, a
`pkmsg` that starts it if need be), in the same stanza, as the server
delivers them.
-}
memberSends : String -> String -> Server -> ( Server, List Output )
memberSends member said =
    memberSendsMessage member (Message.text said)


{-| A member sends the group any encoded `Message`.
-}
memberSendsMessage : String -> Bytes.Bytes -> Server -> ( Server, List Output )
memberSendsMessage member plaintext ((Server model) as server) =
    case Dict.get member model.parties of
        Just p ->
            let
                ( key, handover, drbg1 ) =
                    case p.senderKey of
                        Just existing ->
                            ( existing, Nothing, p.drbg )

                        Nothing ->
                            let
                                ( created, d ) =
                                    SenderKey.create p.drbg
                            in
                            ( created, Just (SenderKey.distribution created), d )

                ( random, drbg2 ) =
                    Drbg.bytes 1 drbg1

                ( ciphertext, advanced, drbg3 ) =
                    SenderKey.encrypt (Message.pad (firstByte random) plaintext) drbg2 key

                sealed =
                    case handover of
                        Just distribution ->
                            sealFor member { p | drbg = drbg3 } (Message.distribution { groupId = groupJid, bytes = distribution } empty) model
                                |> Maybe.map (\( sealedParty, enc ) -> ( sealedParty, [ enc ] ))

                        Nothing ->
                            Just ( { p | drbg = drbg3 }, [] )

                clock =
                    model.clock + 60
            in
            case sealed of
                Just ( sender, encs ) ->
                    sendNode
                        (\id ->
                            { tag = "message"
                            , attrs = [ ( "from", groupJid ), ( "participant", member ), ( "id", "G" ++ id ), ( "t", String.fromInt clock ), ( "type", "text" ), ( "notify", p.name ) ]
                            , content = nodes (encs ++ [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", "skmsg" ) ], content = BinaryNode.Data ciphertext } ])
                            }
                        )
                        (Server { model | clock = clock, parties = Dict.insert member { sender | senderKey = Just advanced } model.parties })

                Nothing ->
                    ( server, [] )

        Nothing ->
            ( server, [] )


{-| A party encrypts for our client over their 1:1 session, starting it from
the bundle our client uploaded (each party with a one-time pre-key of its
own) when there is none yet.
-}
sealFor : String -> Party -> Bytes.Bytes -> Model -> Maybe ( Party, BinaryNode.Node )
sealFor jid p plaintext model =
    let
        index =
            [ anaJid, bobJid, ownerJid ]
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, j ) -> j == jid)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0

        started =
            case p.session of
                Just session ->
                    Just ( session, p.drbg )

                Nothing ->
                    model.bundle
                        |> Maybe.andThen (\b -> Signal.initiate p.creds { b | preKey = List.head (List.drop index model.oneTime) } p.drbg Nothing |> Result.toMaybe)
    in
    started
        |> Maybe.map
            (\( session, drbg ) ->
                let
                    ( random, drbg2 ) =
                        Drbg.bytes 1 drbg

                    ( encrypted, next ) =
                        Signal.encrypt p.creds (Message.pad (firstByte random) plaintext) session

                    ( kind, ciphertext ) =
                        case encrypted of
                            Signal.Pkmsg b ->
                                ( "pkmsg", b )

                            Signal.Msg b ->
                                ( "msg", b )
                in
                ( { p | session = Just next, drbg = drbg2 }
                , { tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ) ], content = BinaryNode.Data ciphertext }
                )
            )


{-| Our client creates a group: it gets the group, then a notification about
it. Strangers (who aren't in `parties`) only join by invitation, a name of
more than 100 characters is not acceptable, and a LID without its phone number
is a bad request.
-}
createGroup : String -> BinaryNode.Node -> Server -> ( Server, List Output )
createGroup id node (Server model) =
    let
        create =
            BinaryNode.child "create" node

        subject =
            create |> Maybe.andThen (BinaryNode.attr "subject") |> Maybe.withDefault ""

        clock =
            model.clock + 60

        wanted =
            create |> Maybe.map (BinaryNode.children "participant") |> Maybe.withDefault []

        numberless =
            List.any (\p -> (BinaryNode.attr "jid" p |> Maybe.map (String.endsWith "@lid")) == Just True && BinaryNode.attr "phone_number" p == Nothing) wanted

        refusal code text =
            together [ answer "error" [ { tag = "error", attrs = [ ( "code", code ), ( "text", text ) ], content = BinaryNode.Empty } ] ] (Server model)

        member attrs =
            let
                jid =
                    Dict.fromList attrs |> Dict.get "jid" |> Maybe.withDefault ""
            in
            { tag = "participant"
            , attrs =
                attrs
                    ++ (if jid == ownerJid then
                            [ ( "type", "superadmin" ) ]

                        else if Dict.member jid model.parties then
                            []

                        else
                            [ ( "error", "403" ) ]
                       )
            , content = BinaryNode.Empty
            }

        group =
            { tag = "group"
            , attrs = [ ( "id", "120363000000000002" ), ( "subject", subject ), ( "creator", ownerJid ), ( "creation", String.fromInt clock ), ( "addressing_mode", "pn" ) ]
            , content = nodes (List.map member ([ ( "jid", ownerJid ) ] :: List.map .attrs wanted))
            }

        answer kind children =
            \_ -> { tag = "iq", attrs = [ ( "from", "@g.us" ), ( "type", kind ), ( "id", id ) ], content = nodes children }
    in
    if numberless then
        refusal "400" "bad-request"

    else if BinaryNode.attr "to" node /= Just "@g.us" || String.length subject > 100 then
        refusal "406" "not-acceptable"

    else
        together
            [ answer "result" [ group ]
            , \notification ->
                { tag = "notification"
                , attrs = [ ( "from", "120363000000000002@g.us" ), ( "id", notification ), ( "participant", ownerJid ), ( "t", String.fromInt clock ), ( "type", "w:gp2" ) ]
                , content = nodes [ { tag = "create", attrs = [ ( "type", "new" ) ], content = nodes [ group ] } ]
                }
            ]
            (Server { model | clock = clock })


{-| Ana, the group's admin, renames it.
-}
renameGroup : String -> Server -> ( Server, List Output )
renameGroup subject =
    groupChanges (\g -> { g | subject = subject })
        { tag = "subject", attrs = [ ( "subject", subject ), ( "s_o", anaJid ) ], content = BinaryNode.Empty }


{-| Ana removes someone from the group.
-}
removeMember : String -> Server -> ( Server, List Output )
removeMember jid =
    groupChanges (\g -> { g | members = List.filter ((/=) jid) g.members })
        { tag = "remove", attrs = [], content = nodes [ { tag = "participant", attrs = [ ( "jid", jid ) ], content = BinaryNode.Empty } ] }


{-| Ana adds someone to the group.
-}
addMember : String -> Server -> ( Server, List Output )
addMember jid =
    groupChanges (\g -> { g | members = g.members ++ [ jid ] })
        { tag = "add", attrs = [], content = nodes [ { tag = "participant", attrs = [ ( "jid", jid ) ], content = BinaryNode.Empty } ] }


{-| Someone leaves the group while our client isn't looking: it only learns
from the group's metadata.
-}
leaves : String -> Server -> Server
leaves jid (Server model) =
    let
        group =
            model.group
    in
    Server { model | group = { group | members = List.filter ((/=) jid) group.members } }


groupChanges : ({ subject : String, members : List String } -> { subject : String, members : List String }) -> BinaryNode.Node -> Server -> ( Server, List Output )
groupChanges change child (Server model) =
    let
        clock =
            model.clock + 60
    in
    sendNode
        (\id ->
            { tag = "notification"
            , attrs = [ ( "from", groupJid ), ( "id", id ), ( "participant", anaJid ), ( "notify", "Ana" ), ( "t", String.fromInt clock ), ( "type", "w:gp2" ) ]
            , content = nodes [ child ]
            }
        )
        (Server { model | clock = clock, group = change model.group })


oneTimeKey : BinaryNode.Node -> Maybe { id : Int, public : Bytes.Bytes }
oneTimeKey key =
    let
        bytesOf tag =
            BinaryNode.child tag key
                |> Maybe.andThen
                    (\n ->
                        case n.content of
                            BinaryNode.Data b ->
                                Just b

                            _ ->
                                Nothing
                    )
    in
    Maybe.map2 (\id public -> { id = id, public = public }) (bytesOf "id" |> Maybe.andThen bigEndian) (bytesOf "value")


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



-- MEDIA


cdnAuth : String
cdnAuth =
    "fake+auth/="


{-| The media CDN: `POST /mms/<type>/<token>?auth=…&token=…` stores the body
under a path named after its hash (if the auth and token are right), `GET`
serves what is stored.
-}
http : { method : String, url : String, body : Bytes.Bytes } -> Server -> ( Server, { status : Int, body : Bytes.Bytes } )
http request ((Server model) as server) =
    let
        path =
            case String.split "/" request.url of
                "https:" :: "" :: "mmg.whatsapp.net" :: rest ->
                    Just ("/" ++ String.join "/" rest)

                _ ->
                    Nothing

        token =
            MediaCrypto.uploadToken (Crypto.sha256 request.body)

        notFound =
            ( server, { status = 404, body = empty } )
    in
    case ( request.method, path ) of
        ( "GET", Just p ) ->
            case Dict.get p model.cdn of
                Just data ->
                    ( server, { status = 200, body = data } )

                Nothing ->
                    notFound

        ( "POST", Just p ) ->
            case String.split "?" p of
                [ route, query ] ->
                    if List.member route (List.map (\kind -> kind ++ "/" ++ token) [ "/mms/image", "/mms/video", "/mms/audio", "/mms/document" ]) && query == "auth=fake%2Bauth%2F%3D&token=" ++ token then
                        let
                            stored =
                                "/v/t62.7118-24/" ++ token ++ "?ccb=11-4"
                        in
                        ( Server { model | cdn = Dict.insert stored request.body model.cdn }
                        , { status = 200, body = utf8 ("{\"url\":\"https://mmg.whatsapp.net" ++ stored ++ "\",\"direct_path\":\"" ++ stored ++ "\"}") }
                        )

                    else
                        ( server, { status = 401, body = empty } )

                _ ->
                    notFound

        _ ->
            notFound


{-| Encrypts a file and puts it on the CDN, as a phone does before sending.
-}
upload : MediaCrypto.Kind -> Bytes.Bytes -> Server -> ( Server, MediaCrypto.Reference )
upload kind content (Server model) =
    let
        ( key, drbg ) =
            Drbg.bytes 32 model.drbg

        encrypted =
            MediaCrypto.encrypt kind key content
                |> Maybe.withDefault { data = empty, sha256 = empty, encSha256 = empty, length = 0 }

        path =
            "/phone/" ++ MediaCrypto.uploadToken encrypted.encSha256
    in
    ( Server { model | drbg = drbg, cdn = Dict.insert path encrypted.data model.cdn }
    , { key = key, path = Just path, url = Just ("https://mmg.whatsapp.net" ++ path), sha256 = Just encrypted.sha256, encSha256 = Just encrypted.encSha256, length = Just encrypted.length }
    )


{-| Ana sends a file: an image, a document, …, with a caption and a
thumbnail.
-}
contactSendsMedia : { kind : Message.Kind, content : Bytes.Bytes, mimetype : String, caption : Maybe String, name : Maybe String } -> Server -> ( Server, List Output )
contactSendsMedia file server =
    let
        cryptoKind =
            case file.kind of
                Message.Image ->
                    MediaCrypto.Image

                Message.Video ->
                    MediaCrypto.Video

                Message.Audio ->
                    MediaCrypto.Audio

                Message.Document ->
                    MediaCrypto.Document

                Message.Sticker ->
                    MediaCrypto.Sticker

        ( uploaded, reference ) =
            upload cryptoKind file.content server
    in
    sends anaJid
        [ ( "notify", "Ana" ) ]
        (Message.media
            { kind = file.kind
            , caption = file.caption
            , mimetype = Just file.mimetype
            , name = file.name
            , thumbnail = Just (bytes [ 255, 216, 255, 224 ])
            , reference = Just reference
            , timestamp = Just 1765700000
            , voice = Nothing
            }
        ).bytes
        uploaded


{-| The media messages someone got from our client, oldest first.
-}
media : String -> Server -> List Message.MediaMessage
media jid (Server model) =
    Dict.get jid model.parties
        |> Maybe.map .got
        |> Maybe.withDefault []
        |> List.reverse
        |> List.filterMap
            (\m ->
                case m.body of
                    Message.Media file ->
                        Just file

                    _ ->
                        Nothing
            )


{-| The polls someone got from our client, oldest first. `selectable` is how
many options they can pick, 0 for any number; `secret` is in base64.
-}
polls : String -> Server -> List { question : String, options : List String, selectable : Int, secret : Maybe String }
polls jid (Server model) =
    let
        option =
            Protobuf.Decode.message "" [ Protobuf.Decode.optional 1 Protobuf.Decode.string always ]

        poll =
            Protobuf.Decode.message { question = "", options = [], selectable = -1, secret = Nothing }
                [ Protobuf.Decode.optional 2 Protobuf.Decode.string (\v p -> { p | question = v })
                , Protobuf.Decode.repeated 3 option .options (\v p -> { p | options = v })
                , Protobuf.Decode.optional 4 Protobuf.Decode.uint32 (\v p -> { p | selectable = v })
                ]

        context =
            Protobuf.Decode.message Nothing [ Protobuf.Decode.optional 3 (Protobuf.Decode.map (Base64.fromBytes >> Just) Protobuf.Decode.bytes) always ]

        content =
            Protobuf.Decode.message { poll = Nothing, secret = Nothing }
                [ Protobuf.Decode.optional 35 context (\v m -> { m | secret = v })
                , Protobuf.Decode.optional 49 poll (\v m -> { m | poll = Just v })
                , Protobuf.Decode.optional 64 poll (\v m -> { m | poll = Just v })
                ]
    in
    Dict.get jid model.parties
        |> Maybe.map .plain
        |> Maybe.withDefault []
        |> List.reverse
        |> List.filterMap
            (Message.unpad
                >> Maybe.andThen (Protobuf.Decode.decode content)
                >> Maybe.andThen (\m -> Maybe.map (\p -> { p | secret = m.secret }) m.poll)
            )


{-| The CDN lets every file expire.
-}
forgetMedia : Server -> Server
forgetMedia (Server model) =
    Server { model | cdn = Dict.empty }


{-| What the CDN holds at a reference's path.
-}
download : MediaCrypto.Reference -> Server -> Maybe Bytes.Bytes
download reference (Server model) =
    reference.path |> Maybe.andThen (\p -> Dict.get p model.cdn)


{-| The phone sends a chunk of history (sync type 3, recent) as a blob on the
CDN: conversations with a name and their messages, newest first like the
phone lists them.
-}
phoneSendsHistory : List { chat : String, name : String, messages : List { id : String, fromMe : Bool, text : String, timestamp : Int } } -> Server -> ( Server, List Output )
phoneSendsHistory conversations server =
    let
        int64 n =
            Protobuf.Encode.uint64 (Protobuf.Types.Int64.fromInts 0 n)

        webMessage chat m =
            message
                [ ( 1, Protobuf.Encode.message [ ( 1, Protobuf.Encode.string chat ), ( 2, Protobuf.Encode.bool m.fromMe ), ( 3, Protobuf.Encode.string m.id ) ] )
                , ( 2, field (Message.text m.text) )
                , ( 3, int64 m.timestamp )
                ]

        conversation c =
            Protobuf.Encode.message
                [ ( 1, Protobuf.Encode.string c.chat )
                , ( 2, Protobuf.Encode.list (\m -> Protobuf.Encode.message [ ( 1, field (webMessage c.chat m) ), ( 2, int64 1 ) ]) (List.reverse c.messages) )
                , ( 13, Protobuf.Encode.string c.name )
                ]

        chunk =
            message
                [ ( 1, Protobuf.Encode.int32 3 )
                , ( 2, Protobuf.Encode.list conversation conversations )
                , ( 5, Protobuf.Encode.uint32 1 )
                , ( 6, Protobuf.Encode.uint32 100 )
                ]

        ( uploaded, reference ) =
            upload MediaCrypto.History (Flate.deflateZlib chunk) server

        notification =
            message
                [ ( 12
                  , Protobuf.Encode.message
                        [ ( 2, Protobuf.Encode.int32 5 )
                        , ( 6
                          , Protobuf.Encode.message
                                [ ( 1, field (Maybe.withDefault empty reference.sha256) )
                                , ( 2, int64 (Maybe.withDefault 0 reference.length) )
                                , ( 3, field reference.key )
                                , ( 4, field (Maybe.withDefault empty reference.encSha256) )
                                , ( 5, Protobuf.Encode.string (Maybe.withDefault "" reference.path) )
                                , ( 6, Protobuf.Encode.int32 3 )
                                , ( 7, Protobuf.Encode.uint32 1 )
                                , ( 9, Protobuf.Encode.uint32 100 )
                                ]
                          )
                        ]
                  )
                ]
    in
    sends ownerJid [ ( "category", "peer" ) ] notification uploaded


utf8 : String -> Bytes.Bytes
utf8 string =
    Bytes.Encode.encode (Bytes.Encode.string string)



-- THE PHONE


{-| The phone scanned the QR: the server tells the device who it now belongs
to, signed by the account (`identity` and `advSecret` come from the QR).
-}
scanQr : { identity : Bytes.Bytes, advSecret : Bytes.Bytes } -> Server -> ( Server, List Output )
scanQr { identity, advSecret } (Server model) =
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



-- APP STATE


{-| A collection as the server keeps it: its state and every patch so far,
oldest first, with versions.
-}
type alias Collection =
    { state : AppState.State, patches : List AppState.Patch }


{-| The account's app-state keys, as the phone holds them: the first one is
the one it writes with.
-}
appKey : { id : Bytes.Bytes, data : Bytes.Bytes }
appKey =
    { id = bytes [ 1, 2, 3 ], data = bytes (List.range 0x30 0x4F) }


{-| Carla writes from her LID; her phone number is `carlaJid`.
-}
carlaLid : String
carlaLid =
    "55501@lid"


carlaJid : String
carlaJid =
    "4915550003@s.whatsapp.net"


ownerLid : String
ownerLid =
    "98765@lid"


collectionOf : AppState.Collection -> Model -> Collection
collectionOf c model =
    Dict.get (AppState.name c) model.collections |> Maybe.withDefault { state = AppState.empty, patches = [] }


keyring : Model -> Dict.Dict String AppState.Keys
keyring model =
    Dict.fromList (List.map (\k -> ( Base64.fromBytes k.id, AppState.expand k.data )) model.appKeys)


{-| The phone changes a chat (or saves a contact): a new patch, under its
current key, that the server announces with a `server_sync` notification.
-}
phoneChanges : String -> AppState.Modification -> Server -> ( Server, List Output )
phoneChanges jid modification =
    phoneWrites True jid modification


{-| The same, but the patch MAC is garbage.
-}
phoneChangesTampered : String -> AppState.Modification -> Server -> ( Server, List Output )
phoneChangesTampered jid modification =
    phoneWrites False jid modification


phoneWrites : Bool -> String -> AppState.Modification -> Server -> ( Server, List Output )
phoneWrites intact jid modification ((Server model) as server) =
    let
        input =
            AppState.patchFor jid modification ((model.clock + 30) * 1000)

        current =
            collectionOf input.collection model

        ( iv, drbg ) =
            Drbg.bytes 16 model.drbg
    in
    case List.head model.appKeys |> Maybe.andThen (\k -> AppState.encodePatch input { id = k.id, keys = AppState.expand k.data } current.state iv) of
        Just encoded ->
            let
                patch =
                    encoded.patch
            in
            sendNode
                (\id ->
                    { tag = "notification"
                    , attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "server_sync" ), ( "id", id ) ]
                    , content = nodes [ { tag = "collection", attrs = [ ( "name", AppState.name input.collection ), ( "version", String.fromInt encoded.state.version ) ], content = BinaryNode.Empty } ]
                    }
                )
                (Server
                    { model
                        | drbg = drbg
                        , clock = model.clock + 30
                        , collections =
                            Dict.insert (AppState.name input.collection)
                                { state = encoded.state
                                , patches =
                                    current.patches
                                        ++ [ if intact then
                                                patch

                                             else
                                                { patch | patchMac = bytes (List.repeat 32 0) }
                                           ]
                                }
                                model.collections
                    }
                )

        Nothing ->
            ( server, [] )


{-| The phone starts writing with a new key, without sharing it yet.
-}
rotateKey : Server -> Server
rotateKey (Server model) =
    Server { model | appKeys = { id = bytes [ 4, 5, 6 ], data = bytes (List.range 0x50 0x6F) } :: model.appKeys }


{-| The phone shares its current app-state key with our device.
-}
phoneSharesKey : Server -> ( Server, List Output )
phoneSharesKey ((Server model) as server) =
    phoneSends (keyShare (List.take 1 model.appKeys)) server


keyShare : List { id : Bytes.Bytes, data : Bytes.Bytes } -> Bytes.Bytes
keyShare keys =
    message
        [ ( 12
          , Protobuf.Encode.message
                [ ( 2, Protobuf.Encode.int32 6 )
                , ( 7
                  , Protobuf.Encode.message
                        [ ( 1
                          , Protobuf.Encode.list
                                (\k -> Protobuf.Encode.message [ ( 1, Protobuf.Encode.message [ ( 1, field k.id ) ] ), ( 2, Protobuf.Encode.message [ ( 1, field k.data ) ] ) ])
                                keys
                          )
                        ]
                  )
                ]
          )
        ]


{-| A peer message from the account's phone to our device (it starts its
session without a one-time pre-key: Ana may have used the uploaded one).
-}
phoneSends : Bytes.Bytes -> Server -> ( Server, List Output )
phoneSends plaintext ((Server model) as server) =
    case ( Dict.get ownerJid model.parties, model.bundle ) of
        ( Just phone, Just clientBundle ) ->
            let
                started =
                    case phone.session of
                        Just session ->
                            Just ( session, phone.drbg )

                        Nothing ->
                            Signal.initiate phone.creds { clientBundle | preKey = Nothing } phone.drbg Nothing |> Result.toMaybe
            in
            case started of
                Just ( session, drbg ) ->
                    let
                        ( random, drbg2 ) =
                            Drbg.bytes 1 drbg

                        ( encrypted, next ) =
                            Signal.encrypt phone.creds (Message.pad (firstByte random) plaintext) session

                        ( kind, ciphertext ) =
                            case encrypted of
                                Signal.Pkmsg b ->
                                    ( "pkmsg", b )

                                Signal.Msg b ->
                                    ( "msg", b )

                        clock =
                            model.clock + 1
                    in
                    sendNode
                        (\id ->
                            { tag = "message"
                            , attrs = [ ( "from", ownerJid ), ( "id", "PHONE" ++ id ), ( "t", String.fromInt clock ), ( "type", "text" ), ( "category", "peer" ) ]
                            , content = nodes [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ) ], content = BinaryNode.Data ciphertext } ]
                            }
                        )
                        (Server { model | clock = clock, parties = Dict.insert ownerJid { phone | session = Just next, drbg = drbg2 } model.parties })

                Nothing ->
                    ( server, [] )

        _ ->
            ( server, [] )


{-| A peer message from our device to the phone (on the session under our
LID): the phone answers a key request by sharing the keys it has.
-}
peerMessage : BinaryNode.Node -> Server -> ( Server, List Output )
peerMessage node (Server model) =
    let
        enc =
            BinaryNode.child "enc" node

        decrypted =
            case ( Dict.get ownerLid model.parties, Maybe.andThen (BinaryNode.attr "type") enc, Maybe.map .content enc ) of
                ( Just p, Just kind, Just (BinaryNode.Data ciphertext) ) ->
                    Signal.decrypt p.creds
                        (\id ->
                            if id == 1 then
                                Just p.preKey

                            else
                                Nothing
                        )
                        (if kind == "pkmsg" then
                            Signal.Pkmsg ciphertext

                         else
                            Signal.Msg ciphertext
                        )
                        p.drbg
                        p.session
                        |> Result.toMaybe
                        |> Maybe.map (\d -> ( { p | session = Just d.session, drbg = d.drbg }, Message.unpad d.plaintext |> Maybe.andThen keyRequestOf |> Maybe.withDefault [] ))

                _ ->
                    Nothing

        acked =
            sendNode (\_ -> { tag = "ack", attrs = [ ( "class", "message" ), ( "id", BinaryNode.attr "id" node |> Maybe.withDefault "" ), ( "from", ownerJid ) ], content = BinaryNode.Empty })
    in
    case decrypted of
        Just ( p, ids ) ->
            let
                requested =
                    List.map Base64.fromBytes ids

                ( afterAck, ackOut ) =
                    acked (Server { model | parties = Dict.insert ownerLid p model.parties, keyRequests = requested :: model.keyRequests })

                ( shared, shareOut ) =
                    phoneSends (keyShare (List.filter (\k -> List.member (Base64.fromBytes k.id) requested) model.appKeys)) afterAck
            in
            ( shared, ackOut ++ shareOut )

        Nothing ->
            acked (Server model)


keyRequestOf : Bytes.Bytes -> Maybe (List Bytes.Bytes)
keyRequestOf =
    let
        keyId =
            Protobuf.Decode.message Nothing [ Protobuf.Decode.optional 1 (Protobuf.Decode.map Just Protobuf.Decode.bytes) always ]

        request =
            Protobuf.Decode.message [] [ Protobuf.Decode.repeated 1 keyId identity always ] |> Protobuf.Decode.map (List.filterMap identity)

        protocol =
            Protobuf.Decode.message [] [ Protobuf.Decode.optional 8 request always ]
    in
    Protobuf.Decode.decode (Protobuf.Decode.message [] [ Protobuf.Decode.optional 12 protocol always ])


{-| A `w:sync:app:state` query: a patch of ours to accept, or collections
to serve. Unless `servesSnapshots`, a snapshot is never served: who asks
for one gets every patch from version 0, two patches per reply (with
`has_more_patches`).
-}
appStateQuery : BinaryNode.Node -> Server -> ( Server, List Output )
appStateQuery node (Server model) =
    let
        id =
            Maybe.withDefault "" (BinaryNode.attr "id" node)

        requested =
            BinaryNode.child "sync" node |> Maybe.map (BinaryNode.children "collection") |> Maybe.withDefault []

        reply content =
            { tag = "iq", attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "result" ), ( "id", id ) ], content = nodes content }

        refuse code =
            { tag = "iq", attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "error" ), ( "id", id ) ], content = nodes [ { tag = "error", attrs = [ ( "code", code ) ], content = BinaryNode.Empty } ] }

        logged =
            { model | syncRequests = List.map .attrs requested :: model.syncRequests }
    in
    case requested of
        [ only ] ->
            case ( BinaryNode.attr "name" only |> Maybe.andThen AppState.collection, BinaryNode.child "patch" only |> Maybe.map .content ) of
                ( Just c, Just (BinaryNode.Data patchBytes) ) ->
                    let
                        current =
                            collectionOf c logged
                    in
                    case AppState.patchFromBytes patchBytes of
                        Just patch ->
                            if BinaryNode.attr "version" only /= Just (String.fromInt current.state.version) then
                                sendNode (\_ -> refuse "409") (Server logged)

                            else
                                case AppState.decodePatches c [ ( patch, patch.mutations ) ] current.state (keyring logged) 0 of
                                    Ok decoded ->
                                        sendNode (\_ -> reply [ { tag = "sync", attrs = [], content = nodes [ { tag = "collection", attrs = [ ( "name", AppState.name c ), ( "version", String.fromInt decoded.state.version ) ], content = BinaryNode.Empty } ] } ])
                                            (Server
                                                { logged
                                                    | collections = Dict.insert (AppState.name c) { state = decoded.state, patches = current.patches ++ [ { patch | version = Just decoded.state.version } ] } logged.collections
                                                    , published = List.reverse (List.map (\m -> ( AppState.name c, m.action )) decoded.mutations) ++ logged.published
                                                }
                                            )

                                    Err _ ->
                                        sendNode (\_ -> refuse "400") (Server logged)

                        Nothing ->
                            sendNode (\_ -> refuse "400") (Server logged)

                _ ->
                    serveCollections requested reply (Server logged)

        _ ->
            serveCollections requested reply (Server logged)


serveCollections : List BinaryNode.Node -> (List BinaryNode.Node -> BinaryNode.Node) -> Server -> ( Server, List Output )
serveCollections requested reply server =
    let
        serve request ( (Server model) as acc, served ) =
            case BinaryNode.attr "name" request |> Maybe.andThen AppState.collection of
                Just c ->
                    let
                        current =
                            collectionOf c model

                        snapshot =
                            BinaryNode.attr "return_snapshot" request == Just "true"

                        since =
                            if snapshot then
                                0

                            else
                                BinaryNode.attr "version" request |> Maybe.andThen String.toInt |> Maybe.withDefault 0

                        newer =
                            List.filter (\p -> Maybe.withDefault 0 p.version > since) current.patches

                        page =
                            List.take 2 newer
                    in
                    if model.snapshots && snapshot && not (List.isEmpty current.patches) then
                        let
                            ( uploaded, reference ) =
                                upload MediaCrypto.AppState (snapshotOf c current model) acc
                        in
                        ( uploaded
                        , served
                            ++ [ { tag = "collection"
                                 , attrs = [ ( "name", AppState.name c ), ( "version", String.fromInt current.state.version ), ( "has_more_patches", "false" ) ]
                                 , content =
                                    nodes
                                        [ { tag = "snapshot"
                                          , attrs = []
                                          , content =
                                                BinaryNode.Data
                                                    (message
                                                        [ ( 1, field reference.key )
                                                        , ( 2, Protobuf.Encode.string (Maybe.withDefault "" reference.path) )
                                                        , ( 4, Protobuf.Encode.uint64 (Protobuf.Types.Int64.fromInts 0 (Maybe.withDefault 0 reference.length)) )
                                                        , ( 5, field (Maybe.withDefault empty reference.sha256) )
                                                        , ( 6, field (Maybe.withDefault empty reference.encSha256) )
                                                        ]
                                                    )
                                          }
                                        ]
                                 }
                               ]
                        )

                    else
                        ( acc
                        , served
                            ++ [ { tag = "collection"
                                 , attrs =
                                    [ ( "name", AppState.name c )
                                    , ( "version", List.reverse page |> List.head |> Maybe.andThen .version |> Maybe.withDefault current.state.version |> String.fromInt )
                                    , ( "has_more_patches"
                                      , if List.length newer > 2 then
                                            "true"

                                        else
                                            "false"
                                      )
                                    ]
                                 , content =
                                    if List.isEmpty page then
                                        nodes []

                                    else
                                        nodes [ { tag = "patches", attrs = [], content = nodes (List.map (\p -> { tag = "patch", attrs = [], content = BinaryNode.Data (AppState.patchToBytes p) }) page) } ]
                                 }
                               ]
                        )

                Nothing ->
                    ( acc, served ++ [ { tag = "collection", attrs = BinaryNode.attr "name" request |> Maybe.map (\n -> [ ( "name", n ) ]) |> Maybe.withDefault [], content = nodes [ { tag = "error", attrs = [ ( "code", "404" ), ( "text", "unknown collection" ) ], content = BinaryNode.Empty } ] } ] )

        ( after, collections ) =
            List.foldl serve ( server, [] ) requested
    in
    sendNode (\_ -> reply [ { tag = "sync", attrs = [], content = nodes collections } ]) after


{-| A collection as a `SyncdSnapshot` at its current version: its live
records (the last set of each index) and the MAC of its LT-hash, under the
phone's key.
-}
snapshotOf : AppState.Collection -> Collection -> Model -> Bytes.Bytes
snapshotOf c current model =
    let
        live =
            List.foldl
                (\( operation, record ) d ->
                    case operation of
                        AppState.Set ->
                            Dict.insert (Base64.fromBytes record.index) record d

                        AppState.Remove ->
                            Dict.remove (Base64.fromBytes record.index) d
                )
                Dict.empty
                (List.concatMap .mutations current.patches)

        key =
            List.head model.appKeys |> Maybe.withDefault appKey

        wrapped b =
            Protobuf.Encode.message [ ( 1, field b ) ]
    in
    message
        [ ( 1, Protobuf.Encode.message [ ( 1, Protobuf.Encode.uint64 (Protobuf.Types.Int64.fromInts 0 current.state.version) ) ] )
        , ( 2, Protobuf.Encode.list (\r -> Protobuf.Encode.message [ ( 1, wrapped r.index ), ( 2, wrapped r.value ), ( 3, wrapped r.keyId ) ]) (Dict.values live) )
        , ( 3, field (AppState.snapshotMac current.state.hash current.state.version c (AppState.expand key.data).snapshot) )
        , ( 4, wrapped key.id )
        ]


{-| From now on, who asks for a snapshot gets one, on the media CDN.
-}
servesSnapshots : Server -> Server
servesSnapshots (Server model) =
    Server { model | snapshots = True }


{-| The patches our client published and the server accepted, as
`(collection, action)`, oldest first.
-}
published : Server -> List ( String, AppState.Action )
published (Server model) =
    List.reverse model.published


{-| The `<collection>` attributes of every sync query, oldest first.
-}
syncRequests : Server -> List (List (List ( String, String )))
syncRequests (Server model) =
    List.reverse model.syncRequests


{-| The key ids (base64) of every key request the phone got, oldest first.
-}
keyRequests : Server -> List (List String)
keyRequests (Server model) =
    List.reverse model.keyRequests



-- PAIRING CODE


{-| `companion_hello`: the phone behind `jid` shows a prompt; `companion_finish`:
the phone checks the device's key bundle, and links it if the code typed was
right.
-}
linkCode : String -> BinaryNode.Node -> Server -> ( Server, List Output )
linkCode id node ((Server model) as server) =
    let
        reg =
            BinaryNode.child "link_code_companion_reg" node

        part tag =
            reg |> Maybe.andThen (BinaryNode.child tag) |> Maybe.andThen dataOf

        reply kind children =
            sendNode (\_ -> { tag = "iq", attrs = [ ( "from", "s.whatsapp.net" ), ( "type", kind ), ( "id", id ) ], content = nodes children })

        refused =
            reply "error" [ { tag = "error", attrs = [ ( "code", "401" ), ( "text", "not-authorized" ) ], content = BinaryNode.Empty } ] server
    in
    case ( Maybe.andThen (BinaryNode.attr "stage") reg, Maybe.andThen (BinaryNode.attr "jid") reg ) of
        ( Just "companion_hello", Just jid ) ->
            case part "link_code_pairing_wrapped_companion_ephemeral_pub" of
                Just wrapped ->
                    reply "result"
                        [ { tag = "link_code_companion_reg", attrs = [], content = nodes [ { tag = "link_code_pairing_ref", attrs = [], content = BinaryNode.Data pairingRef } ] } ]
                        (Server { model | linking = Just { jid = jid, wrapped = wrapped, ref = pairingRef, typed = Nothing } })

                Nothing ->
                    refused

        ( Just "companion_finish", _ ) ->
            case ( model.linking |> Maybe.andThen .typed, Dict.get ownerJid model.parties ) of
                ( Just typed, Just phone ) ->
                    case Maybe.map3 (\bundle identity ref -> ( bundle, identity, ref )) (part "link_code_pairing_wrapped_key_bundle") (part "companion_identity_public") (part "link_code_pairing_ref") of
                        Just ( bundle, identity, ref ) ->
                            let
                                shared =
                                    dh typed.ephemeral.private typed.companion

                                payload =
                                    Crypto.aesGcmDecrypt
                                        { key = Crypto.hkdf { salt = slice 0 32 bundle, info = utf8 "link_code_pairing_key_bundle_encryption_key", length = 32 } shared
                                        , iv = slice 32 12 bundle
                                        , aad = empty
                                        }
                                        (drop 44 bundle)
                            in
                            case payload of
                                Just plain ->
                                    if same (slice 0 32 plain) identity && same (slice 32 32 plain) phone.creds.identity.public && same ref pairingRef then
                                        let
                                            advSecret =
                                                Crypto.hkdf { salt = empty, info = utf8 "adv_secret", length = 32 } (concat [ shared, dh phone.creds.identity.private identity, slice 64 32 plain ])

                                            ( done, outputs ) =
                                                reply "result" [] (Server { model | linking = Nothing })
                                        in
                                        scanQr { identity = identity, advSecret = advSecret } done
                                            |> Tuple.mapSecond ((++) outputs)

                                    else
                                        refused

                                Nothing ->
                                    -- the code typed on the phone was not the device's
                                    refused

                        Nothing ->
                            refused

                _ ->
                    refused

        _ ->
            refused


{-| The user types a code on the phone: it unwraps the device's pairing key
with it, and confirms with its own identity and pairing key, wrapped with the
same code.
-}
enterCode : String -> Server -> ( Server, List Output )
enterCode typed ((Server model) as server) =
    case ( model.linking, Dict.get ownerJid model.parties, Creds.keyPair model.drbg ) of
        ( Just linking, Just phone, Just ( ephemeral, drbg1 ) ) ->
            let
                ( salt, drbg2 ) =
                    Drbg.bytes 32 drbg1

                ( iv, drbg3 ) =
                    Drbg.bytes 16 drbg2

                key s =
                    Crypto.pbkdf2Sha256 { salt = s, iterations = rounds, length = 32 } (utf8 typed)

                companion =
                    Crypto.aesCtr { key = key (slice 0 32 linking.wrapped), iv = slice 32 16 linking.wrapped } (drop 48 linking.wrapped)
                        |> Maybe.withDefault empty

                wrapped =
                    Crypto.aesCtr { key = key salt, iv = iv } ephemeral.public
                        |> Maybe.map (\body -> concat [ salt, iv, body ])
                        |> Maybe.withDefault empty

                leaf tag content =
                    { tag = tag, attrs = [], content = BinaryNode.Data content }
            in
            sendNode
                (\id ->
                    { tag = "notification"
                    , attrs = [ ( "from", "s.whatsapp.net" ), ( "type", "link_code_companion_reg" ), ( "id", id ) ]
                    , content =
                        nodes
                            [ { tag = "link_code_companion_reg"
                              , attrs = []
                              , content =
                                    nodes
                                        [ leaf "link_code_pairing_ref" linking.ref
                                        , leaf "primary_identity_pub" phone.creds.identity.public
                                        , leaf "link_code_pairing_wrapped_primary_ephemeral_pub" wrapped
                                        ]
                              }
                            ]
                    }
                )
                (Server { model | drbg = drbg3, linking = Just { linking | typed = Just { ephemeral = ephemeral, companion = companion } } })

        _ ->
            ( server, [] )


pairingRef : Bytes.Bytes
pairingRef =
    utf8 "2@pairing-ref"



-- PRESENCE


{-| Ana opens WhatsApp, or leaves it.
-}
contactOnline : Bool -> Server -> ( Server, List Output )
contactOnline online (Server model) =
    let
        next =
            { model | anaOnline = online, clock = model.clock + 60 }
    in
    sendNode (\_ -> anaPresence next) (Server next)


{-| Ana starts or stops typing to us.
-}
contactTyping : Bool -> Server -> ( Server, List Output )
contactTyping typing server =
    sendNode
        (\_ ->
            { tag = "chatstate"
            , attrs = [ ( "from", anaJid ) ]
            , content =
                nodes
                    [ { tag =
                            if typing then
                                "composing"

                            else
                                "paused"
                      , attrs = []
                      , content = BinaryNode.Empty
                      }
                    ]
            }
        )
        server


anaPresence : Model -> BinaryNode.Node
anaPresence model =
    if model.anaOnline then
        { tag = "presence", attrs = [ ( "from", anaJid ) ], content = BinaryNode.Empty }

    else
        { tag = "presence", attrs = [ ( "from", anaJid ), ( "type", "unavailable" ), ( "last", String.fromInt model.clock ) ], content = BinaryNode.Empty }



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


dataOf : BinaryNode.Node -> Maybe Bytes.Bytes
dataOf node =
    case node.content of
        BinaryNode.Data b ->
            Just b

        _ ->
            Nothing


same : Bytes.Bytes -> Bytes.Bytes -> Bool
same a b =
    Bytes.width a == Bytes.width b && bytesList a == bytesList b


bytesList : Bytes.Bytes -> List Int
bytesList b =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width b, [] )
            (\( n, acc ) ->
                if n == 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done (List.reverse acc))

                else
                    Bytes.Decode.map (\x -> Bytes.Decode.Loop ( n - 1, x :: acc )) Bytes.Decode.unsignedInt8
            )
        )
        b
        |> Maybe.withDefault []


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
