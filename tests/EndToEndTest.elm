module EndToEndTest exposing (suite)

{-| The whole app against `FakeWhatsApp`, with the JavaScript side (IndexedDB,
WebSocket, localStorage) simulated in Elm: every value the app sends out is
answered the way `main.ts` would, until the app goes quiet.
-}

import Base64
import Bytes
import Dict
import Expect
import FakeWhatsApp
import Html.Attributes
import InteropPorts
import Json.Decode
import Json.Encode
import Main
import ProgramTest
import Protobuf.Encode
import SimulatedEffect.Cmd
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import Test
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Client as Client
import WhatsApp.Device as Device
import WhatsApp.Message as Message


suite : Test.Test
suite =
    Test.describe "End to end"
        [ Test.test "links a new device by QR code" <|
            \() ->
                fresh
                    |> clickButton "Link WhatsApp"
                    |> expectView [ Selector.text "WhatsApp → Settings → Linked devices → Link a device" ]
        , Test.test "scanning the QR links the device, logs in and uploads pre-keys" <|
            \() ->
                linked
                    |> Expect.all
                        [ expectView [ Selector.text ("Online as " ++ FakeWhatsApp.phoneJid) ]
                        , \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal 812
                        , \run -> sentTags run |> List.member "pair-device-sign" |> Expect.equal True
                        , \run -> sentTags run |> List.filter (\t -> t == "ack" || t == "offline_batch") |> Expect.equal [ "ack", "offline_batch" ]
                        , \run -> storedDevice run |> Maybe.map isPaired |> Expect.equal (Just True)
                        ]
        , Test.test "a linked device logs straight back in after a reload" <|
            \() ->
                linked
                    |> reload
                    |> Expect.all
                        [ expectView [ Selector.text ("Online as " ++ FakeWhatsApp.phoneJid) ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "WhatsApp → Settings → Linked devices → Link a device" ] run.test
                        , \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal 812
                        ]
        , Test.test "a message from a contact shows up under their name" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> Expect.all
                        [ expectView [ Selector.text "Ana" ]
                        , expectView [ Selector.text "hola!" ]
                        , \run -> acks run |> Expect.equal [ ( "message", Nothing ) ]
                        , \run -> sentTags run |> List.member "receipt" |> Expect.equal True
                        ]
        , Test.test "messages after the first use the session it started" <|
            \() ->
                linked
                    |> contactSends "one"
                    |> contactSends "two"
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectView [ Selector.text "one" ]
                        , expectView [ Selector.text "two" ]
                        , \run -> acks run |> Expect.equal [ ( "message", Nothing ), ( "message", Nothing ) ]
                        ]
        , Test.test "received messages are still there after a reload" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> reload
                    |> expectView [ Selector.text "hola!" ]
        , Test.test "sending reaches the contact, with a copy on our phone" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Nothing, "hi Ana" ) ]
                        , \run -> FakeWhatsApp.inbox "15551234567@s.whatsapp.net" run.world.server |> Expect.equal [ ( Just FakeWhatsApp.anaJid, "hi Ana" ) ]
                        , expectView [ Selector.text "hi Ana" ]
                        ]
        , Test.test "a reply goes over the session the contact started" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> say "hola Ana"
                    |> say "¿qué tal?"
                    |> (\run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server)
                    |> Expect.equal [ ( Nothing, "hola Ana" ), ( Nothing, "¿qué tal?" ) ]
        , Test.test "the QR code expires when every ref has been shown" <|
            \() ->
                fresh
                    |> clickButton "Link WhatsApp"
                    |> elapse Client.RotateQr
                    |> elapse Client.RotateQr
                    |> expectView [ Selector.text "The QR code expired." ]
        , Test.test "a server whose certificates don't lead to the root key is refused" <|
            \() ->
                start Dict.empty FakeWhatsApp.new { url = "wss://whatsapp.test/ws/chat", root = untrustedRoot }
                    |> clickButton "Link WhatsApp"
                    |> expectView [ Selector.text "The secure handshake failed." ]
        , content
        ]


{-| Reactions, edits, deletes, replies and disappearing messages, both ways.
-}
content : Test.Test
content =
    Test.describe "message content"
        [ Test.test "a contact's reaction shows under the message" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> anaReacts "❤️"
                    |> openChat "Ana"
                    |> expectInMessage "hola!" [ reactions [ Selector.text "❤️" ] ]
        , Test.test "a contact taking their reaction back removes it" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> anaReacts "❤️"
                    |> anaReacts ""
                    |> openChat "Ana"
                    |> expectNotInMessage "hola!" [ reactions [] ]
        , Test.test "a contact's edit replaces the text, marked edited, and stays after a reload" <|
            \() ->
                linked
                    |> contactSends "see you at 5"
                    |> (\run -> anaSends (Message.edit { key = anaKey (firstReceivedId run), text = "see you at 6", timestamp = 1765700100000 }).bytes run)
                    |> reload
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectInMessage "see you at 6" [ Selector.containing [ Selector.text "edited" ] ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "see you at 5" ] run.test
                        ]
        , Test.test "a contact deleting a message for everyone leaves a note" <|
            \() ->
                linked
                    |> contactSends "oops"
                    |> (\run -> anaSends (Message.revoke (anaKey (firstReceivedId run))).bytes run)
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectView [ Selector.text "This message was deleted" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "oops" ] run.test
                        ]
        , Test.test "a contact can't edit or delete our messages" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "mine"
                    |> (\run ->
                            run
                                |> anaSends (Message.edit { key = ourKey (firstSentId run), text = "hacked", timestamp = 1765700100000 }).bytes
                                |> anaSends (Message.revoke (ourKey (firstSentId run))).bytes
                       )
                    |> Expect.all
                        [ expectView [ Selector.text "mine" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "hacked" ] run.test
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "You deleted this message" ] run.test
                        ]
        , Test.test "a contact's reply shows the message it quotes" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "lunch?"
                    |> (\run ->
                            anaSends
                                (Message.words
                                    { text = "sure"
                                    , quote = Just { id = firstSentId run, participant = Just ourUser, message = Just (Message.Text "lunch?") }
                                    , expiration = 0
                                    }
                                ).bytes
                                run
                       )
                    |> expectInMessage "sure" [ Selector.containing [ Selector.text "lunch?" ] ]
        , Test.test "a contact turning on disappearing messages is noted, and our messages disappear too" <|
            \() ->
                linked
                    |> anaSends (Protobuf.Encode.encode (Protobuf.Encode.message [ ( 12, Protobuf.Encode.message [ ( 2, Protobuf.Encode.int32 3 ), ( 4, Protobuf.Encode.uint32 604800 ) ] ) ]))
                    |> openChat "Ana"
                    |> say "ok"
                    |> Expect.all
                        [ expectView [ Selector.text "Disappearing messages turned on: 7 days" ]
                        , \run -> lastFromUs run |> Maybe.map (\m -> ( m.body, m.context.expiration )) |> Expect.equal (Just ( Message.Text "ok", 604800 ))
                        ]
        , Test.test "replying quotes the message for the contact" <|
            \() ->
                linked
                    |> contactSends "lunch?"
                    |> openChat "Ana"
                    |> inMessage "lunch?" (ProgramTest.clickButton "Reply")
                    |> say "sure"
                    |> Expect.all
                        [ \run ->
                            lastFromUs run
                                |> Maybe.map (\m -> ( m.body, m.context.quote ))
                                |> Expect.equal (Just ( Message.Text "sure", Just { id = firstReceivedId run, participant = Just FakeWhatsApp.anaJid, message = Just (Message.Text "lunch?") } ))
                        , expectInMessage "sure" [ Selector.containing [ Selector.text "lunch?" ] ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "Replying to: lunch?" ] run.test
                        ]
        , Test.test "the quoted message shows above the composer until the reply is cancelled" <|
            \() ->
                linked
                    |> contactSends "lunch?"
                    |> openChat "Ana"
                    |> inMessage "lunch?" (ProgramTest.clickButton "Reply")
                    |> Expect.all
                        [ expectView [ Selector.text "Replying to: lunch?" ]
                        , clickButton "Cancel" >> .test >> ProgramTest.expectViewHasNot [ Selector.text "Replying to: lunch?" ]
                        ]
        , Test.test "reacting reaches the contact and our phone" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> inMessage "hola!" (ProgramTest.clickButton "React 👍")
                    |> Expect.all
                        [ \run -> lastFromUs run |> Maybe.andThen reactionOf |> Expect.equal (Just ( { chat = FakeWhatsApp.anaJid, fromMe = False, id = firstReceivedId run, participant = Nothing }, "👍" ))
                        , \run -> FakeWhatsApp.messages ourUser run.world.server |> List.reverse |> List.head |> Maybe.map (\m -> ( Maybe.andThen reactionOf (Just m) |> Maybe.map Tuple.second, m.destination )) |> Expect.equal (Just ( Just "👍", Just FakeWhatsApp.anaJid ))
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "reaction" ) ], [ Just "hide", Just "hide" ] ))
                        , expectInMessage "hola!" [ reactions [ Selector.text "👍" ] ]
                        ]
        , Test.test "reacting again takes our reaction back" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> inMessage "hola!" (ProgramTest.clickButton "React 👍")
                    |> inMessage "hola!" (ProgramTest.clickButton "Remove 👍")
                    |> Expect.all
                        [ \run -> lastFromUs run |> Maybe.andThen reactionOf |> Expect.equal (Just ( { chat = FakeWhatsApp.anaJid, fromMe = False, id = firstReceivedId run, participant = Nothing }, "" ))
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "reaction" ), ( "edit", "7" ) ], [ Just "hide", Just "hide" ] ))
                        , expectNotInMessage "hola!" [ reactions [] ]
                        ]
        , Test.test "editing our message reaches the contact as an edit" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "see you at 5"
                    |> inMessage "see you at 5" (ProgramTest.clickButton "Edit")
                    |> (\run -> pump { run | test = run.test |> ProgramTest.fillIn "draft" "Message" "see you at 6" |> ProgramTest.clickButton "Save" })
                    |> Expect.all
                        [ \run ->
                            FakeWhatsApp.messages FakeWhatsApp.anaJid run.world.server
                                |> List.map .body
                                |> Expect.equal [ Message.Text "see you at 5", Message.Edit { key = { chat = FakeWhatsApp.anaJid, fromMe = True, id = firstSentId run, participant = Nothing }, text = "see you at 6" } ]
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "text" ), ( "edit", "1" ) ], [ Just "hide", Just "hide" ] ))
                        , expectInMessage "see you at 6" [ Selector.containing [ Selector.text "edited" ] ]
                        ]
        , Test.test "deleting our message for everyone reaches the contact as a revoke" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "oops"
                    |> inMessage "oops" (ProgramTest.clickButton "Delete for everyone")
                    |> Expect.all
                        [ \run -> lastFromUs run |> Maybe.map .body |> Expect.equal (Just (Message.Revoke { chat = FakeWhatsApp.anaJid, fromMe = True, id = firstSentId run, participant = Nothing }))
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "text" ), ( "edit", "7" ) ], [ Just "hide", Just "hide" ] ))
                        , expectView [ Selector.text "You deleted this message" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "oops" ] run.test
                        ]
        ]



-- THE WORLD


type alias World =
    { db : Dict.Dict String String
    , server : FakeWhatsApp.Server
    , handled : Int
    }


type alias Run =
    { world : World
    , test : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
    }


fresh : Run
fresh =
    start Dict.empty FakeWhatsApp.new (FakeWhatsApp.config FakeWhatsApp.new)


{-| Linked by QR and logged in.
-}
linked : Run
linked =
    fresh
        |> clickButton "Link WhatsApp"
        |> scanQr


start : Dict.Dict String String -> FakeWhatsApp.Server -> { url : String, root : Bytes.Bytes } -> Run
start db server config =
    { world = { db = db, server = server, handled = 0 }
    , test =
        ProgramTest.createApplication
            { init = Main.init config
            , update = Main.update
            , view = Main.view
            , onUrlRequest = Main.ClickedLink
            , onUrlChange = Main.UrlChanged
            }
            |> ProgramTest.withBaseUrl "http://localhost:5173/"
            |> ProgramTest.withSimulatedEffects simulateEffects
            |> ProgramTest.withSimulatedSubscriptions (\_ -> SimulatedEffect.Ports.subscribe "interopToElm" Json.Decode.value Main.fromJs)
            |> ProgramTest.start flags
    }
        |> pump


{-| The page reloads: a new app with the same database and server.
-}
reload : Run -> Run
reload run =
    start run.world.db (FakeWhatsApp.disconnect run.world.server) (FakeWhatsApp.config run.world.server)


simulateEffects : Main.Effect -> ProgramTest.SimulatedEffect Main.Msg
simulateEffects effect =
    case effect of
        Main.NoEffect ->
            SimulatedEffect.Cmd.none

        Main.Batch effects ->
            SimulatedEffect.Cmd.batch (List.map simulateEffects effects)

        Main.SendToJs message ->
            SimulatedEffect.Ports.send "interopFromElm" (InteropPorts.encode message)

        Main.PushUrl url ->
            SimulatedEffect.Navigation.pushUrl url

        Main.Load url ->
            SimulatedEffect.Navigation.load url


flags : Json.Encode.Value
flags =
    Json.Encode.object
        [ ( "scheme", Json.Encode.string "Light" )
        , ( "seed", Json.Encode.string "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4vMDEyMzQ1Njc4OTo7PD0+Pw==" )
        ]


untrustedRoot : Bytes.Bytes
untrustedRoot =
    Base64.toBytesUnsafe "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="



-- PLAYING JAVASCRIPT


{-| Answers everything the app sent since last time, until it stops sending.
-}
pump : Run -> Run
pump run =
    -- getOutgoingPortValues lists the newest first
    case ProgramTest.getOutgoingPortValues "interopFromElm" run.test |> Result.map List.reverse of
        Ok values ->
            let
                new =
                    List.drop run.world.handled values

                world =
                    run.world
            in
            if List.isEmpty new then
                run

            else
                List.foldl handle { run | world = { world | handled = List.length values } } new
                    |> pump

        Err failed ->
            { run | test = failed }


handle : Json.Decode.Value -> Run -> Run
handle value run =
    let
        tag =
            Json.Decode.decodeValue (Json.Decode.field "tag" Json.Decode.string) value |> Result.withDefault ""

        data decoder =
            Json.Decode.decodeValue (Json.Decode.field "data" decoder) value

        world =
            run.world
    in
    case tag of
        "ReadLocalStorage" ->
            case data (Json.Decode.field "key" Json.Decode.string) of
                Ok key ->
                    toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string key ), ( "value", Json.Encode.null ) ] run

                Err _ ->
                    run

        "WriteLocalStorage" ->
            case data (Json.Decode.field "key" Json.Decode.string) of
                Ok key ->
                    toElm "LocalStorageWriteOk" [ ( "key", Json.Encode.string key ) ] run

                Err _ ->
                    run

        "OpenDatabase" ->
            toElm "DatabaseOpenOk" [ ( "db", Json.Encode.string "IDBDatabase" ) ] run

        "ReadDatabase" ->
            toElm "DatabaseReadOk"
                [ ( "entries"
                  , Json.Encode.list
                        (\( key, v ) -> Json.Encode.object [ ( "key", Json.Encode.string key ), ( "value", Json.Encode.string v ) ])
                        (Dict.toList world.db)
                  )
                ]
                run

        "WriteDatabase" ->
            case data (Json.Decode.field "entries" (Json.Decode.list (Json.Decode.map2 Tuple.pair (Json.Decode.field "key" Json.Decode.string) (Json.Decode.field "value" (Json.Decode.nullable Json.Decode.string))))) of
                Ok entries ->
                    { run
                        | world =
                            { world
                                | db =
                                    List.foldl
                                        (\( key, v ) db ->
                                            case v of
                                                Just s ->
                                                    Dict.insert key s db

                                                Nothing ->
                                                    Dict.remove key db
                                        )
                                        world.db
                                        entries
                            }
                    }
                        |> toElm "DatabaseWriteOk" []

                Err _ ->
                    run

        "OpenSocket" ->
            { run | world = { world | server = FakeWhatsApp.connect world.server } }
                |> toElm "SocketOpenOk" [ ( "socket", Json.Encode.string "WebSocket" ) ]

        "SendSocket" ->
            case data (Json.Decode.field "frames" (Json.Decode.list Json.Decode.string)) of
                Ok frames ->
                    List.foldl
                        (\frame r ->
                            case Base64.toBytes frame of
                                Just bytes ->
                                    let
                                        w =
                                            r.world

                                        ( server, outputs ) =
                                            FakeWhatsApp.receive bytes w.server
                                    in
                                    deliver outputs { r | world = { w | server = server } }

                                Nothing ->
                                    r
                        )
                        run
                        frames
                        |> toElm "SocketSendOk" []

                Err _ ->
                    run

        "CloseSocket" ->
            { run | world = { world | server = FakeWhatsApp.disconnect world.server } }
                |> toElm "SocketCloseOk" []

        _ ->
            run


{-| What the server sent arrives on the socket.
-}
deliver : List FakeWhatsApp.Output -> Run -> Run
deliver outputs run =
    List.foldl
        (\output r ->
            case output of
                FakeWhatsApp.Reply bytes ->
                    toElm "SocketMessage" [ ( "data", Json.Encode.string (Base64.fromBytes bytes) ) ] r

                FakeWhatsApp.Hangup ->
                    let
                        world =
                            r.world
                    in
                    { r | world = { world | server = FakeWhatsApp.disconnect world.server } }
                        |> toElm "SocketClosed" [ ( "code", Json.Encode.int 1000 ), ( "reason", Json.Encode.string "" ) ]
        )
        run
        outputs


toElm : String -> List ( String, Json.Encode.Value ) -> Run -> Run
toElm name fields run =
    { run | test = ProgramTest.simulateIncomingPort "interopToElm" (Json.Encode.object (( "tag", Json.Encode.string name ) :: fields)) run.test }



-- STEPS


clickButton : String -> Run -> Run
clickButton label run =
    pump { run | test = ProgramTest.clickButton label run.test }


elapse : Client.Timer -> Run -> Run
elapse which run =
    pump { run | test = ProgramTest.update (Main.TimerElapsed which) run.test }


{-| The phone scans the QR code: it reads our identity key and ADV secret from
it (here, from the stored device, which holds the same keys).
-}
scanQr : Run -> Run
scanQr run =
    case storedDevice run of
        Just device ->
            let
                creds =
                    Device.creds device

                world =
                    run.world

                ( server, outputs ) =
                    FakeWhatsApp.scanQr { identity = creds.identity.public, advSecret = creds.advSecret } world.server
            in
            deliver outputs { run | world = { world | server = server } }
                |> pump

        Nothing ->
            { run | test = ProgramTest.fail "scanQr" "no device stored" run.test }


contactSends : String -> Run -> Run
contactSends text run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactSends text world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


openChat : String -> Run -> Run
openChat name run =
    pump { run | test = ProgramTest.clickButton name run.test }


startChat : String -> Run -> Run
startChat jid run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "number" "Phone number" (String.split "@" jid |> List.head |> Maybe.withDefault "")
                    |> ProgramTest.clickButton "Chat"
        }


say : String -> Run -> Run
say text run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "draft" "Message" text
                    |> ProgramTest.clickButton "Send"
        }


{-| The `class` and `error` of every ack the server got, but for the
handshake-time ones of other stanzas.
-}
acks : Run -> List ( String, Maybe String )
acks run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "ack" && BinaryNode.attr "class" node == Just "message")
        |> List.map (\node -> ( "message", BinaryNode.attr "error" node ))


expectView : List Selector.Selector -> Run -> Expect.Expectation
expectView selectors run =
    ProgramTest.expectViewHas selectors run.test


storedDevice : Run -> Maybe Device.Device
storedDevice run =
    Dict.get "device" run.world.db
        |> Maybe.andThen (Json.Decode.decodeString Device.decoder >> Result.toMaybe)


isPaired : Device.Device -> Bool
isPaired device =
    case device of
        Device.Paired _ _ ->
            True

        Device.Unpaired _ ->
            False


{-| Tags of the top-level nodes the server received and their first children.
-}
sentTags : Run -> List String
sentTags run =
    FakeWhatsApp.received run.world.server
        |> List.concatMap
            (\node ->
                node.tag
                    :: (case node.content of
                            BinaryNode.Nodes children ->
                                List.map .tag children

                            _ ->
                                []
                       )
            )



-- MESSAGE CONTENT


{-| Our account's user JID, the chat Ana's messages to us are in on her side.
-}
ourUser : String
ourUser =
    "15551234567@s.whatsapp.net"


{-| Ana's own message `id`, as her phone keys it.
-}
anaKey : String -> Message.Key
anaKey id =
    { chat = ourUser, fromMe = True, id = id, participant = Nothing }


{-| Our message `id`, as Ana's phone keys it.
-}
ourKey : String -> Message.Key
ourKey id =
    { chat = ourUser, fromMe = False, id = id, participant = Nothing }


anaSends : Bytes.Bytes -> Run -> Run
anaSends message run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactSendsMessage message world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


{-| Ana reacts to the first message she sent.
-}
anaReacts : String -> Run -> Run
anaReacts emoji run =
    anaSends (Message.reaction { key = anaKey (firstReceivedId run), text = emoji, timestamp = 1765700100000 }).bytes run


{-| The id of the first message our client acked.
-}
firstReceivedId : Run -> String
firstReceivedId run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "ack" && BinaryNode.attr "class" node == Just "message")
        |> List.filterMap (BinaryNode.attr "id")
        |> List.head
        |> Maybe.withDefault ""


{-| The id of the first message our client sent.
-}
firstSentId : Run -> String
firstSentId run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "message")
        |> List.filterMap (BinaryNode.attr "id")
        |> List.head
        |> Maybe.withDefault ""


{-| The last message Ana decrypted from our client.
-}
lastFromUs : Run -> Maybe Message.Message
lastFromUs run =
    FakeWhatsApp.messages FakeWhatsApp.anaJid run.world.server |> List.reverse |> List.head


reactionOf : Message.Message -> Maybe ( Message.Key, String )
reactionOf message =
    case message.body of
        Message.Reaction r ->
            Just ( r.key, r.text )

        _ ->
            Nothing


{-| The attributes of the last `<message>` our client sent, but its `id` and
`to`, and the `decrypt-fail` of each of its `<enc>`.
-}
lastStanza : Run -> Maybe ( List ( String, String ), List (Maybe String) )
lastStanza run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "message")
        |> List.reverse
        |> List.head
        |> Maybe.map
            (\node ->
                ( List.filter (\( name, _ ) -> name /= "id" && name /= "to") node.attrs
                , BinaryNode.child "participants" node
                    |> Maybe.map (BinaryNode.children "to")
                    |> Maybe.withDefault []
                    |> List.map (BinaryNode.child "enc" >> Maybe.andThen (BinaryNode.attr "decrypt-fail"))
                )
            )


{-| The message that says `text`, in the open chat.
-}
messageSaying : String -> Query.Single msg -> Query.Single msg
messageSaying text =
    Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Messages") ]
        >> Query.find [ Selector.tag "li", Selector.containing [ Selector.text text ] ]


inMessage : String -> (ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect) -> Run -> Run
inMessage text action run =
    pump { run | test = ProgramTest.within (messageSaying text) action run.test }


expectInMessage : String -> List Selector.Selector -> Run -> Expect.Expectation
expectInMessage text selectors run =
    ProgramTest.expectView (messageSaying text >> Query.has selectors) run.test


expectNotInMessage : String -> List Selector.Selector -> Run -> Expect.Expectation
expectNotInMessage text selectors run =
    ProgramTest.expectView (messageSaying text >> Query.hasNot selectors) run.test


{-| A message's reactions row, holding what `selectors` select.
-}
reactions : List Selector.Selector -> Selector.Selector
reactions selectors =
    Selector.containing (Selector.attribute (Html.Attributes.attribute "aria-label" "Reactions") :: List.map (\s -> Selector.containing [ s ]) selectors)
