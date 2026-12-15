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
import SimulatedEffect.Cmd
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import Test
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Client as Client
import WhatsApp.Device as Device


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
        , appState
        ]


appState : Test.Test
appState =
    Test.describe "App-state sync"
        [ Test.test "once the phone shares its key, contact names, pins, unread marks and mutes arrive" <|
            \() ->
                let
                    write modification before =
                        FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid modification before |> Tuple.first

                    server =
                        FakeWhatsApp.new
                            |> write (AppState.SaveContact { name = "Ana López", firstName = Just "Ana" })
                            |> write (AppState.PinChat True)
                            |> write (AppState.MarkChatRead { read = False, last = [] })
                            |> write (AppState.PinChat False)
                            |> write (AppState.PinChat True)
                            |> write (AppState.MuteChat { muted = True, until = Nothing })
                in
                start Dict.empty server (FakeWhatsApp.config server)
                    |> clickButton "Link WhatsApp"
                    |> scanQr
                    |> contactSends "hola!"
                    |> fromServer FakeWhatsApp.phoneSharesKey
                    |> Expect.all
                        [ expectView [ Selector.text "Ana López" ]
                        , expectView [ labelled "Pinned" ]
                        , expectView [ labelled "Unread" ]
                        , expectView [ labelled "Muted" ]
                        , \run ->
                            -- four regular_low patches, two per reply: a second round
                            FakeWhatsApp.syncRequests run.world.server
                                |> Expect.equal
                                    [ List.map (\c -> [ ( "name", c ), ( "version", "0" ), ( "return_snapshot", "true" ) ]) [ "critical_block", "critical_unblock_low", "regular_high", "regular_low", "regular" ]
                                    , [ [ ( "name", "regular_low" ), ( "version", "2" ), ( "return_snapshot", "false" ) ] ]
                                    ]
                        ]
        , Test.test "the phone pinning a chat puts it on top" <|
            \() ->
                let
                    first name run =
                        ProgramTest.expectView (Query.find [ Selector.id "chats" ] >> Query.findAll [ Selector.tag "li" ] >> Query.first >> Query.has [ Selector.text name ]) run.test

                    twoChats =
                        synced
                            |> startChat "15550009999@s.whatsapp.net"
                            |> say "hi there"
                in
                Expect.all
                    [ \_ -> twoChats |> first "15550009999"
                    , \_ -> twoChats |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.PinChat True)) |> first "Ana"
                    ]
                    ()
        , Test.test "the phone archiving a chat hides it behind the Archived toggle" <|
            \() ->
                synced
                    |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.ArchiveChat { archived = True, last = [] }))
                    |> Expect.all
                        [ \run -> ProgramTest.expectViewHasNot [ Selector.text "hola!" ] run.test
                        , clickButton "Archived (1)" >> expectView [ Selector.text "hola!" ]
                        ]
        , Test.test "pinning in the app publishes a patch the server verifies" <|
            \() ->
                synced
                    |> openChat "Ana"
                    |> clickButton "Pin"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.published run.world.server |> Expect.equal [ ( "regular_low", AppState.Pin { jid = FakeWhatsApp.anaJid, pinned = True } ) ]
                        , expectView [ labelled "Pinned" ]
                        , expectView [ Selector.text "Unpin" ]
                        ]
        , Test.test "a pin made in the app is still there after a reload, which syncs from the stored version" <|
            \() ->
                synced
                    |> openChat "Ana"
                    |> clickButton "Pin"
                    |> reload
                    |> Expect.all
                        [ expectView [ labelled "Pinned" ]
                        , \run ->
                            FakeWhatsApp.syncRequests run.world.server
                                |> List.reverse
                                |> List.head
                                |> Maybe.map (List.member [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "false" ) ])
                                |> Expect.equal (Just True)
                        ]
        , Test.test "a patch whose MAC does not verify is rejected, retried from a snapshot, then given up" <|
            \() ->
                synced
                    |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.PinChat True))
                    |> fromServer (FakeWhatsApp.phoneChangesTampered FakeWhatsApp.anaJid (AppState.ArchiveChat { archived = True, last = [] }))
                    |> Expect.all
                        [ expectView [ Selector.text "hola!" ]
                        , expectView [ labelled "Pinned" ]
                        , \run ->
                            FakeWhatsApp.syncRequests run.world.server
                                |> List.reverse
                                |> List.take 2
                                |> Expect.equal
                                    [ [ [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "true" ) ] ]
                                    , [ [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "false" ) ] ]
                                    ]
                        ]
        , Test.test "a key the phone has not shared is asked for, and what waited for it applies" <|
            \() ->
                synced
                    |> fromServer (\server -> ( FakeWhatsApp.rotateKey server, [] ))
                    |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.SaveContact { name = "Ana Nueva", firstName = Nothing }))
                    |> Expect.all
                        [ expectView [ Selector.text "Ana Nueva" ]
                        , \run -> FakeWhatsApp.keyRequests run.world.server |> Expect.equal [ [ "BAUG" ] ]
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


{-| Linked, Ana wrote, and the phone shared the app-state key.
-}
synced : Run
synced =
    linked
        |> contactSends "hola!"
        |> fromServer FakeWhatsApp.phoneSharesKey


labelled : String -> Selector.Selector
labelled name =
    Selector.attribute (Html.Attributes.attribute "aria-label" name)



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


{-| The server (or the phone through it) does something.
-}
fromServer : (FakeWhatsApp.Server -> ( FakeWhatsApp.Server, List FakeWhatsApp.Output )) -> Run -> Run
fromServer act run =
    let
        world =
            run.world

        ( server, outputs ) =
            act world.server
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
