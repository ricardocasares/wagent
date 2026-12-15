module EndToEndTest exposing (suite)

{-| The whole app against `FakeWhatsApp`, with the JavaScript side (IndexedDB,
WebSocket, localStorage) simulated in Elm: every value the app sends out is
answered the way `main.ts` would, until the app goes quiet.
-}

import Base64
import Browser.Events
import Bytes
import Dict
import Expect
import FakeWhatsApp
import InteropPorts
import Json.Decode
import Json.Encode
import Main
import ProgramTest
import SimulatedEffect.Cmd
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import SimulatedEffect.Process
import SimulatedEffect.Task
import Test
import Test.Html.Selector as Selector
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
        , Test.test "links with a pairing code typed on the phone instead of a QR" <|
            \() ->
                fresh
                    |> requestCode "+1 (555) 123-4567"
                    |> Expect.all
                        [ \run -> expectView [ Selector.text (codeShown run) ] run
                        , expectView [ Selector.text "Link with phone number instead" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.tag "svg" ] run.test
                        , \run -> companionReg run |> Expect.equal [ ( "companion_hello", "15551234567@s.whatsapp.net" ) ]
                        ]
        , Test.test "the phone confirming the code links the device, logs in and uploads pre-keys" <|
            \() ->
                fresh
                    |> requestCode "+1 (555) 123-4567"
                    |> typeCode
                    |> Expect.all
                        [ expectView [ Selector.text ("Online as " ++ FakeWhatsApp.phoneJid) ]
                        , \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal 812
                        , \run -> companionReg run |> Expect.equal [ ( "companion_hello", "15551234567@s.whatsapp.net" ), ( "companion_finish", "15551234567@s.whatsapp.net" ) ]
                        , \run -> sentTags run |> List.member "pair-device-sign" |> Expect.equal True
                        , \run -> storedDevice run |> Maybe.map (\d -> ( isPaired d, (Device.creds d).code )) |> Expect.equal (Just ( True, Nothing ))
                        ]
        , Test.test "a wrong code typed on the phone does not link" <|
            \() ->
                fresh
                    |> requestCode "15551234567"
                    |> enterCode "AAAAAAAA"
                    |> Expect.all
                        [ expectView [ Selector.text "Linking failed: the phone did not accept the pairing code" ]
                        , \run -> storedDevice run |> Maybe.map isPaired |> Expect.equal (Just False)
                        ]
        , Test.test "the pairing code expires with the server's refs" <|
            \() ->
                fresh
                    |> requestCode "15551234567"
                    |> elapse Client.RotateQr
                    |> elapse Client.RotateQr
                    |> expectView [ Selector.text "The pairing code expired." ]
        , Test.test "opening a chat subscribes to the contact's presence and shows when they were last seen" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> Expect.all
                        [ \run -> presences run |> Expect.equal [ [ ( "type", "subscribe" ), ( "to", FakeWhatsApp.anaJid ) ] ]
                        , expectView [ Selector.text "last seen 2025-12-14 08:13 UTC" ]
                        ]
        , Test.test "a contact coming online and going away shows in the chat header" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> contactOnline True
                    |> Expect.all
                        [ expectView [ Selector.text "online" ]
                        , \run -> contactOnline False run |> expectView [ Selector.text "last seen 2025-12-14 08:15 UTC" ]
                        ]
        , Test.test "a contact typing shows, and clears when they pause" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> contactTyping True
                    |> Expect.all
                        [ expectView [ Selector.text "typing…" ]
                        , \run ->
                            contactTyping False run
                                |> Expect.all
                                    [ \paused -> ProgramTest.expectViewHasNot [ Selector.text "typing…" ] paused.test
                                    , expectView [ Selector.text "online" ]
                                    ]
                        ]
        , Test.test "typing tells the contact once, then that we paused when we stop" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> typeDraft "h"
                    |> typeDraft "ho"
                    |> typeDraft "hol"
                    |> Expect.all
                        [ \run -> chatstates run |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ) ]
                        , \run -> wait 4000 run |> chatstates |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ) ]
                        , \run -> wait 5000 run |> chatstates |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ), ( FakeWhatsApp.anaJid, "paused" ) ]
                        ]
        , Test.test "sending what we typed stops the typing indicator" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> Expect.all
                        [ \run -> chatstates run |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ), ( FakeWhatsApp.anaJid, "paused" ) ]
                        , \run -> wait 5000 run |> chatstates |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ), ( FakeWhatsApp.anaJid, "paused" ) ]
                        ]
        , Test.test "setting our push name announces us as available under it" <|
            \() ->
                linked
                    |> setName "Rick"
                    |> Expect.all
                        [ expectView [ Selector.text "Online as Rick" ]
                        , \run -> presences run |> Expect.equal [ [ ( "name", "Rick" ), ( "type", "available" ) ] ]
                        , \run -> storedDevice run |> Maybe.andThen accountName |> Expect.equal (Just "Rick")
                        ]
        , Test.test "with a push name, logging in announces us, and leaving the page says we are away" <|
            \() ->
                linked
                    |> setName "Rick"
                    |> reload
                    |> visibility Browser.Events.Hidden
                    |> Expect.all
                        [ expectView [ Selector.text "Online as Rick" ]
                        , \run -> presences run |> Expect.equal [ [ ( "name", "Rick" ), ( "type", "available" ) ], [ ( "name", "Rick" ), ( "type", "available" ) ], [ ( "name", "Rick" ), ( "type", "unavailable" ) ] ]
                        ]
        , Test.test "a server whose certificates don't lead to the root key is refused" <|
            \() ->
                start Dict.empty FakeWhatsApp.new { url = "wss://whatsapp.test/ws/chat", root = untrustedRoot }
                    |> clickButton "Link WhatsApp"
                    |> expectView [ Selector.text "The secure handshake failed." ]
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

        Main.Delay ms msg ->
            SimulatedEffect.Process.sleep ms |> SimulatedEffect.Task.perform (\_ -> msg)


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


requestCode : String -> Run -> Run
requestCode phone run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "phone" "Your phone number" phone
                    |> ProgramTest.clickButton "Link with phone number"
        }


{-| The code the device asked the phone for, as it keeps it.
-}
pairingCode : Run -> Maybe String
pairingCode run =
    storedDevice run |> Maybe.andThen (\device -> (Device.creds device).code) |> Maybe.map .text


{-| The code as the page shows it: `ABCD-EFGH`.
-}
codeShown : Run -> String
codeShown run =
    pairingCode run |> Maybe.map (\code -> String.left 4 code ++ "-" ++ String.dropLeft 4 code) |> Maybe.withDefault "no code"


{-| The user reads the code off the page and types it on the phone.
-}
typeCode : Run -> Run
typeCode run =
    case pairingCode run of
        Just code ->
            enterCode code run

        Nothing ->
            { run | test = ProgramTest.fail "typeCode" "no pairing code stored" run.test }


enterCode : String -> Run -> Run
enterCode code run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.enterCode code world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


contactOnline : Bool -> Run -> Run
contactOnline online run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactOnline online world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


contactTyping : Bool -> Run -> Run
contactTyping typing run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactTyping typing world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


typeDraft : String -> Run -> Run
typeDraft text run =
    pump { run | test = ProgramTest.fillIn "draft" "Message" text run.test }


wait : Int -> Run -> Run
wait ms run =
    pump { run | test = ProgramTest.advanceTime ms run.test }


setName : String -> Run -> Run
setName name run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "name" "Your name" name
                    |> ProgramTest.clickButton "Set name"
        }


visibility : Browser.Events.Visibility -> Run -> Run
visibility which run =
    pump { run | test = ProgramTest.update (Main.VisibilityChanged which) run.test }


{-| The stage and phone JID of every `link_code_companion_reg` the server got.
-}
companionReg : Run -> List ( String, String )
companionReg run =
    FakeWhatsApp.received run.world.server
        |> List.filterMap (BinaryNode.child "link_code_companion_reg")
        |> List.map (\reg -> ( BinaryNode.attr "stage" reg |> Maybe.withDefault "", BinaryNode.attr "jid" reg |> Maybe.withDefault "" ))


{-| The attributes of every `<presence>` the server got.
-}
presences : Run -> List (List ( String, String ))
presences run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "presence")
        |> List.map .attrs


{-| Who every `<chatstate>` the server got was for, and what it said.
-}
chatstates : Run -> List ( String, String )
chatstates run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "chatstate")
        |> List.map
            (\node ->
                ( BinaryNode.attr "to" node |> Maybe.withDefault ""
                , case node.content of
                    BinaryNode.Nodes (state :: _) ->
                        state.tag

                    _ ->
                        ""
                )
            )


accountName : Device.Device -> Maybe String
accountName device =
    case device of
        Device.Paired _ account ->
            account.name

        Device.Unpaired _ ->
            Nothing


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
