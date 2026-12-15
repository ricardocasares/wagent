module MainTest exposing (suite)

import Expect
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
import WhatsApp.Client as Client


suite : Test.Test
suite =
    Test.describe "Main"
        [ Test.test "boots by reading the theme and opening the database" <|
            \() ->
                start flags
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "ReadLocalStorage", "OpenDatabase" ])
        , Test.test "bad flags are a boot error, not placeholder values" <|
            \() ->
                start (Json.Encode.object [ ( "scheme", Json.Encode.string "Light" ), ( "seed", Json.Encode.string "too short" ) ])
                    |> ProgramTest.expectViewHas [ Selector.text "The app couldn't start" ]
        , Test.test "picking a theme saves it" <|
            \() ->
                start flags
                    |> ProgramTest.clickButton "Dark"
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                        (message "WriteLocalStorage" (Json.Decode.field "value" Json.Decode.string))
                        (List.filterMap identity >> Expect.equal [ "Dark" ])
        , Test.test "an undecodable message shows the error banner" <|
            \() ->
                start flags
                    |> ProgramTest.simulateIncomingPort "interopToElm" (Json.Encode.object [ ( "tag", Json.Encode.string "Nonsense" ) ])
                    |> ProgramTest.expectViewHas [ Selector.text "Received an unexpected message from the page." ]
        , Test.test "reads the database once it opens" <|
            \() ->
                start flags
                    |> toElm "DatabaseOpenOk" [ ( "db", db ) ]
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "ReadLocalStorage", "OpenDatabase", "ReadDatabase" ])
        , Test.test "a fresh database gets new device keys and a link button" <|
            \() ->
                loaded
                    |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                        (message "WriteDatabase" (Json.Decode.field "entries" (Json.Decode.list (Json.Decode.field "key" Json.Decode.string))))
                        (List.filterMap identity >> Expect.equal [ [ "device" ] ])
                    |> ProgramTest.expectViewHas [ Selector.text "Link WhatsApp" ]
        , Test.test "linking opens a socket" <|
            \() ->
                loaded
                    |> ProgramTest.clickButton "Link WhatsApp"
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                        (message "OpenSocket" (Json.Decode.field "url" Json.Decode.string))
                        (List.filterMap identity >> Expect.equal [ "wss://web.whatsapp.com/ws/chat" ])
        , Test.test "an open socket gets the Noise intro and client hello" <|
            \() ->
                loaded
                    |> ProgramTest.clickButton "Link WhatsApp"
                    |> toElm "SocketOpenOk" [ ( "socket", socket ) ]
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                        (message "SendSocket" (Json.Decode.field "frames" (Json.Decode.list Json.Decode.string)))
                        (List.filterMap identity
                            >> List.concat
                            >> List.map (String.left 6)
                            -- "WA\u{6}\u{3}" then a 3-byte length: base64 "V0EGAw"
                            >> Expect.equal [ "V0EGAw" ]
                        )
        , Test.test "a socket the app didn't ask for is closed" <|
            \() ->
                loaded
                    |> toElm "SocketOpenOk" [ ( "socket", socket ) ]
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.reverse >> List.head >> Expect.equal (Just "CloseSocket"))
        ]



-- SETUP


start : Json.Encode.Value -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
start appFlags =
    ProgramTest.createApplication
        { init = Main.init Client.whatsApp
        , update = Main.update
        , view = Main.view
        , onUrlRequest = Main.ClickedLink
        , onUrlChange = Main.UrlChanged
        }
        |> ProgramTest.withBaseUrl "http://localhost:5173/"
        |> ProgramTest.withSimulatedEffects simulateEffects
        |> ProgramTest.withSimulatedSubscriptions (\_ -> SimulatedEffect.Ports.subscribe "interopToElm" Json.Decode.value Main.fromJs)
        |> ProgramTest.start appFlags


simulateEffects : Main.Effect -> ProgramTest.SimulatedEffect Main.Msg
simulateEffects effect =
    case effect of
        Main.NoEffect ->
            SimulatedEffect.Cmd.none

        Main.Batch effects ->
            SimulatedEffect.Cmd.batch (List.map simulateEffects effects)

        Main.SendToJs message_ ->
            SimulatedEffect.Ports.send "interopFromElm" (InteropPorts.encode message_)

        Main.PushUrl url ->
            SimulatedEffect.Navigation.pushUrl url

        Main.Load url ->
            SimulatedEffect.Navigation.load url

        Main.Fetch _ ->
            SimulatedEffect.Cmd.none

        Main.SelectFile ->
            SimulatedEffect.Cmd.none

        Main.ReadFile _ ->
            SimulatedEffect.Cmd.none

        Main.Defer _ ->
            SimulatedEffect.Cmd.none

        Main.Delay ms msg ->
            SimulatedEffect.Process.sleep ms |> SimulatedEffect.Task.perform (\_ -> msg)


{-| Light scheme and a fixed 64-byte seed, so keys are reproducible.
-}
flags : Json.Encode.Value
flags =
    Json.Encode.object
        [ ( "scheme", Json.Encode.string "Light" )
        , ( "seed", Json.Encode.string "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4vMDEyMzQ1Njc4OTo7PD0+Pw==" )
        ]


{-| The app after it opened and read an empty database.
-}
loaded : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
loaded =
    start flags
        |> toElm "DatabaseOpenOk" [ ( "db", db ) ]
        |> toElm "DatabaseReadOk" [ ( "entries", Json.Encode.list identity [] ) ]


{-| Stand-ins for the JS instances TypeScript would hand over.
-}
db : Json.Encode.Value
db =
    Json.Encode.string "IDBDatabase"


socket : Json.Encode.Value
socket =
    Json.Encode.string "WebSocket"


toElm : String -> List ( String, Json.Encode.Value ) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
toElm name fields =
    ProgramTest.simulateIncomingPort "interopToElm" (Json.Encode.object (( "tag", Json.Encode.string name ) :: fields))


tag : Json.Decode.Decoder String
tag =
    Json.Decode.field "tag" Json.Decode.string


{-| The `data` of messages with this tag; `Nothing` for other messages.
-}
message : String -> Json.Decode.Decoder a -> Json.Decode.Decoder (Maybe a)
message name data =
    tag
        |> Json.Decode.andThen
            (\t ->
                if t == name then
                    Json.Decode.map Just (Json.Decode.field "data" data)

                else
                    Json.Decode.succeed Nothing
            )
