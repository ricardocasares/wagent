module MainTest exposing (suite)

import Browser.Dom
import Expect
import Html.Attributes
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
import Test.Html.Query as Query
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
        , Test.describe "Assistant" assistant
        , Test.test "a socket the app didn't ask for is closed" <|
            \() ->
                loaded
                    |> toElm "SocketOpenOk" [ ( "socket", socket ) ]
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.reverse >> List.head >> Expect.equal (Just "CloseSocket"))
        ]


assistant : List Test.Test
assistant =
    [ Test.test "the page checks on Chrome's model, once" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Assistant" "#/chat"
                |> toElm "ModelCheckOk" [ ( "availability", Json.Encode.string "Available" ) ]
                |> ProgramTest.clickLink "About" "#/about"
                |> ProgramTest.clickLink "Assistant" "#/chat"
                |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.filter ((==) "CheckModel") >> List.length >> Expect.equal 1)
    , Test.test "opened first, the page checks too" <|
        \() ->
            startOn "/wagent/#/chat" flags
                |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.member "CheckModel" >> Expect.equal True)
    , Test.test "what keeps the model from working is said" <|
        \() ->
            [ ( "Unsupported", "This browser has no built-in model" )
            , ( "Toolless", "chrome://flags/#prompt-api-tool-use" )
            , ( "Unavailable", "Chrome can't run its model here" )
            ]
                |> List.map (\( availability, said ) () -> withModel availability |> ProgramTest.expectViewHas [ Selector.text said ])
                |> (\expectations -> Expect.all expectations ())
    , Test.test "a check that fails is an error" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Assistant" "#/chat"
                |> toElm "ModelCheckErr" [ ( "error", Json.Encode.string "TypeError: no" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Chrome can't run its model here" ]
                |> ProgramTest.expectViewHas [ Selector.text "TypeError: no" ]
    , Test.test "the model downloads when asked to, then the chat opens" <|
        \() ->
            withModel "Downloadable"
                |> ProgramTest.clickButton "Download"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm" tag (List.member "DownloadModel" >> Expect.equal True)
                |> toElm "ModelDownloadProgress" [ ( "loaded", Json.Encode.float 0.42 ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "42%" ]
                |> toElm "ModelDownloadOk" []
                |> ProgramTest.expectViewHas [ Selector.text "Ask about your WhatsApp" ]
    , Test.test "a download that fails can be tried again" <|
        \() ->
            withModel "Downloadable"
                |> ProgramTest.clickButton "Download"
                |> toElm "ModelDownloadErr" [ ( "error", Json.Encode.string "NetworkError: offline" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "NetworkError: offline" ]
                |> ProgramTest.clickButton "Download"
                |> ProgramTest.expectViewHas [ Selector.text "Downloading Chrome's model…" ]
    , Test.test "sending a prompt sends the conversation, with the WhatsApp tools" <|
        \() ->
            prompted
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "Prompt"
                        (Json.Decode.map3 (\id roles tools -> { id = id, roles = roles, tools = tools })
                            (Json.Decode.field "id" Json.Decode.string)
                            (Json.Decode.field "messages" (Json.Decode.list (Json.Decode.field "role" Json.Decode.string)))
                            (Json.Decode.field "tools" (Json.Decode.list (Json.Decode.field "name" Json.Decode.string)))
                        )
                    )
                    (List.filterMap identity
                        >> Expect.equal [ { id = "1", roles = [ "User" ], tools = [ "list_chats", "read_messages", "open_file", "send_message", "send_poll", "create_group" ] } ]
                    )
    , Test.test "the reply shows as it arrives, then joins the conversation" <|
        \() ->
            prompted
                |> begins
                |> says "Hello"
                |> ProgramTest.ensureViewHas [ Selector.text "Hello▍" ]
                |> says " there."
                |> promptEvent "PromptOk" []
                |> ProgramTest.ensureViewHas [ Selector.text "Hello there." ]
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Send") ]
    , Test.test "stop aborts the reply and keeps what arrived" <|
        \() ->
            prompted
                |> begins
                |> says "Hel"
                |> ProgramTest.clickButton "Stop"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "AbortPrompt" (Json.Decode.field "controller" Json.Decode.string))
                    (List.filterMap identity >> Expect.equal [ "AbortController" ])
                |> says "lo"
                |> toElm "PromptAbortOk" []
                |> promptEvent "PromptErr" [ ( "error", Json.Encode.string "AbortError: signal is aborted without reason" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Hel" ]
                |> ProgramTest.ensureViewHasNot [ Selector.text "Hello" ]
                |> ProgramTest.expectViewHasNot [ Selector.attribute (Html.Attributes.attribute "role" "alert") ]
    , Test.test "a reply can be stopped before it starts" <|
        \() ->
            prompted
                |> begins
                |> ProgramTest.clickButton "Stop"
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Send") ]
    , Test.test "a reply that fails keeps what arrived and says why" <|
        \() ->
            prompted
                |> begins
                |> says "Hel"
                |> promptEvent "PromptErr" [ ( "error", Json.Encode.string "InvalidStateError: The model execution session has been destroyed." ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Hel" ]
                |> ProgramTest.expectViewHas [ Selector.text "InvalidStateError: The model execution session has been destroyed." ]
    , Test.test "an empty reply is an error" <|
        \() ->
            prompted
                |> begins
                |> promptEvent "PromptOk" []
                |> ProgramTest.expectViewHas [ Selector.text "It had nothing to say. Try asking in another way." ]
    , Test.test "a chat that is too long says what to do" <|
        \() ->
            prompted
                |> begins
                |> promptEvent "PromptErr" [ ( "error", Json.Encode.string "QuotaExceededError: The input is too large." ) ]
                |> ProgramTest.expectViewHas [ Selector.text "Something in this chat is too long for the model. Start a new chat, and ask about less at a time." ]
    ]


{-| In the composer, not while an input method is composing.
-}
pressEnter : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
pressEnter =
    ProgramTest.simulateDomEvent (Query.find [ Selector.id "prompt" ])
        ( "keydown"
        , Json.Encode.object [ ( "key", Json.Encode.string "Enter" ), ( "shiftKey", Json.Encode.bool False ), ( "isComposing", Json.Encode.bool False ) ]
        )


{-| On the assistant's page, with this answer about Chrome's model.
-}
withModel : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
withModel availability =
    start flags
        |> ProgramTest.clickLink "Assistant" "#/chat"
        |> toElm "ModelCheckOk" [ ( "availability", Json.Encode.string availability ) ]


prompted : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
prompted =
    withModel "Available"
        |> ProgramTest.fillIn "" "Message" "Hi"
        |> pressEnter


controller : Json.Encode.Value
controller =
    Json.Encode.string "AbortController"


{-| What becomes of the first prompt (id "1").
-}
promptEvent : String -> List ( String, Json.Encode.Value ) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
promptEvent name fields =
    toElm name (( "id", Json.Encode.string "1" ) :: fields)


begins : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
begins =
    promptEvent "PromptStarted" [ ( "controller", controller ) ]


says : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
says text =
    promptEvent "PromptText" [ ( "text", Json.Encode.string text ) ]



-- SETUP


start : Json.Encode.Value -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
start =
    startOn "/wagent/"


startOn : String -> Json.Encode.Value -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
startOn path appFlags =
    ProgramTest.createApplication
        { init = Main.init Client.whatsApp
        , update = Main.update
        , view = Main.view
        , onUrlRequest = Main.ClickedLink
        , onUrlChange = Main.UrlChanged
        }
        |> ProgramTest.withBaseUrl ("http://localhost:5173" ++ path)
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

        Main.SelectAttachments ->
            SimulatedEffect.Cmd.none

        Main.ReadAttachments _ ->
            SimulatedEffect.Cmd.none

        Main.ScrollToEnd _ ->
            SimulatedEffect.Cmd.none

        Main.MeasureTranscript ->
            SimulatedEffect.Cmd.none

        Main.MarkPlace _ ->
            SimulatedEffect.Task.perform (\_ -> Main.Marked (Err (Browser.Dom.NotFound "nothing is laid out here"))) (SimulatedEffect.Task.succeed ())

        Main.RestorePlace _ ->
            SimulatedEffect.Cmd.none

        Main.Focus _ ->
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
        , ( "now", Json.Encode.int 1765702800000 ) -- 2025-12-14 09:00 UTC
        , ( "zone", Json.Encode.object [ ( "offset", Json.Encode.int 0 ), ( "eras", Json.Encode.list identity [] ) ] )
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
