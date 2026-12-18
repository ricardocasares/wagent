module MainTest exposing (suite)

import Browser.Dom
import Dict
import Expect
import Html.Attributes
import Http
import InteropPorts
import Json.Decode
import Json.Encode
import Main
import ProgramTest
import SimulatedEffect.Cmd
import SimulatedEffect.Http
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import SimulatedEffect.Process
import SimulatedEffect.Task
import Test
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Token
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
    [ Test.test "the page looks for a ChatGPT session, once" <|
        \() ->
            signedOut
                |> ProgramTest.clickButton "About"
                |> ProgramTest.clickLink "Assistant" "#/chat"
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "ReadLocalStorage" (Json.Decode.field "key" Json.Decode.string))
                    (List.filterMap identity >> List.filter ((==) "wagent.codex") >> List.length >> Expect.equal 1)
    , Test.test "opened first, the page looks too" <|
        \() ->
            startOn "/wagent/#/chat" flags
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "ReadLocalStorage" (Json.Decode.field "key" Json.Decode.string))
                    (List.filterMap identity >> List.member "wagent.codex" >> Expect.equal True)
    , Test.test "signing in shows the code, waits until it's entered, and keeps the session" <|
        \() ->
            signedOut
                |> ProgramTest.clickButton "Sign in"
                |> ProgramTest.simulateHttpOk "POST" usercode """{"device_auth_id":"deviceauth_1","user_code":"ABCD-EFGH","interval":"5"}"""
                |> ProgramTest.ensureViewHas [ Selector.text "ABCD-EFGH" ]
                |> ProgramTest.advanceTime 5000
                |> ProgramTest.simulateHttpResponse "POST" deviceToken (status 403)
                |> ProgramTest.advanceTime 5000
                |> ProgramTest.simulateHttpOk "POST" deviceToken """{"authorization_code":"auth-code","code_challenge":"challenge","code_verifier":"verifier"}"""
                |> ProgramTest.simulateHttpOk "POST" oauthToken (tokens 1893456000)
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "WriteLocalStorage" (Json.Decode.map2 Tuple.pair (Json.Decode.field "key" Json.Decode.string) (Json.Decode.field "value" Json.Decode.string)))
                    (List.filterMap identity >> Expect.equal [ ( "wagent.codex", Token.session 1893456000 ) ])
                |> ProgramTest.expectViewHas [ Selector.text "Ask about your WhatsApp" ]
    , Test.test "logging out signs out of ChatGPT, and forgets the session and the conversation" <|
        \() ->
            prompted
                |> ProgramTest.clickButton "Logout"
                |> ProgramTest.clickButton "Log out and delete"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "WriteLocalStorage" (Json.Decode.map2 Tuple.pair (Json.Decode.field "key" Json.Decode.string) (Json.Decode.field "value" (Json.Decode.nullable Json.Decode.string))))
                    (List.filterMap identity >> Expect.equal [ ( "wagent.codex", Nothing ) ])
                |> ProgramTest.ensureViewHasNot [ Selector.text "Hi" ]
                |> ProgramTest.expectViewHas [ Selector.text "Sign in with ChatGPT" ]
    , Test.test "signed out of everything, there is nothing to log out of" <|
        \() ->
            signedOut
                |> ProgramTest.expectViewHasNot [ Selector.text "Logout" ]
    , Test.test "the code can be copied" <|
        \() ->
            signedOut
                |> ProgramTest.clickButton "Sign in"
                |> ProgramTest.simulateHttpOk "POST" usercode """{"device_auth_id":"deviceauth_1","user_code":"ABCD-EFGH","interval":"5"}"""
                |> ProgramTest.clickButton "Copy code"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "Copy" (Json.Decode.field "text" Json.Decode.string))
                    (List.filterMap identity >> Expect.equal [ "ABCD-EFGH" ])
                |> toElm "CopyOk" []
                |> ProgramTest.expectViewHas [ Selector.text "Copied" ]
    , Test.test "a code nobody entered in 15 minutes is given up on" <|
        \() ->
            signedOut
                |> ProgramTest.clickButton "Sign in"
                |> ProgramTest.simulateHttpOk "POST" usercode """{"device_auth_id":"deviceauth_1","user_code":"ABCD-EFGH","interval":"300"}"""
                |> ProgramTest.advanceTime 300000
                |> ProgramTest.simulateHttpResponse "POST" deviceToken (status 403)
                |> ProgramTest.advanceTime 300000
                |> ProgramTest.simulateHttpResponse "POST" deviceToken (status 403)
                |> ProgramTest.advanceTime 300000
                |> ProgramTest.simulateHttpResponse "POST" deviceToken (status 403)
                |> ProgramTest.ensureViewHas [ Selector.text "The code expired. Sign in again." ]
                |> ProgramTest.expectViewHas [ Selector.text "Sign in with ChatGPT" ]
    , Test.test "a sign-in that fails says why and can be tried again" <|
        \() ->
            signedOut
                |> ProgramTest.clickButton "Sign in"
                |> ProgramTest.simulateHttpResponse "POST" usercode (status 500)
                |> ProgramTest.ensureViewHas [ Selector.text "Couldn't sign in to ChatGPT." ]
                |> ProgramTest.ensureViewHas [ Selector.text "HTTP 500" ]
                |> ProgramTest.clickButton "Sign in"
                |> ProgramTest.expectViewHas [ Selector.text "Asking OpenAI for a code…" ]
    , Test.test "sending a prompt sends the conversation, with the session and the WhatsApp tools" <|
        \() ->
            prompted
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "Prompt"
                        (Json.Decode.map4 (\id account roles tools -> { id = id, account = account, roles = roles, tools = tools })
                            (Json.Decode.field "id" Json.Decode.string)
                            (Json.Decode.field "account" Json.Decode.string)
                            (Json.Decode.at [ "body", "input" ] (Json.Decode.list (Json.Decode.field "role" Json.Decode.string)))
                            (Json.Decode.at [ "body", "tools" ] (Json.Decode.list (Json.Decode.field "name" Json.Decode.string)))
                        )
                    )
                    (List.filterMap identity
                        >> Expect.equal [ { id = "1", account = "account", roles = [ "user" ], tools = [ "list_chats", "read_messages", "open_file", "send_message", "send_poll", "create_group" ] } ]
                    )
    , Test.test "a session about to expire is renewed and kept before the prompt goes out" <|
        \() ->
            withSession 1765789200
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm" tag (List.member "Prompt" >> Expect.equal False)
                |> ProgramTest.simulateHttpOk "POST" oauthToken (tokens 1893456000)
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "WriteLocalStorage" (Json.Decode.field "value" Json.Decode.string)
                        |> Json.Decode.andThen
                            (\written ->
                                case written of
                                    Just _ ->
                                        Json.Decode.succeed written

                                    Nothing ->
                                        message "Prompt" (Json.Decode.field "token" Json.Decode.string)
                            )
                    )
                    (List.filterMap identity >> Expect.equal [ Token.session 1893456000, Token.access 1893456000 ])
    , Test.test "a session that can't be renewed is signed out of" <|
        \() ->
            withSession 1765789200
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> ProgramTest.simulateHttpResponse "POST" oauthToken (status 401)
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "WriteLocalStorage" (Json.Decode.field "value" (Json.Decode.nullable Json.Decode.string)))
                    (List.filterMap identity >> Expect.equal [ Nothing ])
                |> ProgramTest.ensureViewHas [ Selector.text "Couldn't sign in to ChatGPT." ]
                |> ProgramTest.expectViewHas [ Selector.text "Sign in with ChatGPT" ]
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
                |> promptEvent "PromptErr" [ ( "error", Json.Encode.string "Error: HTTP 400: Store must be set to false" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Hel" ]
                |> ProgramTest.expectViewHas [ Selector.text "Error: HTTP 400: Store must be set to false" ]
    , Test.test "a request the server turns down says why" <|
        \() ->
            prompted
                |> begins
                |> promptEvent "PromptRefused" [ ( "status", Json.Encode.int 400 ), ( "body", Json.Encode.string "{\"detail\":\"Store must be set to false\"}" ) ]
                |> ProgramTest.expectViewHas [ Selector.text "HTTP 400: Store must be set to false" ]
    , Test.test "a reply the model gives up on keeps what arrived, says why and is aborted" <|
        \() ->
            prompted
                |> begins
                |> says "Hel"
                |> promptEvent "PromptChunk" [ ( "text", Json.Encode.string "data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"message\":\"Overloaded\"}}}\n\n" ) ]
                |> says "lo"
                |> ProgramTest.ensureViewHas [ Selector.text "Hel" ]
                |> ProgramTest.ensureViewHasNot [ Selector.text "Hello" ]
                |> ProgramTest.ensureViewHas [ Selector.text "Overloaded" ]
                |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.member "AbortPrompt" >> Expect.equal True)
    , Test.test "an empty reply is an error" <|
        \() ->
            prompted
                |> begins
                |> promptEvent "PromptOk" []
                |> ProgramTest.expectViewHas [ Selector.text "It had nothing to say. Try asking in another way." ]
    , Test.test "talking fills the prompt, sends it after a pause, and listens again after the answer" <|
        \() ->
            withSession 1893456000
                |> ProgramTest.clickButton "Talk"
                |> toElm "ListenStarted" [ ( "recognition", recognition ) ]
                |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.placeholder "Listening…") ]
                |> toElm "ListenText" [ ( "text", Json.Encode.string "What's" ) ]
                |> ProgramTest.ensureViewHas [ Selector.id "prompt", Selector.attribute (Html.Attributes.value "What's") ]
                |> ProgramTest.advanceTime 1500
                |> toElm "ListenText" [ ( "text", Json.Encode.string "What's new?" ) ]
                |> ProgramTest.advanceTime 1500
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm" tag (List.member "Prompt" >> Expect.equal False)
                |> ProgramTest.advanceTime 500
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (Json.Decode.oneOf
                        [ message "Prompt" (Json.Decode.at [ "body", "input" ] (Json.Decode.list (Json.Decode.at [ "content", "0", "text" ] Json.Decode.string)))
                            |> Json.Decode.andThen (Maybe.map Json.Decode.succeed >> Maybe.withDefault (Json.Decode.fail "another"))
                        , message "StopListening" (Json.Decode.field "recognition" Json.Decode.string)
                            |> Json.Decode.map (Maybe.map List.singleton >> Maybe.withDefault [])
                        ]
                    )
                    (List.concat >> Expect.equal [ "SpeechRecognition", "What's new?" ])
                |> begins
                |> says "Hello."
                |> promptEvent "PromptOk" []
                |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "Listen" ])
    , Test.test "when the browser stops listening by itself, it listens on after what was said" <|
        \() ->
            withSession 1893456000
                |> ProgramTest.clickButton "Talk"
                |> toElm "ListenStarted" [ ( "recognition", recognition ) ]
                |> toElm "ListenText" [ ( "text", Json.Encode.string "What's" ) ]
                |> toElm "ListenOk" []
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "Listen" (Json.Decode.field "text" Json.Decode.string))
                    (List.filterMap identity >> Expect.equal [ "", "What's" ])
    , Test.test "ending the talk lets go of the microphone" <|
        \() ->
            withSession 1893456000
                |> ProgramTest.clickButton "Talk"
                |> toElm "ListenStarted" [ ( "recognition", recognition ) ]
                |> ProgramTest.clickButton "Stop talking"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "StopListening" (Json.Decode.field "recognition" Json.Decode.string))
                    (List.filterMap identity >> Expect.equal [ "SpeechRecognition" ])
                |> toElm "ListenText" [ ( "text", Json.Encode.string "Hi" ) ]
                |> ProgramTest.advanceTime 2000
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm" tag (List.member "Prompt" >> Expect.equal False)
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Talk") ]
    , Test.test "a microphone that opens after the talk ended is closed" <|
        \() ->
            withSession 1893456000
                |> ProgramTest.clickButton "Talk"
                |> ProgramTest.clickButton "Stop talking"
                |> toElm "ListenStarted" [ ( "recognition", recognition ) ]
                |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.member "StopListening" >> Expect.equal True)
    , Test.test "stopping the reply ends the talk" <|
        \() ->
            prompted
                |> ProgramTest.clickButton "Talk"
                |> begins
                |> says "Hel"
                |> ProgramTest.clickButton "Stop"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm" tag (List.member "Listen" >> Expect.equal False)
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Talk") ]
    , Test.test "a reply that fails ends the talk" <|
        \() ->
            prompted
                |> ProgramTest.clickButton "Talk"
                |> begins
                |> says "Hel"
                |> promptEvent "PromptErr" [ ( "error", Json.Encode.string "Error: HTTP 500" ) ]
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm" tag (List.member "Listen" >> Expect.equal False)
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Talk") ]
    , Test.test "a microphone that can't be used says why" <|
        \() ->
            withSession 1893456000
                |> ProgramTest.clickButton "Talk"
                |> toElm "ListenErr" [ ( "error", Json.Encode.string "NotAllowedError: Permission denied" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Couldn't talk with the assistant." ]
                |> ProgramTest.ensureViewHas [ Selector.text "NotAllowedError: Permission denied" ]
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Talk") ]
    , Test.test "leaving the page ends the talk" <|
        \() ->
            withSession 1893456000
                |> ProgramTest.clickButton "Talk"
                |> toElm "ListenStarted" [ ( "recognition", recognition ) ]
                |> ProgramTest.clickLink "Chats" "#/"
                |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.member "StopListening" >> Expect.equal True)
    ]


{-| In the composer, not while an input method is composing.
-}
pressEnter : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
pressEnter =
    ProgramTest.simulateDomEvent (Query.find [ Selector.id "prompt" ])
        ( "keydown"
        , Json.Encode.object [ ( "key", Json.Encode.string "Enter" ), ( "shiftKey", Json.Encode.bool False ), ( "isComposing", Json.Encode.bool False ) ]
        )


{-| On the assistant's page, with this session from local storage.
-}
withSession : Int -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
withSession exp =
    start flags
        |> ProgramTest.clickLink "Assistant" "#/chat"
        |> toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string "wagent.codex" ), ( "value", Json.Encode.string (Token.session exp) ) ]


signedOut : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
signedOut =
    start flags
        |> ProgramTest.clickLink "Assistant" "#/chat"
        |> toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string "wagent.codex" ), ( "value", Json.Encode.null ) ]


prompted : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
prompted =
    withSession 1893456000
        |> ProgramTest.fillIn "" "Message" "Hi"
        |> pressEnter


usercode : String
usercode =
    "/openai/auth/api/accounts/deviceauth/usercode"


deviceToken : String
deviceToken =
    "/openai/auth/api/accounts/deviceauth/token"


oauthToken : String
oauthToken =
    "/openai/auth/oauth/token"


tokens : Int -> String
tokens exp =
    Json.Encode.encode 0 (Json.Encode.object [ ( "access_token", Json.Encode.string (Token.access exp) ), ( "refresh_token", Json.Encode.string "refresh-token" ) ])


status : Int -> Http.Response String
status code =
    Http.BadStatus_ { url = "", statusCode = code, statusText = "", headers = Dict.empty } ""


controller : Json.Encode.Value
controller =
    Json.Encode.string "AbortController"


recognition : Json.Encode.Value
recognition =
    Json.Encode.string "SpeechRecognition"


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
    promptEvent "PromptChunk"
        [ ( "text"
          , Json.Encode.string
                ("data: "
                    ++ Json.Encode.encode 0 (Json.Encode.object [ ( "type", Json.Encode.string "response.output_text.delta" ), ( "delta", Json.Encode.string text ) ])
                    ++ "\n\n"
                )
          )
        ]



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

        Main.Post request ->
            SimulatedEffect.Http.request
                { method = "POST"
                , headers = []
                , url = request.url
                , body = SimulatedEffect.Http.stringBody request.mime request.body
                , expect =
                    SimulatedEffect.Http.expectStringResponse
                        (\result ->
                            case result of
                                Ok msg ->
                                    msg

                                Err impossible ->
                                    never impossible
                        )
                        (request.expect >> Ok)
                , timeout = Nothing
                , tracker = Nothing
                }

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

        Main.Toasting _ ->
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
