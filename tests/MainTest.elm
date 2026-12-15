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
import Ollama.Client
import Ollama.Decision
import Ollama.Models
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
import WhatsApp.Client as Client


suite : Test.Test
suite =
    Test.describe "Main"
        [ Test.test "boots by reading the theme and the model, and opening the database" <|
            \() ->
                start flags
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "ReadLocalStorage", "ReadLocalStorage", "OpenDatabase" ])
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
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "ReadLocalStorage", "ReadLocalStorage", "OpenDatabase", "ReadDatabase" ])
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
        , Test.describe "Ollama" ollama
        , Test.describe "Decisions" decisions
        , Test.test "a socket the app didn't ask for is closed" <|
            \() ->
                loaded
                    |> toElm "SocketOpenOk" [ ( "socket", socket ) ]
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.reverse >> List.head >> Expect.equal (Just "CloseSocket"))
        ]


ollama : List Test.Test
ollama =
    [ Test.test "lists the server's chat models when the page opens" <|
        \() ->
            withModels
                |> ProgramTest.ensureViewHas [ Selector.tag "option", Selector.text "qwen4:35b-a3b-nvfp4" ]
                |> ProgramTest.expectViewHasNot [ Selector.tag "option", Selector.text "embeddinggemma" ]
    , Test.test "a picked model is saved" <|
        \() ->
            withSaved Nothing
                |> ProgramTest.simulateHttpOk "GET" "/api/tags" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask qwen4 anything." ]
                |> ProgramTest.simulateDomEvent (Query.find [ Selector.tag "select" ]) ( "input", Json.Encode.object [ ( "target", Json.Encode.object [ ( "value", Json.Encode.string "gemma4" ) ] ) ] )
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gemma4 anything." ]
                |> expectStored [ ( "ollapp.model", Just "gemma4" ) ]
    , Test.test "the saved model is selected again" <|
        \() ->
            withSaved (Just "gemma4")
                |> ProgramTest.simulateHttpOk "GET" "/api/tags" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gemma4 anything." ]
                |> expectStored []
    , Test.test "a saved model the server no longer has is forgotten" <|
        \() ->
            withSaved (Just "llama3")
                |> ProgramTest.simulateHttpOk "GET" "/api/tags" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask qwen4 anything." ]
                |> expectStored [ ( "ollapp.model", Nothing ) ]
    , Test.test "the saved model outlives a server that can't be reached" <|
        \() ->
            withSaved (Just "gemma4")
                |> ProgramTest.simulateHttpResponse "GET" "/api/tags" Http.NetworkError_
                |> ProgramTest.clickButton "Retry"
                |> ProgramTest.simulateHttpOk "GET" "/api/tags" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gemma4 anything." ]
                |> expectStored []
    , Test.test "an unreachable server can be retried" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Ollama" "/chat"
                |> ProgramTest.simulateHttpResponse "GET" "/api/tags" Http.NetworkError_
                |> ProgramTest.ensureViewHas [ Selector.text "Couldn't reach Ollama. Is it running?" ]
                |> ProgramTest.clickButton "Retry"
                |> ProgramTest.simulateHttpOk "GET" "/api/tags" tags
                |> ProgramTest.expectViewHas [ Selector.text "Ask qwen4:35b-a3b-nvfp4 anything." ]
    , Test.test "sending a prompt streams the conversation, with thinking on and the WhatsApp tools" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "StreamOllama"
                        (Json.Decode.field "message"
                            (Json.Decode.map5 (\t url think asked tools -> { tag = t, url = url, think = think, asked = asked, tools = tools })
                                (Json.Decode.field "tag" Json.Decode.string)
                                (Json.Decode.field "url" Json.Decode.string)
                                (Json.Decode.at [ "body", "think" ] Json.Decode.bool)
                                (Json.Decode.at [ "body", "messages" ] (Json.Decode.list (Json.Decode.field "role" Json.Decode.string)))
                                (Json.Decode.at [ "body", "tools" ] (Json.Decode.list (Json.Decode.at [ "function", "name" ] Json.Decode.string)))
                            )
                        )
                    )
                    (List.filterMap identity
                        >> Expect.equal [ { tag = "Start", url = "/api/chat", think = True, asked = [ "system", "user" ], tools = [ "list_chats", "read_messages", "open_file", "send_message", "send_poll", "create_group" ] } ]
                    )
    , Test.test "a cloud model gets neither the WhatsApp tools nor the system prompt" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Ollama" "/chat"
                |> ProgramTest.simulateHttpOk "GET" "/api/tags" """{"models":[{"name":"gpt-oss:120b-cloud","remote_host":"https://ollama.com:443","size":384,"capabilities":["completion","tools"]}]}"""
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "StreamOllama" (Json.Decode.at [ "message", "body" ] (Json.Decode.map (Json.Encode.encode 0) Json.Decode.value)))
                    (List.filterMap identity
                        >> Expect.equal [ """{"stream":true,"model":"gpt-oss:120b-cloud","messages":[{"role":"user","content":"Hi"}]}""" ]
                    )
    , Test.test "the reply shows as it arrives, then joins the conversation" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> streamEvent "Started" [ ( "controller", controller ) ]
                |> streamLine """{"model":"qwen4","created_at":"2026-12-14T00:00:00Z","message":{"role":"assistant","content":"","thinking":"A greeting."},"done":false}"""
                |> ProgramTest.ensureViewHas [ Selector.text "Thinking…" ]
                |> streamLine """{"model":"qwen4","created_at":"2026-12-14T00:00:00Z","message":{"role":"assistant","content":"Hello"},"done":false}"""
                |> ProgramTest.ensureViewHas [ Selector.text "Hello▍" ]
                |> streamLine """{"model":"qwen4","created_at":"2026-12-14T00:00:00Z","message":{"role":"assistant","content":" there."},"done":false}"""
                |> streamLine """{"model":"qwen4","created_at":"2026-12-14T00:00:00Z","message":{"role":"assistant","content":""},"done":true,"done_reason":"stop","eval_count":3}"""
                |> streamEvent "Ended" []
                |> ProgramTest.ensureViewHas [ Selector.text "Hello there." ]
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Send") ]
    , Test.test "stop aborts the stream and keeps what arrived" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> streamEvent "Started" [ ( "controller", controller ) ]
                |> streamLine """{"model":"qwen4","created_at":"2026-12-14T00:00:00Z","message":{"role":"assistant","content":"Hel"},"done":false}"""
                |> ProgramTest.clickButton "Stop"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "StreamOllama" (Json.Decode.at [ "message", "tag" ] Json.Decode.string))
                    (List.filterMap identity >> Expect.equal [ "Start", "Abort" ])
                |> streamEvent "Aborted" []
                |> ProgramTest.expectViewHas [ Selector.text "Hel" ]
    , Test.test "a failed stream shows the server's error" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> streamEvent "Started" [ ( "controller", controller ) ]
                |> streamEvent "Failed" [ ( "status", Json.Encode.int 404 ), ( "error", Json.Encode.string """{"error":"model 'qwen4' not found"}""" ) ]
                |> ProgramTest.expectViewHas [ Selector.text "HTTP 404: model 'qwen4' not found" ]
    ]


decisions : List Test.Test
decisions =
    [ Test.test "opening the page asks Clef about the first sample only" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Decide" "/decide"
                |> ProgramTest.expectHttpRequest "POST"
                    "/v1/systemone"
                    (.body
                        >> Json.Decode.decodeString
                            (Json.Decode.map3 (\model state questions -> ( model, String.left 32 state, questions ))
                                (Json.Decode.field "model" Json.Decode.string)
                                (Json.Decode.field "state" Json.Decode.string)
                                (Json.Decode.field "questions" (Json.Decode.keyValuePairs Json.Decode.value |> Json.Decode.map (List.map Tuple.first)))
                            )
                        >> Expect.equal (Ok ( "clef", "From: dana@brightloop.example\nSu", [ "category", "priority", "needs_reply", "sentiment" ] ))
                    )
    , Test.test "an answer shows typed, then the next sample is asked" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Decide" "/decide"
                |> ProgramTest.simulateHttpOk "POST" "/v1/systemone" triage
                |> ProgramTest.ensureViewHas [ Selector.text "High · Technical Issue" ]
                |> ProgramTest.ensureViewHas [ Selector.text "confidence 100%" ]
                |> ProgramTest.ensureViewHas [ Selector.text "score 2.30 / 3" ]
                |> ProgramTest.ensureViewHas [ Selector.text "p(yes) 28%" ]
                |> ProgramTest.expectHttpRequest "POST"
                    "/v1/systemone"
                    (.body
                        >> Json.Decode.decodeString (Json.Decode.field "state" Json.Decode.string)
                        >> Result.map (String.contains "Guest post opportunity")
                        >> Expect.equal (Ok True)
                    )
    , Test.test "a missing model stops the pass and says how to pull it" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Decide" "/decide"
                |> ProgramTest.simulateHttpResponse "POST"
                    "/v1/systemone"
                    (Http.BadStatus_ { url = "/v1/systemone", statusCode = 404, statusText = "Not Found", headers = Dict.empty } """{"error":"model 'clef' not found"}""")
                |> ProgramTest.ensureViewHas [ Selector.text "HTTP 404: model 'clef' not found. Pull it with “ollama pull clef”." ]
                |> ProgramTest.expectHttpRequests "POST" "/v1/systemone" (List.length >> Expect.equal 0)
    , Test.test "another scenario asks about its own samples" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "Decide" "/decide"
                |> ProgramTest.simulateHttpResponse "POST"
                    "/v1/systemone"
                    (Http.BadStatus_ { url = "/v1/systemone", statusCode = 404, statusText = "Not Found", headers = Dict.empty } """{"error":"model 'clef' not found"}""")
                |> ProgramTest.clickButton "Comment moderation"
                |> ProgramTest.expectHttpRequest "POST"
                    "/v1/systemone"
                    (.body
                        >> Json.Decode.decodeString (Json.Decode.field "questions" (Json.Decode.keyValuePairs Json.Decode.value |> Json.Decode.map (List.map Tuple.first)))
                        >> Expect.equal (Ok [ "action", "sentiment", "spam", "attack" ])
                    )
    ]


{-| In the composer, not while an input method is composing.
-}
pressEnter : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
pressEnter =
    ProgramTest.simulateDomEvent (Query.find [ Selector.id "prompt" ])
        ( "keydown"
        , Json.Encode.object [ ( "key", Json.Encode.string "Enter" ), ( "shiftKey", Json.Encode.bool False ), ( "isComposing", Json.Encode.bool False ) ]
        )


{-| Clef's answers about the first email, in the documented response shape.
-}
triage : String
triage =
    """{"model":"clef","answers":{"category":{"type":"choice","choice":"technical_issue","probabilities":{"technical_issue":0.998,"sales_inquiry":0.001,"newsletter_or_spam":0.0,"billing":0.001,"partnership":0.0},"confidence":0.997},"priority":{"type":"score","score":2.3,"legend":["low","medium","high","urgent"],"probabilities":{"0":0.09,"1":0.17,"2":0.1,"3":0.65},"confidence":0.41},"needs_reply":{"type":"noul","noul":0.28},"sentiment":{"type":"score","score":0.42,"legend":["upset","neutral","pleased"],"probabilities":{"0":0.6,"1":0.38,"2":0.02},"confidence":0.3}},"usage":{"input_tokens":212,"output_tokens":4}}"""


{-| On the Ollama page, with one chat model and one embedding model listed.
-}
withModels : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
withModels =
    start flags
        |> ProgramTest.clickLink "Ollama" "/chat"
        |> ProgramTest.simulateHttpOk "GET" "/api/tags" tags


{-| On the Ollama page, with this model saved and the list still to come.
-}
withSaved : Maybe String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
withSaved name =
    start flags
        |> toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string "ollapp.model" ), ( "value", Maybe.withDefault Json.Encode.null (Maybe.map Json.Encode.string name) ) ]
        |> ProgramTest.clickLink "Ollama" "/chat"


twoModels : String
twoModels =
    """{"models":[{"name":"qwen4","size":1,"capabilities":["completion"]},{"name":"gemma4","size":1,"capabilities":["completion"]}]}"""


{-| What went to localStorage: a key without a value is deleted.
-}
expectStored : List ( String, Maybe String ) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> Expect.Expectation
expectStored expected =
    ProgramTest.expectOutgoingPortValues "interopFromElm"
        (message "WriteLocalStorage" (Json.Decode.map2 Tuple.pair (Json.Decode.field "key" Json.Decode.string) (Json.Decode.field "value" (Json.Decode.nullable Json.Decode.string))))
        (List.filterMap identity >> Expect.equal expected)


tags : String
tags =
    """{"models":[{"name":"qwen4:35b-a3b-nvfp4","size":35891786705,"capabilities":["completion","vision","tools","thinking"]},{"name":"embeddinggemma","size":621875417,"capabilities":["embedding"]}]}"""


controller : Json.Encode.Value
controller =
    Json.Encode.string "AbortController"


{-| An event of the first reply's stream (id "1"), from `src/ollama.ts`.
-}
streamEvent : String -> List ( String, Json.Encode.Value ) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
streamEvent name fields =
    toElm "OllamaEvent"
        [ ( "event", Json.Encode.object (( "tag", Json.Encode.string name ) :: ( "id", Json.Encode.string "1" ) :: fields) ) ]


streamLine : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
streamLine line =
    streamEvent "Line" [ ( "line", Json.Encode.string line ) ]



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

        Main.ListOllamaModels ->
            SimulatedEffect.Http.get
                { url = "/api/tags"
                , expect = SimulatedEffect.Http.expectStringResponse Main.GotOllamaModels (Ollama.Client.fromResponse Ollama.Models.decoder)
                }

        Main.SelectAttachments _ ->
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

        Main.Decide { pass, index, request } ->
            SimulatedEffect.Http.post
                { url = "/v1/systemone"
                , body = SimulatedEffect.Http.jsonBody (Ollama.Decision.encode request)
                , expect =
                    SimulatedEffect.Http.expectStringResponse (Main.Decided pass index)
                        (Ollama.Client.fromResponse (Ollama.Decision.decoder request.questions)
                            >> Result.map (\response -> { response = response, ms = 100 + 10 * index })
                        )
                }

        Main.Speak _ ->
            SimulatedEffect.Cmd.none

        Main.Transcribe _ ->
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
