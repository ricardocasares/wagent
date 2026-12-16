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
import OpenAI.Client
import OpenAI.Models
import ProgramTest
import Settings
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
        [ Test.test "boots by reading the theme, the model and the settings, and opening the database" <|
            \() ->
                start flags
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "ReadLocalStorage", "ReadLocalStorage", "ReadLocalStorage", "OpenDatabase" ])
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
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (Expect.equal [ "ReadLocalStorage", "ReadLocalStorage", "ReadLocalStorage", "OpenDatabase", "ReadDatabase" ])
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
        , Test.describe "OpenAI" openai
        , Test.describe "Settings" configuring
        , Test.test "a socket the app didn't ask for is closed" <|
            \() ->
                loaded
                    |> toElm "SocketOpenOk" [ ( "socket", socket ) ]
                    |> ProgramTest.expectOutgoingPortValues "interopFromElm" tag (List.reverse >> List.head >> Expect.equal (Just "CloseSocket"))
        ]


openai : List Test.Test
openai =
    [ Test.test "lists the server's chat models when the page opens" <|
        \() ->
            withModels
                |> ProgramTest.ensureViewHas [ Selector.tag "option", Selector.text "gpt-6.2-sol" ]
                |> ProgramTest.expectViewHasNot [ Selector.tag "option", Selector.text "gpt-image-2" ]
    , Test.test "a picked model is saved" <|
        \() ->
            withSaved Nothing
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gpt-6.2-sol anything." ]
                |> ProgramTest.simulateDomEvent (Query.find [ Selector.tag "select" ]) ( "input", Json.Encode.object [ ( "target", Json.Encode.object [ ( "value", Json.Encode.string "gpt-6-luna" ) ] ) ] )
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gpt-6-luna anything." ]
                |> expectStored [ ( "ollapp.model", Just "gpt-6-luna" ) ]
    , Test.test "the saved model is selected again" <|
        \() ->
            withSaved (Just "gpt-6-luna")
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gpt-6-luna anything." ]
                |> expectStored []
    , Test.test "a saved model the server no longer has is forgotten" <|
        \() ->
            withSaved (Just "gpt-4o")
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gpt-6.2-sol anything." ]
                |> expectStored [ ( "ollapp.model", Nothing ) ]
    , Test.test "the saved model outlives a server that can't be reached" <|
        \() ->
            withSaved (Just "gpt-6-luna")
                |> ProgramTest.simulateHttpResponse "GET" "/v1/models" Http.NetworkError_
                |> ProgramTest.clickButton "Retry"
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" twoModels
                |> ProgramTest.ensureViewHas [ Selector.text "Ask gpt-6-luna anything." ]
                |> expectStored []
    , Test.test "an unreachable server can be retried" <|
        \() ->
            start flags
                |> ProgramTest.clickLink "OpenAI" "/chat"
                |> ProgramTest.simulateHttpResponse "GET" "/v1/models" Http.NetworkError_
                |> ProgramTest.ensureViewHas [ Selector.text "Couldn't reach the server." ]
                |> ProgramTest.clickButton "Retry"
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" tags
                |> ProgramTest.expectViewHas [ Selector.text "Ask gpt-6.2-sol anything." ]
    , Test.test "sending a prompt streams the conversation, with thinking on and the WhatsApp tools" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> ProgramTest.expectOutgoingPortValues "interopFromElm"
                    (message "Fetch"
                        (Json.Decode.map5 (\method url effort asked tools -> { method = method, url = url, effort = effort, asked = asked, tools = tools })
                            (Json.Decode.field "method" Json.Decode.string)
                            (Json.Decode.field "url" Json.Decode.string)
                            (body (Json.Decode.field "reasoning_effort" Json.Decode.string))
                            (body (Json.Decode.field "messages" (Json.Decode.list (Json.Decode.field "role" Json.Decode.string))))
                            (body (Json.Decode.field "tools" (Json.Decode.list (Json.Decode.at [ "function", "name" ] Json.Decode.string))))
                        )
                    )
                    (List.filterMap identity
                        >> Expect.equal [ { method = "POST", url = "/v1/chat/completions", effort = "medium", asked = [ "system", "user" ], tools = [ "list_chats", "read_messages", "open_file", "send_message", "send_poll", "create_group" ] } ]
                    )
    , Test.test "the reply shows as it arrives, then joins the conversation" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> responds 200
                |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","reasoning_content":"A greeting."},"finish_reason":null}]}"""
                |> ProgramTest.ensureViewHas [ Selector.text "Thinking…" ]
                |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":"Hello"},"finish_reason":null}]}"""
                |> ProgramTest.ensureViewHas [ Selector.text "Hello▍" ]
                |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":" there."},"finish_reason":null}]}"""
                |> streamLine """data: {"choices":[{"index":0,"delta":{},"finish_reason":"stop"}]}"""
                |> fetchEvent "FetchOk" []
                |> ProgramTest.ensureViewHas [ Selector.text "Hello there." ]
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Send") ]
    , Test.test "stop aborts the stream and keeps what arrived" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> responds 200
                |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":"Hel"},"finish_reason":null}]}"""
                |> ProgramTest.clickButton "Stop"
                |> ProgramTest.ensureOutgoingPortValues "interopFromElm"
                    (message "AbortFetch" (Json.Decode.field "controller" Json.Decode.string))
                    (List.filterMap identity >> Expect.equal [ "AbortController" ])
                |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":"lo"},"finish_reason":null}]}"""
                |> toElm "FetchAbortOk" []
                |> fetchEvent "FetchErr" [ ( "error", Json.Encode.string "AbortError: signal is aborted without reason" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Hel" ]
                |> ProgramTest.ensureViewHasNot [ Selector.text "Hello" ]
                |> ProgramTest.expectViewHasNot [ Selector.attribute (Html.Attributes.attribute "role" "alert") ]
    , Test.test "a reply can be stopped before the server responds" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> fetchEvent "FetchStarted" [ ( "controller", controller ) ]
                |> ProgramTest.clickButton "Stop"
                |> ProgramTest.expectViewHas [ Selector.tag "button", Selector.attribute (Html.Attributes.attribute "aria-label" "Send") ]
    , Test.test "lines split across chunks, and several in one, make the same reply" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> responds 200
                |> chunk "data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"Hel"
                |> chunk "lo\"},\"finish_reason\":null}]}\u{000D}\n\u{000D}\ndata: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\" there.\"},\"finish_reason\":null}]}\n\ndata: {\"choices\":[{\"index\":0,\"delta\":{},\"finish_reason\":\"stop\"}]}"
                |> fetchEvent "FetchOk" []
                |> ProgramTest.ensureViewHas [ Selector.text "Hello there." ]
                |> ProgramTest.expectViewHasNot [ Selector.attribute (Html.Attributes.attribute "role" "alert") ]
    , Test.test "a connection that fails keeps what arrived" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> responds 200
                |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":"Hel"},"finish_reason":null}]}"""
                |> fetchEvent "FetchErr" [ ( "error", Json.Encode.string "TypeError: network error" ) ]
                |> ProgramTest.ensureViewHas [ Selector.text "Hel" ]
                |> ProgramTest.expectViewHas [ Selector.text "OpenAI couldn't answer." ]
    , Test.test "a failed stream shows the server's error" <|
        \() ->
            withModels
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> responds 404
                |> chunk """{"error":{"message":"unknown provider for model gpt-6.2-sol","type":"invalid_request_error"}}"""
                |> fetchEvent "FetchOk" []
                |> ProgramTest.expectViewHas [ Selector.text "HTTP 404: unknown provider for model gpt-6.2-sol" ]
    ]


configuring : List Test.Test
configuring =
    [ Test.test "saving keeps the key, without the spaces around it" <|
        \() ->
            onSettings
                |> ProgramTest.fillIn "token" "API key" " secret "
                |> ProgramTest.clickButton "Save"
                |> expectStored [ ( "ollapp.settings", Just """{"token":"secret"}""" ) ]
    , Test.test "nothing changes until it's saved" <|
        \() ->
            onSettings
                |> ProgramTest.fillIn "token" "API key" "secret"
                |> ProgramTest.clickLink "OpenAI" "/chat"
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" tags
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> expectKeys [ Nothing ]
    , Test.test "the page opened first waits for the saved settings" <|
        \() ->
            startAt "/chat"
                |> ProgramTest.ensureHttpRequests "GET" "/v1/models" (List.length >> Expect.equal 0)
                |> stored (Just """{"token":"secret"}""")
                |> ProgramTest.expectHttpRequestWasMade "GET" "/v1/models"
    , Test.test "settings that don't decode are an error, and it asks without a key" <|
        \() ->
            startAt "/chat"
                |> stored (Just "nonsense")
                |> ProgramTest.ensureViewHas [ Selector.attribute (Html.Attributes.attribute "role" "alert") ]
                |> ProgramTest.expectHttpRequestWasMade "GET" "/v1/models"
    , Test.test "chats go out with the key, also one saved next to a host" <|
        \() ->
            startAt "/chat"
                |> stored (Just """{"host":"Cloud","token":"secret"}""")
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" tags
                |> ProgramTest.fillIn "" "Message" "Hi"
                |> pressEnter
                |> expectKeys [ Just "Bearer secret" ]
    , Test.test "another key keeps the chat and lists the models again" <|
        \() ->
            replied
                |> ProgramTest.clickLink "Settings" "/settings"
                |> ProgramTest.fillIn "token" "API key" "secret"
                |> ProgramTest.clickButton "Save"
                |> ProgramTest.clickLink "OpenAI" "/chat"
                |> ProgramTest.simulateHttpOk "GET" "/v1/models" tags
                |> ProgramTest.expectViewHas [ Selector.text "Hello there" ]
    ]


{-| The `Authorization` of each chat request.
-}
expectKeys : List (Maybe String) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> Expect.Expectation
expectKeys expected =
    ProgramTest.expectOutgoingPortValues "interopFromElm"
        (message "Fetch"
            (Json.Decode.field "headers" (Json.Decode.list (Json.Decode.map2 Tuple.pair (Json.Decode.index 0 Json.Decode.string) (Json.Decode.index 1 Json.Decode.string)))
                |> Json.Decode.map (Dict.fromList >> Dict.get "Authorization")
            )
        )
        (List.filterMap identity >> Expect.equal expected)


onSettings : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
onSettings =
    start flags |> ProgramTest.clickLink "Settings" "/settings"


{-| What localStorage has under the settings' key.
-}
stored : Maybe String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
stored value =
    toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string "ollapp.settings" ), ( "value", Maybe.withDefault Json.Encode.null (Maybe.map Json.Encode.string value) ) ]


{-| A chat with one answer in it.
-}
replied : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
replied =
    withModels
        |> ProgramTest.fillIn "" "Message" "Hi"
        |> pressEnter
        |> responds 200
        |> streamLine """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":"Hello there"},"finish_reason":"stop"}]}"""


{-| In the composer, not while an input method is composing.
-}
pressEnter : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
pressEnter =
    ProgramTest.simulateDomEvent (Query.find [ Selector.id "prompt" ])
        ( "keydown"
        , Json.Encode.object [ ( "key", Json.Encode.string "Enter" ), ( "shiftKey", Json.Encode.bool False ), ( "isComposing", Json.Encode.bool False ) ]
        )


{-| On the OpenAI page, with one chat model and one image model listed.
-}
withModels : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
withModels =
    start flags
        |> ProgramTest.clickLink "OpenAI" "/chat"
        |> ProgramTest.simulateHttpOk "GET" "/v1/models" tags


{-| On the OpenAI page, with this model saved and the list still to come.
-}
withSaved : Maybe String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
withSaved name =
    start flags
        |> toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string "ollapp.model" ), ( "value", Maybe.withDefault Json.Encode.null (Maybe.map Json.Encode.string name) ) ]
        |> ProgramTest.clickLink "OpenAI" "/chat"


twoModels : String
twoModels =
    """{"object":"list","data":[{"id":"gpt-6-luna","object":"model","created":1790035200,"owned_by":"openai"},{"id":"gpt-6.2-sol","object":"model","created":1794942000,"owned_by":"openai"}]}"""


{-| What went to localStorage: a key without a value is deleted.
-}
expectStored : List ( String, Maybe String ) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> Expect.Expectation
expectStored expected =
    ProgramTest.expectOutgoingPortValues "interopFromElm"
        (message "WriteLocalStorage" (Json.Decode.map2 Tuple.pair (Json.Decode.field "key" Json.Decode.string) (Json.Decode.field "value" (Json.Decode.nullable Json.Decode.string))))
        (List.filterMap identity >> Expect.equal expected)


tags : String
tags =
    """{"object":"list","data":[{"id":"gpt-image-2","object":"model","created":1704067200,"owned_by":"openai"},{"id":"gpt-6.2-sol","object":"model","created":1794942000,"owned_by":"openai"}]}"""


controller : Json.Encode.Value
controller =
    Json.Encode.string "AbortController"


{-| The JSON a request sends.
-}
body : Json.Decode.Decoder a -> Json.Decode.Decoder a
body decoder =
    Json.Decode.field "body" Json.Decode.string
        |> Json.Decode.andThen
            (\json ->
                case Json.Decode.decodeString decoder json of
                    Ok value ->
                        Json.Decode.succeed value

                    Err error ->
                        Json.Decode.fail (Json.Decode.errorToString error)
            )


{-| What becomes of the first reply's request (id "1").
-}
fetchEvent : String -> List ( String, Json.Encode.Value ) -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
fetchEvent name fields =
    toElm name (( "id", Json.Encode.string "1" ) :: fields)


responds : Int -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
responds status =
    fetchEvent "FetchStarted" [ ( "controller", controller ) ]
        >> fetchEvent "FetchResponse" [ ( "status", Json.Encode.int status ) ]


chunk : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
chunk text =
    fetchEvent "FetchChunk" [ ( "text", Json.Encode.string text ) ]


streamLine : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
streamLine line =
    chunk (line ++ "\n\n")



-- SETUP


start : Json.Encode.Value -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
start =
    startOn "/"


startAt : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
startAt path =
    startOn path flags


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

        Main.ListOpenAIModels settings ->
            SimulatedEffect.Http.get
                { url = (Settings.config settings).url ++ "/v1/models"
                , expect = SimulatedEffect.Http.expectStringResponse (Main.GotOpenAIModels settings) (OpenAI.Client.fromResponse OpenAI.Models.decoder)
                }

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
