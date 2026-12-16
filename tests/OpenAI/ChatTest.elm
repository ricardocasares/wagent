module OpenAI.ChatTest exposing (suite)

import Base64
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Chat as Chat
import OpenAI.Client as Client
import Test


suite : Test.Test
suite =
    Test.describe "OpenAI.Chat"
        [ Test.describe "encode"
            [ Test.test "a bare request sends only the model and messages" <|
                \() ->
                    Chat.request "gpt-6-luna" [ Chat.User { content = "why is the sky blue?", images = [] } ]
                        |> encoded
                        |> Expect.equal """{"model":"gpt-6-luna","messages":[{"role":"user","content":"why is the sky blue?"}]}"""
            , Test.test "every setting" <|
                \() ->
                    { model = "gpt-6-luna"
                    , messages = [ Chat.System "Answer briefly." ]
                    , tools = [ { name = "get_temperature", description = "Get the temperature", parameters = Encode.object [ ( "type", Encode.string "object" ) ] } ]
                    , format = Just (Chat.Schema { name = "weather", schema = Encode.object [ ( "type", Encode.string "object" ) ] })
                    , options = [ Client.Seed 42, Client.Temperature 0, Client.TopP 0.95, Client.Stop [ "END" ], Client.MaxTokens 200 ]
                    , effort = Just Chat.Low
                    }
                        |> encoded
                        |> Expect.equal """{"model":"gpt-6-luna","messages":[{"role":"system","content":"Answer briefly."}],"tools":[{"type":"function","function":{"name":"get_temperature","description":"Get the temperature","parameters":{"type":"object"}}}],"response_format":{"type":"json_schema","json_schema":{"name":"weather","schema":{"type":"object"}}},"seed":42,"temperature":0,"top_p":0.95,"stop":["END"],"max_completion_tokens":200,"reasoning_effort":"low"}"""
            , Test.test "format json, thinking off" <|
                \() ->
                    let
                        bare =
                            Chat.request "gpt-6-luna" []
                    in
                    { bare | format = Just Chat.Json, effort = Just Chat.Off }
                        |> encoded
                        |> Expect.equal """{"model":"gpt-6-luna","messages":[],"response_format":{"type":"json_object"},"reasoning_effort":"none"}"""
            , Test.test "an image goes as a part of the content, by its type" <|
                \() ->
                    Chat.request "gpt-6-luna" [ Chat.User { content = "What is it?", images = [ Base64.toBytesUnsafe "iVBORw==", Base64.toBytesUnsafe "/9j/4A==" ] } ]
                        |> encoded
                        |> Expect.equal """{"model":"gpt-6-luna","messages":[{"role":"user","content":[{"type":"text","text":"What is it?"},{"type":"image_url","image_url":{"url":"data:image/png;base64,iVBORw=="}},{"type":"image_url","image_url":{"url":"data:image/jpeg;base64,/9j/4A=="}}]}]}"""
            , Test.test "tool results name the calls they answer, and their images come after all of them" <|
                \() ->
                    Chat.request "gpt-6-luna"
                        [ Chat.Assistant { content = "", thinking = "Two files.", calls = [ { id = "call_a", name = "open_file", arguments = """{"id":"1"}""" }, { id = "call_b", name = "open_file", arguments = """{"id":"2"}""" } ] }
                        , Chat.ToolResult { name = "open_file", content = "one", images = [ Base64.toBytesUnsafe "iVBORw==" ] }
                        , Chat.ToolResult { name = "open_file", content = "two", images = [] }
                        , Chat.Assistant { content = "A cat.", thinking = "", calls = [] }
                        ]
                        |> encoded
                        |> Expect.equal """{"model":"gpt-6-luna","messages":[{"role":"assistant","content":"","tool_calls":[{"id":"call_a","type":"function","function":{"name":"open_file","arguments":"{\\"id\\":\\"1\\"}"}},{"id":"call_b","type":"function","function":{"name":"open_file","arguments":"{\\"id\\":\\"2\\"}"}}]},{"role":"tool","tool_call_id":"call_a","content":"one"},{"role":"tool","tool_call_id":"call_b","content":"two"},{"role":"user","content":[{"type":"text","text":"The images the tools returned:"},{"type":"image_url","image_url":{"url":"data:image/png;base64,iVBORw=="}}]},{"role":"assistant","content":"A cat."}]}"""
            ]
        , Test.describe "decoder"
            [ Test.test "a whole reply, with null fields (CLIProxyAPI)" <|
                \() ->
                    Decode.decodeString Chat.decoder """{"id":"resp_0b8d","object":"chat.completion","created":1797348337,"model":"gpt-6-luna","choices":[{"index":0,"message":{"role":"assistant","content":"The picture is red.","reasoning_content":null,"tool_calls":null},"finish_reason":"stop","native_finish_reason":"stop"}],"usage":{"completion_tokens":9,"total_tokens":83,"prompt_tokens":74}}"""
                        |> Expect.equal (Ok { message = { content = "The picture is red.", thinking = "", calls = [] }, reason = Chat.Stopped })
            , Test.test "a tool call" <|
                \() ->
                    Decode.decodeString Chat.decoder """{"choices":[{"index":0,"message":{"role":"assistant","content":null,"tool_calls":[{"id":"call_1","type":"function","function":{"name":"get_temperature","arguments":"{\\"city\\":\\"Rome\\"}"}}]},"finish_reason":"tool_calls"}]}"""
                        |> Expect.equal (Ok { message = { content = "", thinking = "", calls = [ { id = "call_1", name = "get_temperature", arguments = """{"city":"Rome"}""" } ] }, reason = Chat.Called })
            ]
        , Test.describe "step"
            [ Test.test "thinking, then content, then the end" <|
                \() ->
                    fold (hello ++ [ finish "stop", "data: [DONE]" ])
                        |> Chat.end
                        |> Expect.equal (Chat.Finished { message = { content = "Hi there.", thinking = "A greeting", calls = [] }, reason = Chat.Stopped })
            , Test.test "parallel calls come in pieces (CLIProxyAPI)" <|
                \() ->
                    fold
                        [ """data: {"choices":[{"index":0,"delta":{"role":"assistant","tool_calls":[{"index":0,"id":"call_68","type":"function","function":{"name":"get_temperature","arguments":""}}]},"finish_reason":null}]}"""
                        , """data: {"choices":[{"index":0,"delta":{"tool_calls":[{"index":0,"function":{"arguments":"{\\"city\\": "}}]},"finish_reason":null}]}"""
                        , """data: {"choices":[{"index":0,"delta":{"tool_calls":[{"index":0,"function":{"arguments":"\\"Paris\\"}"}}]},"finish_reason":null}]}"""
                        , """data: {"choices":[{"index":0,"delta":{"role":"assistant","tool_calls":[{"index":1,"id":"call_18","type":"function","function":{"name":"get_temperature","arguments":""}}]},"finish_reason":null}]}"""
                        , """data: {"choices":[{"index":0,"delta":{"tool_calls":[{"index":1,"function":{"arguments":"{\\"city\\": \\"Rome\\"}"}}]},"finish_reason":null}]}"""
                        , finish "tool_calls"
                        ]
                        |> Expect.equal
                            (Chat.Finished
                                { message =
                                    { content = ""
                                    , thinking = ""
                                    , calls =
                                        [ { id = "call_68", name = "get_temperature", arguments = """{"city": "Paris"}""" }
                                        , { id = "call_18", name = "get_temperature", arguments = """{"city": "Rome"}""" }
                                        ]
                                    }
                                , reason = Chat.Called
                                }
                            )
            , Test.test "comments, event names and token counts change nothing" <|
                \() ->
                    fold (hello ++ [ ": keep-alive", "event: message", """data: {"choices":[],"usage":{"total_tokens":3}}""" ])
                        |> Expect.equal (Chat.Streaming { content = "Hi there.", thinking = "A greeting", calls = [] })
            , Test.test "a stream that ends early is incomplete, also after [DONE]" <|
                \() ->
                    fold (hello ++ [ "data: [DONE]" ])
                        |> Chat.end
                        |> Expect.equal (Chat.Failed { error = Client.Interrupted "the stream ended before the reply did", partial = { content = "Hi there.", thinking = "A greeting", calls = [] } })
            , Test.test "an error fails the stream, keeping what came before" <|
                \() ->
                    fold (hello ++ [ """data: {"error":{"message":"usage limit reached","type":"server_error"}}""", finish "stop" ])
                        |> Expect.equal (Chat.Failed { error = Client.Interrupted "usage limit reached", partial = { content = "Hi there.", thinking = "A greeting", calls = [] } })
            , Test.test "data that isn't a chunk is an error" <|
                \() ->
                    case fold [ """data: {"done":false}""" ] of
                        Chat.Failed { error } ->
                            case error of
                                Client.BadBody _ ->
                                    Expect.pass

                                _ ->
                                    Expect.fail "another error"

                        _ ->
                            Expect.fail "no error"
            , Test.test "lines after the end change nothing" <|
                \() ->
                    fold (hello ++ [ finish "length" ] ++ hello)
                        |> Expect.equal (Chat.Finished { message = { content = "Hi there.", thinking = "A greeting", calls = [] }, reason = Chat.Truncated })
            ]
        ]


encoded : Chat.Request -> String
encoded =
    Chat.encode >> Encode.encode 0


fold : List String -> Chat.Progress
fold =
    List.foldl Chat.step Chat.started


hello : List String
hello =
    [ """data: {"id":"resp_0a68","object":"chat.completion.chunk","created":1797348334,"model":"gpt-6-luna","choices":[{"index":0,"delta":{"role":"assistant","reasoning_content":"A greeting"},"finish_reason":null,"native_finish_reason":null}],"service_tier":"auto"}"""
    , """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":"Hi"},"finish_reason":null}]}"""
    , """data: {"choices":[{"index":0,"delta":{"role":"assistant","content":" there."},"finish_reason":null}]}"""
    ]


finish : String -> String
finish reason =
    "data: {\"choices\":[{\"index\":0,\"delta\":{},\"finish_reason\":\"" ++ reason ++ "\"}]}"
