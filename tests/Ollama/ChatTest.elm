module Ollama.ChatTest exposing (suite)

import Base64
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Chat as Chat
import Ollama.Client as Client
import Test


suite : Test.Test
suite =
    Test.describe "Ollama.Chat"
        [ Test.describe "encode"
            [ Test.test "a bare request sends only the model and messages" <|
                \() ->
                    Chat.request "gemma4" [ Chat.User { content = "why is the sky blue?", images = [] } ]
                        |> Chat.encode
                        |> Encode.encode 0
                        |> Expect.equal """{"model":"gemma4","messages":[{"role":"user","content":"why is the sky blue?"}]}"""
            , Test.test "every field, with a tool round trip and an image" <|
                \() ->
                    Chat.encode full
                        |> Encode.encode 0
                        |> Expect.equal fullJson
            , Test.test "format json, think on" <|
                \() ->
                    let
                        bare =
                            Chat.request "gpt-oss" [ Chat.User { content = "Tell me about Canada in one line", images = [] } ]
                    in
                    { bare | format = Just Chat.Json, think = Just Chat.On }
                        |> Chat.encode
                        |> Encode.encode 0
                        |> Expect.equal """{"model":"gpt-oss","messages":[{"role":"user","content":"Tell me about Canada in one line"}],"format":"json","think":true}"""
            , Test.test "think off" <|
                \() ->
                    let
                        bare =
                            Chat.request "qwen3" []
                    in
                    { bare | think = Just Chat.Off }
                        |> Chat.encode
                        |> Encode.encode 0
                        |> Expect.equal """{"model":"qwen3","messages":[],"think":false}"""
            ]
        , Test.describe "decoder"
            [ Test.test "the documented response" <|
                \() ->
                    Decode.decodeString Chat.decoder """{"model":"gemma4","created_at":"2025-10-17T23:14:07.414671Z","message":{"role":"assistant","content":"Hello! How can I help you today?"},"done":true,"done_reason":"stop","total_duration":174560334,"load_duration":101397084,"prompt_eval_count":11,"prompt_eval_duration":13074791,"eval_count":18,"eval_duration":52479709}"""
                        |> Result.map summary
                        |> Expect.equal
                            (Ok
                                { content = "Hello! How can I help you today?"
                                , thinking = ""
                                , calls = []
                                , reason = Chat.Stopped
                                , metrics =
                                    { total = 174560334
                                    , load = 101397084
                                    , prompt = { count = 11, cached = 0, duration = 13074791 }
                                    , eval = { count = 18, duration = 52479709 }
                                    }
                                }
                            )
            , Test.test "thinking and parallel tool calls (qwen4)" <|
                \() ->
                    Decode.decodeString Chat.decoder """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:04:00.364674Z","message":{"role":"assistant","content":"","thinking":"The user is asking for the temperatures of two cities. Both are independent calls.","tool_calls":[{"id":"call_l6opks48","function":{"index":0,"name":"get_temperature","arguments":{"city":"New York"}}},{"id":"call_nzxz2jv7","function":{"index":1,"name":"get_temperature","arguments":{"city":"London"}}}]},"done":true,"done_reason":"stop","total_duration":3155364458,"load_duration":682125,"prompt_eval_count":193,"prompt_eval_cached_count":188,"prompt_eval_duration":88529583,"eval_count":68,"eval_duration":3064417750}"""
                        |> Result.map summary
                        |> Expect.equal
                            (Ok
                                { content = ""
                                , thinking = "The user is asking for the temperatures of two cities. Both are independent calls."
                                , calls = [ ( "get_temperature", """{"city":"New York"}""" ), ( "get_temperature", """{"city":"London"}""" ) ]
                                , reason = Chat.Stopped
                                , metrics =
                                    { total = 3155364458
                                    , load = 682125
                                    , prompt = { count = 193, cached = 188, duration = 88529583 }
                                    , eval = { count = 68, duration = 3064417750 }
                                    }
                                }
                            )
            , Test.test "structured output against a schema (qwen4)" <|
                \() ->
                    Decode.decodeString Chat.decoder """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:04:27.604972Z","message":{"role":"assistant","content":"{\\"capital\\": \\"Paris\\"}"},"done":true,"done_reason":"stop","total_duration":597409625,"load_duration":2274167,"prompt_eval_count":34,"prompt_eval_cached_count":8,"prompt_eval_duration":326721333,"eval_count":6,"eval_duration":267100875}"""
                        |> Result.map (.message >> .content)
                        |> Expect.equal (Ok """{"capital": "Paris"}""")
            ]
        , Test.describe "chunk"
            [ Test.test "a thinking delta" <|
                \() ->
                    Chat.chunk thinking1
                        |> chunkSummary
                        |> Expect.equal "delta content= thinking=The calls="
            , Test.test "a content delta" <|
                \() ->
                    Chat.chunk content1
                        |> chunkSummary
                        |> Expect.equal "delta content=Hi thinking= calls="
            , Test.test "a tool call delta" <|
                \() ->
                    Chat.chunk call1
                        |> chunkSummary
                        |> Expect.equal """delta content= thinking= calls=get_temperature {"city":"New York"}"""
            , Test.test "the done line, cut short by num_predict" <|
                \() ->
                    case Chat.chunk """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:04:36.767059Z","message":{"role":"assistant","content":""},"done":true,"done_reason":"length","total_duration":391776416,"load_duration":1885458,"prompt_eval_count":39,"prompt_eval_cached_count":15,"prompt_eval_duration":291064375,"eval_count":3,"eval_duration":96563542}""" of
                        Chat.Done reply ->
                            Expect.equal ( reply.reason, reply.metrics.eval.count ) ( Chat.Truncated, 3 )

                        other ->
                            Expect.fail (chunkSummary other)
            , Test.test "an error line" <|
                \() ->
                    Chat.chunk """{"error":"the model failed to generate a response"}"""
                        |> chunkSummary
                        |> Expect.equal "error Interrupted the model failed to generate a response"
            , Test.test "a line that isn't a chunk" <|
                \() ->
                    case Chat.chunk """{"done":false}""" of
                        Chat.Error (Client.BadBody _) ->
                            Expect.pass

                        other ->
                            Expect.fail (chunkSummary other)
            ]
        , Test.describe "step"
            [ Test.test "thinking, then content, then done" <|
                \() ->
                    List.foldl Chat.step Chat.started thinkingStream
                        |> Chat.end
                        |> progressSummary
                        |> Expect.equal "finished content=Hi there. thinking=The user wants a greeting calls= reason=Stopped"
            , Test.test "tool calls accumulate across lines" <|
                \() ->
                    List.foldl Chat.step Chat.started toolStream
                        |> Chat.end
                        |> progressSummary
                        |> Expect.equal """finished content= thinking=The user asks calls=get_temperature {"city":"New York"},get_temperature {"city":"London"} reason=Stopped"""
            , Test.test "the partial reply so far, while streaming" <|
                \() ->
                    List.foldl Chat.step Chat.started (List.take 4 thinkingStream)
                        |> progressSummary
                        |> Expect.equal "streaming content=Hi thinking=The user wants a greeting calls="
            , Test.test "an end without done is incomplete" <|
                \() ->
                    List.foldl Chat.step Chat.started (List.take 4 thinkingStream)
                        |> Chat.end
                        |> progressSummary
                        |> Expect.equal "failed Interrupted content=Hi thinking=The user wants a greeting"
            , Test.test "an error line fails the stream, keeping what came before" <|
                \() ->
                    List.foldl Chat.step Chat.started [ thinking1, """{"error":"the model failed to generate a response"}""", content1 ]
                        |> Chat.end
                        |> progressSummary
                        |> Expect.equal "failed Interrupted content= thinking=The"
            , Test.test "lines after done change nothing" <|
                \() ->
                    List.foldl Chat.step Chat.started (thinkingStream ++ [ content1 ])
                        |> progressSummary
                        |> Expect.equal "finished content=Hi there. thinking=The user wants a greeting calls= reason=Stopped"
            ]
        ]



-- VECTORS


{-| An 8×8 red PNG.
-}
red : String
red =
    "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEklEQVR4nGP4z8CAFWEXHbQSACj/P8Fu7N9hAAAAAElFTkSuQmCC"


full : Chat.Request
full =
    { model = "qwen4:35b-a3b-nvfp4"
    , messages =
        [ Chat.System "Answer briefly."
        , Chat.User { content = "What color is this image, and how warm is it in New York?", images = [ Base64.toBytesUnsafe red ] }
        , Chat.Assistant
            { content = ""
            , thinking = "I need the temperature."
            , calls = [ { name = "get_temperature", arguments = Encode.object [ ( "city", Encode.string "New York" ) ] } ]
            }
        , Chat.ToolResult { name = "get_temperature", content = "22°C", images = [] }
        ]
    , tools =
        [ { name = "get_temperature"
          , description = "Get the current temperature for a city"
          , parameters =
                Encode.object
                    [ ( "type", Encode.string "object" )
                    , ( "required", Encode.list Encode.string [ "city" ] )
                    , ( "properties", Encode.object [ ( "city", Encode.object [ ( "type", Encode.string "string" ), ( "description", Encode.string "The name of the city" ) ] ) ] )
                    ]
          }
        ]
    , format =
        Just
            (Chat.Schema
                (Encode.object
                    [ ( "type", Encode.string "object" )
                    , ( "properties", Encode.object [ ( "color", Encode.object [ ( "type", Encode.string "string" ) ] ), ( "temperature", Encode.object [ ( "type", Encode.string "string" ) ] ) ] )
                    , ( "required", Encode.list Encode.string [ "color", "temperature" ] )
                    ]
                )
            )
    , options = [ Client.Seed 42, Client.Temperature 0, Client.TopK 20, Client.TopP 0.95, Client.MinP 0.05, Client.Stop [ "END" ], Client.NumCtx 4096, Client.NumPredict 200 ]
    , think = Just (Chat.Level "low")
    , keepAlive = Just (Client.Seconds 300)
    }


fullJson : String
fullJson =
    """{"model":"qwen4:35b-a3b-nvfp4","messages":[{"role":"system","content":"Answer briefly."},{"role":"user","content":"What color is this image, and how warm is it in New York?","images":["iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEklEQVR4nGP4z8CAFWEXHbQSACj/P8Fu7N9hAAAAAElFTkSuQmCC"]},{"role":"assistant","content":"","thinking":"I need the temperature.","tool_calls":[{"type":"function","function":{"index":0,"name":"get_temperature","arguments":{"city":"New York"}}}]},{"role":"tool","tool_name":"get_temperature","content":"22°C"}],"tools":[{"type":"function","function":{"name":"get_temperature","description":"Get the current temperature for a city","parameters":{"type":"object","required":["city"],"properties":{"city":{"type":"string","description":"The name of the city"}}}}}],"format":{"type":"object","properties":{"color":{"type":"string"},"temperature":{"type":"string"}},"required":["color","temperature"]},"options":{"seed":42,"temperature":0,"top_k":20,"top_p":0.95,"min_p":0.05,"stop":["END"],"num_ctx":4096,"num_predict":200},"think":"low","keep_alive":300}"""


thinking1 : String
thinking1 =
    """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:29.487691Z","message":{"role":"assistant","content":"","thinking":"The"},"done":false}"""


content1 : String
content1 =
    """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:30.80511Z","message":{"role":"assistant","content":"Hi"},"done":false}"""


call1 : String
call1 =
    """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:55.73971Z","message":{"role":"assistant","content":"","tool_calls":[{"id":"call_uh5h1srs","function":{"index":0,"name":"get_temperature","arguments":{"city":"New York"}}}]},"done":false}"""


{-| `think: "low"`, trimmed to a few thinking lines.
-}
thinkingStream : List String
thinkingStream =
    [ thinking1
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:29.514707Z","message":{"role":"assistant","content":"","thinking":" user"},"done":false}"""
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:29.541261Z","message":{"role":"assistant","content":"","thinking":" wants a greeting"},"done":false}"""
    , content1
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:30.840715Z","message":{"role":"assistant","content":" there"},"done":false}"""
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:30.890518Z","message":{"role":"assistant","content":"."},"done":false}"""
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:30.951994Z","message":{"role":"assistant","content":""},"done":true,"done_reason":"stop","total_duration":1875020583,"load_duration":1526583,"prompt_eval_count":28,"prompt_eval_cached_count":0,"prompt_eval_duration":278765750,"eval_count":43,"eval_duration":1593296500}"""
    ]


{-| Two parallel calls, each on its own line, trimmed to a few thinking lines.
-}
toolStream : List String
toolStream =
    [ """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:53.309751Z","message":{"role":"assistant","content":"","thinking":"The"},"done":false}"""
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:53.365514Z","message":{"role":"assistant","content":"","thinking":" user"},"done":false}"""
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:53.436489Z","message":{"role":"assistant","content":"","thinking":" asks"},"done":false}"""
    , call1
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:56.938616Z","message":{"role":"assistant","content":"","tool_calls":[{"id":"call_jml4we3u","function":{"index":1,"name":"get_temperature","arguments":{"city":"London"}}}]},"done":false}"""
    , """{"model":"qwen4:35b-a3b-nvfp4","created_at":"2026-12-15T01:03:57.036409Z","message":{"role":"assistant","content":""},"done":true,"done_reason":"stop","total_duration":11313826542,"load_duration":1089917,"prompt_eval_count":193,"prompt_eval_cached_count":0,"prompt_eval_duration":7108677958,"eval_count":67,"eval_duration":4078182500}"""
    ]



-- SUMMARIES (tool call arguments are JSON values: compare them encoded)


summary :
    Chat.Reply
    ->
        { content : String
        , thinking : String
        , calls : List ( String, String )
        , reason : Chat.Reason
        , metrics : Chat.Metrics
        }
summary reply =
    { content = reply.message.content
    , thinking = reply.message.thinking
    , calls = List.map (\call -> ( call.name, Encode.encode 0 call.arguments )) reply.message.calls
    , reason = reply.reason
    , metrics = reply.metrics
    }


answerSummary : Chat.Answer -> String
answerSummary answer =
    "content="
        ++ answer.content
        ++ " thinking="
        ++ answer.thinking
        ++ " calls="
        ++ String.join "," (List.map (\call -> call.name ++ " " ++ Encode.encode 0 call.arguments) answer.calls)


chunkSummary : Chat.Chunk -> String
chunkSummary chunk =
    case chunk of
        Chat.Delta answer ->
            "delta " ++ answerSummary answer

        Chat.Done reply ->
            "done " ++ answerSummary reply.message

        Chat.Error (Client.Interrupted message) ->
            "error Interrupted " ++ message

        Chat.Error _ ->
            "error"


progressSummary : Chat.Progress -> String
progressSummary progress =
    case progress of
        Chat.Streaming partial ->
            "streaming " ++ answerSummary partial

        Chat.Finished reply ->
            "finished "
                ++ answerSummary reply.message
                ++ " reason="
                ++ (case reply.reason of
                        Chat.Stopped ->
                            "Stopped"

                        Chat.Truncated ->
                            "Truncated"

                        Chat.Other other ->
                            other
                   )

        Chat.Failed failed ->
            "failed "
                ++ (case failed.error of
                        Client.BadStatus _ ->
                            "BadStatus"

                        Client.BadBody _ ->
                            "BadBody"

                        Client.Interrupted _ ->
                            "Interrupted"

                        _ ->
                            "other"
                   )
                ++ " content="
                ++ failed.partial.content
                ++ " thinking="
                ++ failed.partial.thinking
