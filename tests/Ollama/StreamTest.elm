module Ollama.StreamTest exposing (suite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client
import Ollama.Stream as Stream
import Test


suite : Test.Test
suite =
    Test.describe "Ollama.Stream"
        [ Test.test "start sends the URL, headers and body" <|
            \() ->
                Stream.start identity
                    (Client.cloud "secret")
                    { id = "1", path = "/api/chat", body = Encode.object [ ( "model", Encode.string "qwen" ) ] }
                    |> Encode.encode 0
                    |> Expect.equal """{"tag":"Start","id":"1","url":"https://ollama.com/api/chat","headers":{"Authorization":"Bearer secret"},"body":{"model":"qwen"}}"""
        , Test.test "start to a local server sends no headers" <|
            \() ->
                Stream.start identity Client.local { id = "2", path = "/api/generate", body = Encode.null }
                    |> Encode.encode 0
                    |> Expect.equal """{"tag":"Start","id":"2","url":"http://localhost:11434/api/generate","headers":{},"body":null}"""
        , Test.test "abort hands back the id and controller" <|
            \() ->
                Stream.abort identity { id = "1", controller = Encode.object [ ( "opaque", Encode.bool True ) ] }
                    |> Encode.encode 0
                    |> Expect.equal """{"tag":"Abort","id":"1","controller":{"opaque":true}}"""
        , Test.test "decodes Started with its controller" <|
            \() ->
                case Decode.decodeString Stream.decoder """{"tag":"Started","id":"1","controller":{"opaque":true}}""" of
                    Ok (Stream.Started started) ->
                        Expect.equal ( started.id, Encode.encode 0 started.controller ) ( "1", """{"opaque":true}""" )

                    other ->
                        Expect.fail (Debug.toString other)
        , Test.test "decodes a Line as the raw string" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Line","id":"1","line":"{\\"done\\":false}"}"""
                    |> Expect.equal (Ok (Stream.Line { id = "1", line = """{"done":false}""" }))
        , Test.test "decodes Ended" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Ended","id":"1"}"""
                    |> Expect.equal (Ok (Stream.Ended { id = "1" }))
        , Test.test "decodes Aborted" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Aborted","id":"1"}"""
                    |> Expect.equal (Ok (Stream.Aborted { id = "1" }))
        , Test.test "a Failed with a JSON error body carries its message" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Failed","id":"1","status":404,"error":"{\\"error\\":\\"model 'nope' not found\\"}"}"""
                    |> Expect.equal (Ok (Stream.Failed { id = "1", error = Client.BadStatus { status = 404, message = "model 'nope' not found" } }))
        , Test.test "a Failed with a plain-text body carries the text" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Failed","id":"1","status":502,"error":"Bad Gateway"}"""
                    |> Expect.equal (Ok (Stream.Failed { id = "1", error = Client.BadStatus { status = 502, message = "Bad Gateway" } }))
        , Test.test "a Failed without a status is a network error" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Failed","id":"1","status":null,"error":"TypeError: fetch failed"}"""
                    |> Expect.equal (Ok (Stream.Failed { id = "1", error = Client.NetworkError }))
        , Test.test "rejects an unknown tag" <|
            \() ->
                Decode.decodeString Stream.decoder """{"tag":"Paused","id":"1"}"""
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        ]
