module Ollama.ClientTest exposing (suite)

import Expect
import Json.Decode as Decode
import Ollama.Client as Client
import Test


suite : Test.Test
suite =
    Test.describe "Ollama.Client"
        [ Test.test "reads a native error body" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":"the model failed to generate a response"}"""
                    |> Expect.equal (Ok "the model failed to generate a response")
        , Test.test "reads an OpenAI-compatible error body" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":{"message":"model not found","type":"api_error"}}"""
                    |> Expect.equal (Ok "model not found")
        , Test.test "sends the key as a bearer token" <|
            \() ->
                Client.headers (Client.cloud "secret")
                    |> Expect.equal [ ( "Authorization", "Bearer secret" ) ]
        , Test.test "a local server needs no headers" <|
            \() ->
                Client.headers Client.local |> Expect.equal []
        ]
