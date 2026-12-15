module Ollama.AudioTest exposing (suite)

import Expect
import Hex
import Json.Decode as Decode
import Ollama.Audio as Audio
import Ollama.Client as Client
import Test


request : Audio.Request
request =
    { model = "gemma4:e2b"
    , audio = Hex.toBytes "52494646"
    , language = Nothing
    , prompt = Nothing
    , temperature = Nothing
    }


suite : Test.Test
suite =
    Test.describe "Ollama.Audio"
        [ Test.test "sends the model and asks for json" <|
            \() ->
                Audio.fields request
                    |> Expect.equal [ ( "model", "gemma4:e2b" ), ( "response_format", "json" ) ]
        , Test.test "sends the optional fields when given" <|
            \() ->
                Audio.fields { request | language = Just "fr", prompt = Just "Ollama, Elm", temperature = Just 0.2 }
                    |> Expect.equal
                        [ ( "model", "gemma4:e2b" )
                        , ( "response_format", "json" )
                        , ( "language", "fr" )
                        , ( "prompt", "Ollama, Elm" )
                        , ( "temperature", "0.2" )
                        ]
        , Test.test "reads the transcript" <|
            \() ->
                Decode.decodeString Audio.decoder """{"text":"Hello from Ollama."}"""
                    |> Expect.equal (Ok "Hello from Ollama.")
        , Test.test "reads the error for a missing model" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":{"message":"model \\"gemma4:e2b\\" not found, try pulling it first","type":"not_found_error","param":null,"code":null}}"""
                    |> Expect.equal (Ok "model \"gemma4:e2b\" not found, try pulling it first")
        ]
