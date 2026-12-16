module OpenAI.AudioTest exposing (suite)

import Expect
import Hex
import Json.Decode as Decode
import OpenAI.Audio as Audio
import OpenAI.Client as Client
import Test


request : Audio.Request
request =
    { model = "gpt-4o-transcribe"
    , audio = Hex.toBytes "52494646"
    , language = Nothing
    , prompt = Nothing
    , temperature = Nothing
    }


suite : Test.Test
suite =
    Test.describe "OpenAI.Audio"
        [ Test.test "sends the model and asks for json" <|
            \() ->
                Audio.fields request
                    |> Expect.equal [ ( "model", "gpt-4o-transcribe" ), ( "response_format", "json" ) ]
        , Test.test "sends the optional fields when given" <|
            \() ->
                Audio.fields { request | language = Just "fr", prompt = Just "OpenAI, Elm", temperature = Just 0.2 }
                    |> Expect.equal
                        [ ( "model", "gpt-4o-transcribe" )
                        , ( "response_format", "json" )
                        , ( "language", "fr" )
                        , ( "prompt", "OpenAI, Elm" )
                        , ( "temperature", "0.2" )
                        ]
        , Test.test "reads the transcript" <|
            \() ->
                Decode.decodeString Audio.decoder """{"text":"Hello from OpenAI."}"""
                    |> Expect.equal (Ok "Hello from OpenAI.")
        , Test.test "reads the error for a missing model" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":{"message":"model \\"gpt-4o-transcribe\\" not found","type":"not_found_error","param":null,"code":null}}"""
                    |> Expect.equal (Ok "model \"gpt-4o-transcribe\" not found")
        ]
