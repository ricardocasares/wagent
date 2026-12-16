module OpenAI.SpeechTest exposing (suite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Client as Client
import OpenAI.Speech as Speech
import Test


body : String -> String -> Speech.Format -> Result Speech.Problem String
body text voice format =
    Speech.input text
        |> Result.map
            (\input ->
                Speech.encode { model = "gpt-4o-mini-tts", input = input, voice = voice, format = format }
                    |> Encode.encode 0
            )


suite : Test.Test
suite =
    Test.describe "OpenAI.Speech"
        [ Test.test "encodes a request" <|
            \() ->
                body "Hello from OpenAI." "alloy" Speech.Wav
                    |> Expect.equal (Ok """{"model":"gpt-4o-mini-tts","input":"Hello from OpenAI.","voice":"alloy","response_format":"wav"}""")
        , Test.test "accepts 4,096 characters" <|
            \() ->
                Speech.input (String.repeat 4096 "a") |> Result.map (always ()) |> Expect.equal (Ok ())
        , Test.test "rejects 4,097 characters" <|
            \() ->
                Speech.input (String.repeat 4097 "a") |> Result.map (always ()) |> Expect.equal (Err Speech.TooLong)
        , Test.test "counts an emoji as one character" <|
            \() ->
                Speech.input (String.repeat 4096 "😀") |> Result.map (always ()) |> Expect.equal (Ok ())
        , Test.test "counts surrounding whitespace" <|
            \() ->
                Speech.input (String.repeat 4096 "a" ++ " ") |> Result.map (always ()) |> Expect.equal (Err Speech.TooLong)
        , Test.test "rejects blank input" <|
            \() ->
                Speech.input " \n " |> Result.map (always ()) |> Expect.equal (Err Speech.Blank)
        , Test.test "reads the error for a missing model" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":{"message":"model \\"gpt-4o-mini-tts\\" not found","type":"not_found_error","param":null,"code":null}}"""
                    |> Expect.equal (Ok "model \"gpt-4o-mini-tts\" not found")
        ]
