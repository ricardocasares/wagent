module Ollama.SpeechTest exposing (suite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client
import Ollama.Speech as Speech
import Test


body : String -> Maybe String -> Speech.Format -> Result Speech.Problem String
body text voice format =
    Speech.input text
        |> Result.map
            (\input ->
                Speech.encode { model = "phonon", input = input, voice = voice, format = format }
                    |> Encode.encode 0
            )


suite : Test.Test
suite =
    Test.describe "Ollama.Speech"
        [ Test.test "encodes a request with a voice" <|
            \() ->
                body "Hello from Ollama." (Just "Zoey") Speech.Wav
                    |> Expect.equal (Ok """{"model":"phonon","input":"Hello from Ollama.","voice":"Zoey","response_format":"wav"}""")
        , Test.test "leaves the voice out for the default one" <|
            \() ->
                body "Hello" Nothing Speech.Pcm
                    |> Expect.equal (Ok """{"model":"phonon","input":"Hello","response_format":"pcm"}""")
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
                Decode.decodeString Client.errorDecoder """{"error":{"message":"model \\"phonon\\" not found, try pulling it first","type":"not_found_error","param":null,"code":null}}"""
                    |> Expect.equal (Ok "model \"phonon\" not found, try pulling it first")
        ]
