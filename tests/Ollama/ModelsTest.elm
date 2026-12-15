module Ollama.ModelsTest exposing (suite)

import Expect
import Json.Decode as Decode
import Ollama.Models as Models
import Test


suite : Test.Test
suite =
    Test.describe "Ollama.Models"
        [ Test.test "decodes a local server's list, with capabilities" <|
            \() ->
                Decode.decodeString Models.decoder
                    """{"models":[{"name":"qwen4:35b-a3b-nvfp4","model":"qwen4:35b-a3b-nvfp4","modified_at":"2026-12-04T15:49:45.024865682-03:00","size":35891786705,"digest":"3586b16b4539c00b95fe3314a68008c45077540e0b490edea14495a1c22dcfb0","details":{"parent_model":"","format":"safetensors","family":"","families":null,"parameter_size":"","quantization_level":"","runner":"mlx"},"capabilities":["completion","vision","tools","thinking"]}]}"""
                    |> Expect.equal
                        (Ok [ { name = "qwen4:35b-a3b-nvfp4", size = 35891786705, capabilities = [ Models.Completion, Models.Vision, Models.Tools, Models.Thinking ], remote = False } ])
        , Test.test "a model without capabilities has none listed" <|
            \() ->
                Decode.decodeString Models.decoder """{"models":[{"name":"embeddinggemma","size":621875417}]}"""
                    |> Expect.equal (Ok [ { name = "embeddinggemma", size = 621875417, capabilities = [], remote = False } ])
        , Test.test "a decision model reports decision" <|
            \() ->
                Decode.decodeString Models.decoder """{"models":[{"name":"clef:cloud","size":0,"capabilities":["decision","vision","audio","speech"]}]}"""
                    |> Result.map (List.map .capabilities)
                    |> Expect.equal (Ok [ [ Models.Decision, Models.Vision, Models.Audio, Models.Speech ] ])
        , Test.test "a cloud model is remote" <|
            \() ->
                Decode.decodeString Models.decoder """{"models":[{"name":"gpt-oss:120b-cloud","remote_model":"gpt-oss:120b","remote_host":"https://ollama.com:443","size":384,"capabilities":["completion","tools"]},{"name":"gemma4","size":1}]}"""
                    |> Result.map (List.map .remote)
                    |> Expect.equal (Ok [ True, False ])
        , Test.test "keeps unknown capabilities by name" <|
            \() ->
                Decode.decodeString Models.decoder """{"models":[{"name":"phonon","size":1,"capabilities":["juggling"]}]}"""
                    |> Result.map (List.map .capabilities)
                    |> Expect.equal (Ok [ [ Models.Other "juggling" ] ])
        ]
