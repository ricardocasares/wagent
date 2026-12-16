module OpenAI.ModelsTest exposing (suite)

import Expect
import Json.Decode as Decode
import OpenAI.Models as Models
import Test


suite : Test.Test
suite =
    Test.describe "OpenAI.Models"
        [ Test.test "decodes a server's list, the newest first" <|
            \() ->
                Decode.decodeString Models.decoder
                    """{"data":[{"created":1790035200,"id":"gpt-6-luna","object":"model","owned_by":"openai"},{"created":1797033600,"id":"gpt-6.3-astra","object":"model","owned_by":"openai"},{"created":1704067200,"id":"gpt-image-2","object":"model","owned_by":"openai"}],"object":"list"}"""
                    |> Expect.equal
                        (Ok
                            [ { name = "gpt-6.3-astra", kind = Models.Chat }
                            , { name = "gpt-6-luna", kind = Models.Chat }
                            , { name = "gpt-image-2", kind = Models.Other }
                            ]
                        )
        , Test.test "tells what a model is for by its name" <|
            \() ->
                [ "whisper-1", "gpt-4o-mini-transcribe", "gpt-4o-mini-tts", "tts-1", "text-embedding-3-small", "gpt-realtime" ]
                    |> List.map (\name -> Decode.decodeString Models.decoder ("{\"data\":[{\"created\":1,\"id\":\"" ++ name ++ "\"}]}") |> Result.map (List.map .kind))
                    |> Expect.equal (List.map (List.singleton >> Ok) [ Models.Transcription, Models.Transcription, Models.Speech, Models.Speech, Models.Other, Models.Other ])
        ]
