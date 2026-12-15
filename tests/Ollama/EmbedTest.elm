module Ollama.EmbedTest exposing (suite)

{-| Bodies and responses from <https://docs.ollama.com/api/embed>, plus what a
local Ollama 0.40.21 answered with a model that has no embedding support.
-}

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client
import Ollama.Embed as Embed
import Test


suite : Test.Test
suite =
    Test.describe "Ollama.Embed"
        [ Test.describe "encode"
            [ Test.test "one input" <|
                \() ->
                    Embed.encode (Embed.request "embeddinggemma") (Embed.one "Why is the sky blue?")
                        |> Encode.encode 0
                        |> Expect.equal """{"model":"embeddinggemma","input":"Why is the sky blue?","truncate":true}"""
            , Test.test "many inputs" <|
                \() ->
                    Embed.encode (Embed.request "embeddinggemma") (Embed.many [ "Why is the sky blue?", "Why is the grass green?" ])
                        |> Encode.encode 0
                        |> Expect.equal """{"model":"embeddinggemma","input":["Why is the sky blue?","Why is the grass green?"],"truncate":true}"""
            , Test.test "every setting" <|
                \() ->
                    Embed.encode
                        { model = "embeddinggemma"
                        , truncate = False
                        , dimensions = Just 128
                        , keepAlive = Just Client.Forever
                        , options = [ Client.NumCtx 2048 ]
                        }
                        (Embed.one "Generate embeddings for this text")
                        |> Encode.encode 0
                        |> Expect.equal """{"model":"embeddinggemma","input":"Generate embeddings for this text","truncate":false,"dimensions":128,"keep_alive":-1,"options":{"num_ctx":2048}}"""
            ]
        , Test.describe "decoder"
            [ Test.test "one input gets one vector" <|
                \() ->
                    Decode.decodeString (Embed.decoder (Embed.one "Generate embeddings for this text")) docResponse
                        |> Expect.equal
                            (Ok
                                { model = "embeddinggemma"
                                , embedding = [ 0.010071029, -0.0017594862, 0.05007221, 0.04692972, 0.054916814, 0.008599704, 0.105441414, -0.025878139, 0.12958129, 0.031952348 ]
                                , time = { total = 14143917, load = 1019500 }
                                , tokens = 8
                                }
                            )
            , Test.test "many inputs get a vector each, in order" <|
                \() ->
                    Decode.decodeString (Embed.decoder (Embed.many [ "a", "b" ]))
                        """{"model":"embeddinggemma","embeddings":[[0.1,0.2],[0.3,0.4]],"total_duration":1,"load_duration":2,"prompt_eval_count":3}"""
                        |> Result.map .embedding
                        |> Expect.equal (Ok [ [ 0.1, 0.2 ], [ 0.3, 0.4 ] ])
            , Test.test "no inputs: no vectors, and the server omits the zero counts" <|
                \() ->
                    Decode.decodeString (Embed.decoder (Embed.many [])) emptyResponse
                        |> Expect.equal (Ok { model = "qwen4:35b-a3b-nvfp4", embedding = [], time = { total = 0, load = 0 }, tokens = 0 })
            , Test.test "one empty text gets no vector, which is an error" <|
                \() ->
                    Decode.decodeString (Embed.decoder (Embed.one "")) emptyResponse
                        |> Expect.err
            , Test.test "a vector count that doesn't match the inputs is an error" <|
                \() ->
                    Decode.decodeString (Embed.decoder (Embed.many [ "a", "b" ])) docResponse
                        |> Expect.err
            , Test.test "a count of the wrong type is an error, not a zero" <|
                \() ->
                    Decode.decodeString (Embed.decoder (Embed.many []))
                        """{"model":"m","embeddings":[],"prompt_eval_count":"8"}"""
                        |> Expect.err
            , Test.test "a model without embeddings refuses with a native error body" <|
                \() ->
                    Decode.decodeString Client.errorDecoder """{"error":"input after truncation exceeds maximum context length"}"""
                        |> Expect.equal (Ok "input after truncation exceeds maximum context length")
            ]
        ]


docResponse : String
docResponse =
    """{"model":"embeddinggemma","embeddings":[[0.010071029,-0.0017594862,0.05007221,0.04692972,0.054916814,0.008599704,0.105441414,-0.025878139,0.12958129,0.031952348]],"total_duration":14143917,"load_duration":1019500,"prompt_eval_count":8}"""


{-| The local server's answer to `"input": ""` and to `"input": []`.
-}
emptyResponse : String
emptyResponse =
    """{"model":"qwen4:35b-a3b-nvfp4","embeddings":[]}"""
