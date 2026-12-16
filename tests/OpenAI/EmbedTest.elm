module OpenAI.EmbedTest exposing (suite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Embed as Embed
import Test


suite : Test.Test
suite =
    Test.describe "OpenAI.Embed"
        [ Test.test "encodes one input" <|
            \() ->
                Embed.encode (Embed.request "text-embedding-3-small") (Embed.one "Why is the sky blue?")
                    |> Encode.encode 0
                    |> Expect.equal """{"model":"text-embedding-3-small","input":"Why is the sky blue?"}"""
        , Test.test "encodes many inputs, with dimensions" <|
            \() ->
                Embed.encode { model = "text-embedding-3-small", dimensions = Just 128 } (Embed.many [ "a", "b" ])
                    |> Encode.encode 0
                    |> Expect.equal """{"model":"text-embedding-3-small","input":["a","b"],"dimensions":128}"""
        , Test.test "one input gets one vector" <|
            \() ->
                Decode.decodeString (Embed.decoder (Embed.one "a"))
                    """{"object":"list","data":[{"object":"embedding","index":0,"embedding":[0.1,-0.2]}],"model":"text-embedding-3-small","usage":{"prompt_tokens":8,"total_tokens":8}}"""
                    |> Expect.equal (Ok { model = "text-embedding-3-small", embedding = [ 0.1, -0.2 ], tokens = 8 })
        , Test.test "many inputs get a vector each, in the inputs' order" <|
            \() ->
                Decode.decodeString (Embed.decoder (Embed.many [ "a", "b" ])) twoVectors
                    |> Result.map .embedding
                    |> Expect.equal (Ok [ [ 0.1, 0.2 ], [ 0.3, 0.4 ] ])
        , Test.test "a vector count that doesn't match the inputs is an error" <|
            \() ->
                Decode.decodeString (Embed.decoder (Embed.one "a")) twoVectors
                    |> Expect.err
        ]


twoVectors : String
twoVectors =
    """{"object":"list","data":[{"object":"embedding","index":1,"embedding":[0.3,0.4]},{"object":"embedding","index":0,"embedding":[0.1,0.2]}],"model":"text-embedding-3-small","usage":{"prompt_tokens":3,"total_tokens":3}}"""
