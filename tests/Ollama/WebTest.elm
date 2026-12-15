module Ollama.WebTest exposing (suite)

{-| Bodies and responses from <https://docs.ollama.com/capabilities/web-search>.
-}

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client
import Ollama.Web as Web
import Test


suite : Test.Test
suite =
    Test.describe "Ollama.Web"
        [ Test.describe "search"
            [ Test.test "encodes the query and the result cap" <|
                \() ->
                    Web.encodeSearch { query = "what is ollama?", max = 5 }
                        |> Encode.encode 0
                        |> Expect.equal """{"query":"what is ollama?","max_results":5}"""
            , Test.test "clamps the result cap to 1–10" <|
                \() ->
                    [ 0, -3, 1, 10, 11, 100 ]
                        |> List.map (\cap -> Web.encodeSearch { query = "q", max = cap } |> Decode.decodeValue (Decode.field "max_results" Decode.int))
                        |> Expect.equal [ Ok 1, Ok 1, Ok 1, Ok 10, Ok 10, Ok 10 ]
            , Test.test "decodes the results" <|
                \() ->
                    Decode.decodeString Web.searchDecoder searchResponse
                        |> Expect.equal
                            (Ok
                                [ { title = "Ollama", url = "https://ollama.com/", content = "Cloud models are now available..." }
                                , { title = "What is Ollama? Introduction to the AI model management tool", url = "https://www.hostinger.com/tutorials/what-is-ollama", content = "Ariffud M. 6min Read..." }
                                , { title = "Ollama Explained: Transforming AI Accessibility and Language ...", url = "https://www.geeksforgeeks.org/artificial-intelligence/ollama-explained-transforming-ai-accessibility-and-language-processing/", content = "Data Science Data Science Projects Data Analysis..." }
                                ]
                            )
            , Test.test "null results are no results" <|
                \() ->
                    Decode.decodeString Web.searchDecoder """{"results":null}"""
                        |> Expect.equal (Ok [])
            ]
        , Test.describe "fetch"
            [ Test.test "encodes the url" <|
                \() ->
                    Web.encodeFetch "ollama.com"
                        |> Encode.encode 0
                        |> Expect.equal """{"url":"ollama.com"}"""
            , Test.test "decodes the page" <|
                \() ->
                    Decode.decodeString Web.fetchDecoder fetchResponse
                        |> Expect.equal
                            (Ok
                                { title = "Ollama"
                                , content = "[Cloud models](https://ollama.com/blog/cloud-models) are now available in Ollama..."
                                , links = [ "https://ollama.com/", "https://ollama.com/models", "https://github.com/ollama/ollama" ]
                                }
                            )
            , Test.test "null links are no links" <|
                \() ->
                    Decode.decodeString Web.fetchDecoder """{"title":"t","content":"c","links":null}"""
                        |> Result.map .links
                        |> Expect.equal (Ok [])
            ]
        , Test.test "reads the error body sent without usage credits" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":"Add usage credits to use web search, or subscribe and save up to 66%: https://ollama.com/plans (ref: 8091b7e0-2cbe-422f-9469-d1bf4f4e6665)"}"""
                    |> Expect.equal (Ok "Add usage credits to use web search, or subscribe and save up to 66%: https://ollama.com/plans (ref: 8091b7e0-2cbe-422f-9469-d1bf4f4e6665)")
        ]


searchResponse : String
searchResponse =
    """{
  "results": [
    {
      "title": "Ollama",
      "url": "https://ollama.com/",
      "content": "Cloud models are now available..."
    },
    {
      "title": "What is Ollama? Introduction to the AI model management tool",
      "url": "https://www.hostinger.com/tutorials/what-is-ollama",
      "content": "Ariffud M. 6min Read..."
    },
    {
      "title": "Ollama Explained: Transforming AI Accessibility and Language ...",
      "url": "https://www.geeksforgeeks.org/artificial-intelligence/ollama-explained-transforming-ai-accessibility-and-language-processing/",
      "content": "Data Science Data Science Projects Data Analysis..."
    }
  ]
}"""


{-| The JavaScript SDK's output (the cURL example's response is cut short).
-}
fetchResponse : String
fetchResponse =
    """{
  "title": "Ollama",
  "content": "[Cloud models](https://ollama.com/blog/cloud-models) are now available in Ollama...",
  "links": [
    "https://ollama.com/",
    "https://ollama.com/models",
    "https://github.com/ollama/ollama"
  ]
}"""
