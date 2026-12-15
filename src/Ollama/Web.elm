module Ollama.Web exposing (Hit, Page, Search, encodeFetch, encodeSearch, fetch, fetchDecoder, search, searchDecoder)

{-| Web search and web fetch on ollama.com (`POST /api/web_search`,
`POST /api/web_fetch`). Both need an API key:

    Web.search (Client.cloud key) { query = "what is ollama?", max = 5 } GotHits

    Web.fetch (Client.cloud key) "https://ollama.com" GotPage

-}

import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client


{-| `max` caps the number of results (ollama.com's default is 5).
-}
type alias Search =
    { query : String
    , max : Int
    }


type alias Hit =
    { title : String
    , url : String
    , content : String
    }


type alias Page =
    { title : String
    , content : String
    , links : List String
    }


search : Client.Config -> Search -> (Result Client.Error (List Hit) -> msg) -> Cmd msg
search config request toMsg =
    Client.post config "/api/web_search" (Http.jsonBody (encodeSearch request)) (Client.expectJson toMsg searchDecoder)


{-| ollama.com takes 1 to 10 results, so `max` is clamped to that range: it is
an upper bound either way, and the list that comes back says how many there
were.
-}
encodeSearch : Search -> Encode.Value
encodeSearch request =
    Encode.object
        [ ( "query", Encode.string request.query )
        , ( "max_results", Encode.int (clamp 1 10 request.max) )
        ]


searchDecoder : Decode.Decoder (List Hit)
searchDecoder =
    Decode.field "results"
        (list
            (Decode.map3 Hit
                (Decode.field "title" Decode.string)
                (Decode.field "url" Decode.string)
                (Decode.field "content" Decode.string)
            )
        )


{-| `url` may leave out the scheme (`"ollama.com"`).
-}
fetch : Client.Config -> String -> (Result Client.Error Page -> msg) -> Cmd msg
fetch config url toMsg =
    Client.post config "/api/web_fetch" (Http.jsonBody (encodeFetch url)) (Client.expectJson toMsg fetchDecoder)


encodeFetch : String -> Encode.Value
encodeFetch url =
    Encode.object [ ( "url", Encode.string url ) ]


fetchDecoder : Decode.Decoder Page
fetchDecoder =
    Decode.map3 Page
        (Decode.field "title" Decode.string)
        (Decode.field "content" Decode.string)
        (Decode.field "links" (list Decode.string))


{-| A Go nil slice comes out as `null`: no items.
-}
list : Decode.Decoder a -> Decode.Decoder (List a)
list item =
    Decode.oneOf [ Decode.list item, Decode.null [] ]
