module OpenAI.Embed exposing (Input, Request, Response, decoder, encode, many, one, request, send)

{-| Embeddings: `POST /v1/embeddings` turns text into vectors.

What you send decides what you get back: `one` text gives one vector, `many`
texts give one vector per text, in order.

    Embed.send config (Embed.request "text-embedding-3-small") (Embed.one "Why is the sky blue?") GotEmbedding

    -- GotEmbedding (Ok response): response.embedding : List Float

-}

import Http
import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Client as Client


{-| `dimensions` shortens the vectors (for models that support it).
-}
type alias Request =
    { model : String
    , dimensions : Maybe Int
    }


{-| The server's defaults for `model`.
-}
request : String -> Request
request model =
    { model = model, dimensions = Nothing }


{-| The text to embed, typed by what comes back: a vector (`one`) or a list
of them (`many`).
-}
type Input a
    = Input
        { value : Encode.Value
        , embeddings : List (List Float) -> Decode.Decoder a
        }


one : String -> Input (List Float)
one text =
    Input
        { value = Encode.string text
        , embeddings =
            \vectors ->
                case vectors of
                    [ vector ] ->
                        Decode.succeed vector

                    _ ->
                        Decode.fail ("expected 1 embedding, got " ++ String.fromInt (List.length vectors))
        }


many : List String -> Input (List (List Float))
many texts =
    Input
        { value = Encode.list Encode.string texts
        , embeddings =
            \vectors ->
                if List.length vectors == List.length texts then
                    Decode.succeed vectors

                else
                    Decode.fail
                        ("expected "
                            ++ String.fromInt (List.length texts)
                            ++ " embeddings, got "
                            ++ String.fromInt (List.length vectors)
                        )
        }


{-| `tokens` counts the input tokens processed.
-}
type alias Response a =
    { model : String
    , embedding : a
    , tokens : Int
    }


send : Client.Config -> Request -> Input a -> (Result Client.Error (Response a) -> msg) -> Cmd msg
send config settings input toMsg =
    Client.post config "/v1/embeddings" (Http.jsonBody (encode settings input)) (Client.expectJson toMsg (decoder input))


encode : Request -> Input a -> Encode.Value
encode settings (Input input) =
    Encode.object
        (( "model", Encode.string settings.model )
            :: ( "input", input.value )
            :: (case settings.dimensions of
                    Just dimensions ->
                        [ ( "dimensions", Encode.int dimensions ) ]

                    Nothing ->
                        []
               )
        )


{-| Each vector says which input it is for.
-}
decoder : Input a -> Decode.Decoder (Response a)
decoder (Input input) =
    Decode.map3 Response
        (Decode.field "model" Decode.string)
        (Decode.field "data"
            (Decode.list
                (Decode.map2 Tuple.pair
                    (Decode.field "index" Decode.int)
                    (Decode.field "embedding" (Decode.list Decode.float))
                )
            )
            |> Decode.andThen (List.sortBy Tuple.first >> List.map Tuple.second >> input.embeddings)
        )
        (Decode.at [ "usage", "prompt_tokens" ] Decode.int)
