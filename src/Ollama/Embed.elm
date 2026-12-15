module Ollama.Embed exposing (Input, Request, Response, decoder, encode, many, one, request, send)

{-| Embeddings: `POST /api/embed` turns text into L2-normalized vectors.

What you send decides what you get back: `one` text gives one vector, `many`
texts give one vector per text, in order.

    Embed.send Client.local (Embed.request "embeddinggemma") (Embed.one "Why is the sky blue?") GotEmbedding

    -- GotEmbedding (Ok response): response.embedding : List Float

-}

import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client


{-| `truncate` cuts inputs longer than the context window (the server's
default); `False` makes them an error instead. `dimensions` shortens the
vectors (for models that support it). `keepAlive` is how many seconds the
model stays loaded afterwards: 0 unloads it at once, a negative number keeps
it loaded. `options` are model options (`num_ctx`, …), sent as given.
-}
type alias Request =
    { model : String
    , truncate : Bool
    , dimensions : Maybe Int
    , keepAlive : Maybe Int
    , options : List ( String, Encode.Value )
    }


{-| The server's defaults for `model`.
-}
request : String -> Request
request model =
    { model = model
    , truncate = True
    , dimensions = Nothing
    , keepAlive = Nothing
    , options = []
    }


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


{-| `time` is in nanoseconds; `tokens` counts the input tokens processed.
-}
type alias Response a =
    { model : String
    , embedding : a
    , time : { total : Int, load : Int }
    , tokens : Int
    }


send : Client.Config -> Request -> Input a -> (Result Client.Error (Response a) -> msg) -> Cmd msg
send config settings input toMsg =
    Client.post config "/api/embed" (Http.jsonBody (encode settings input)) (Client.expectJson toMsg (decoder input))


encode : Request -> Input a -> Encode.Value
encode settings (Input input) =
    Encode.object
        ([ ( "model", Encode.string settings.model )
         , ( "input", input.value )
         , ( "truncate", Encode.bool settings.truncate )
         ]
            ++ List.filterMap identity
                [ Maybe.map (\dimensions -> ( "dimensions", Encode.int dimensions )) settings.dimensions
                , Maybe.map (\seconds -> ( "keep_alive", Encode.int seconds )) settings.keepAlive
                , if List.isEmpty settings.options then
                    Nothing

                  else
                    Just ( "options", Encode.object settings.options )
                ]
        )


{-| The server omits zero counts and durations (`omitempty`), e.g. when the
input was empty.
-}
decoder : Input a -> Decode.Decoder (Response a)
decoder (Input input) =
    Decode.map4 Response
        (Decode.field "model" Decode.string)
        (Decode.field "embeddings" (Decode.list (Decode.list Decode.float)) |> Decode.andThen input.embeddings)
        (Decode.map2 (\total load -> { total = total, load = load })
            (omitempty "total_duration")
            (omitempty "load_duration")
        )
        (omitempty "prompt_eval_count")


omitempty : String -> Decode.Decoder Int
omitempty name =
    Decode.maybe (Decode.field name Decode.value)
        |> Decode.andThen
            (\present ->
                case present of
                    Just _ ->
                        Decode.field name Decode.int

                    Nothing ->
                        Decode.succeed 0
            )
