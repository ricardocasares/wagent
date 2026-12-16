module OpenAI.Client exposing (Config, Error(..), Option(..), badStatus, errorDecoder, expectBytes, expectJson, fromResponse, get, headers, options, post)

{-| Where an OpenAI-compatible server lives and how to talk HTTP to it. Endpoint
modules (`OpenAI.Chat`, `OpenAI.Embed`, …) build their bodies and decoders as
pure functions and send them through `post`. Paths include the `/v1` prefix.
-}

import Bytes
import Bytes.Decode
import Http
import Json.Decode as Decode
import Json.Encode as Encode


{-| `url` has no trailing slash, and is empty for the page's own origin. `key`
goes out as a bearer token.
-}
type alias Config =
    { url : String
    , key : Maybe String
    }


{-| Why a call failed. `BadStatus` carries the server's own `error` message
when the body has one, else the raw body. `Interrupted` is a stream that broke
off after a `200`: an `{"error": …}` line, or no `"done": true` line.
-}
type Error
    = BadUrl String
    | Timeout
    | NetworkError
    | BadStatus { status : Int, message : String }
    | BadBody String
    | Interrupted String


{-| Generation settings. Only those listed are sent; the rest keep the model's
defaults. `MaxTokens` counts the thinking too. Reasoning models may refuse
`Temperature` and `TopP`.
-}
type Option
    = Seed Int
    | Temperature Float
    | TopP Float
    | Stop (List String)
    | MaxTokens Int


{-| The request body's fields for these options.
-}
options : List Option -> List ( String, Encode.Value )
options =
    List.map
        (\option ->
            case option of
                Seed seed ->
                    ( "seed", Encode.int seed )

                Temperature temperature ->
                    ( "temperature", Encode.float temperature )

                TopP p ->
                    ( "top_p", Encode.float p )

                Stop sequences ->
                    ( "stop", Encode.list Encode.string sequences )

                MaxTokens tokens ->
                    ( "max_completion_tokens", Encode.int tokens )
        )


headers : Config -> List ( String, String )
headers config =
    case config.key of
        Just key ->
            [ ( "Authorization", "Bearer " ++ key ) ]

        Nothing ->
            []


post : Config -> String -> Http.Body -> Http.Expect msg -> Cmd msg
post config path body expect =
    request "POST" config path body expect


get : Config -> String -> Http.Expect msg -> Cmd msg
get config path expect =
    request "GET" config path Http.emptyBody expect


request : String -> Config -> String -> Http.Body -> Http.Expect msg -> Cmd msg
request method config path body expect =
    Http.request
        { method = method
        , headers = List.map (\( name, value ) -> Http.header name value) (headers config)
        , url = config.url ++ path
        , body = body
        , expect = expect
        , timeout = Nothing
        , tracker = Nothing
        }


expectJson : (Result Error a -> msg) -> Decode.Decoder a -> Http.Expect msg
expectJson toMsg decoder =
    Http.expectStringResponse toMsg (fromResponse decoder)


{-| What `expectJson` makes of a response (tests feed it simulated ones).
-}
fromResponse : Decode.Decoder a -> Http.Response String -> Result Error a
fromResponse decoder response =
    case response of
        Http.GoodStatus_ _ body ->
            Decode.decodeString decoder body
                |> Result.mapError (Decode.errorToString >> BadBody)

        Http.BadStatus_ metadata body ->
            Err (badStatus metadata.statusCode body)

        Http.BadUrl_ url ->
            Err (BadUrl url)

        Http.Timeout_ ->
            Err Timeout

        Http.NetworkError_ ->
            Err NetworkError


expectBytes : (Result Error Bytes.Bytes -> msg) -> Http.Expect msg
expectBytes toMsg =
    Http.expectBytesResponse toMsg
        (\response ->
            case response of
                Http.GoodStatus_ _ body ->
                    Ok body

                Http.BadStatus_ metadata body ->
                    Bytes.Decode.decode (Bytes.Decode.string (Bytes.width body)) body
                        |> Maybe.withDefault metadata.statusText
                        |> badStatus metadata.statusCode
                        |> Err

                Http.BadUrl_ url ->
                    Err (BadUrl url)

                Http.Timeout_ ->
                    Err Timeout

                Http.NetworkError_ ->
                    Err NetworkError
        )


{-| An error response, from its status and body.
-}
badStatus : Int -> String -> Error
badStatus status body =
    BadStatus
        { status = status
        , message = Decode.decodeString errorDecoder body |> Result.withDefault body
        }


{-| The message in an error body: `{"error": {"message": "…"}}`, also as an event
in the middle of a stream. Proxies may send a bare `{"error": "…"}`.
-}
errorDecoder : Decode.Decoder String
errorDecoder =
    Decode.field "error"
        (Decode.oneOf
            [ Decode.string
            , Decode.field "message" Decode.string
            ]
        )
