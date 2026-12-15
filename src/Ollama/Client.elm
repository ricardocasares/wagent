module Ollama.Client exposing (Config, Error(..), cloud, errorDecoder, expectBytes, expectJson, headers, local, post)

{-| Where an Ollama server lives and how to talk HTTP to it. Endpoint modules
(`Ollama.Chat`, `Ollama.Embed`, …) build their bodies and decoders as pure
functions and send them through `post`.

The native API is under `/api`, the OpenAI-compatible one under `/v1`: paths
passed to `post` include that prefix.

-}

import Bytes
import Bytes.Decode
import Http
import Json.Decode as Decode


{-| `url` has no trailing slash. `key` goes out as a bearer token: ollama.com
needs one, a local server does not.
-}
type alias Config =
    { url : String
    , key : Maybe String
    }


local : Config
local =
    { url = "http://localhost:11434", key = Nothing }


cloud : String -> Config
cloud key =
    { url = "https://ollama.com", key = Just key }


{-| Why a call failed. `BadStatus` carries the server's own `error` message
when the body has one, else the raw body.
-}
type Error
    = BadUrl String
    | Timeout
    | NetworkError
    | BadStatus { status : Int, message : String }
    | BadBody String


headers : Config -> List ( String, String )
headers config =
    case config.key of
        Just key ->
            [ ( "Authorization", "Bearer " ++ key ) ]

        Nothing ->
            []


post : Config -> String -> Http.Body -> Http.Expect msg -> Cmd msg
post config path body expect =
    Http.request
        { method = "POST"
        , headers = List.map (\( name, value ) -> Http.header name value) (headers config)
        , url = config.url ++ path
        , body = body
        , expect = expect
        , timeout = Nothing
        , tracker = Nothing
        }


expectJson : (Result Error a -> msg) -> Decode.Decoder a -> Http.Expect msg
expectJson toMsg decoder =
    Http.expectStringResponse toMsg
        (\response ->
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
        )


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


badStatus : Int -> String -> Error
badStatus status body =
    BadStatus
        { status = status
        , message = Decode.decodeString errorDecoder body |> Result.withDefault body
        }


{-| The message in an error body: native routes send `{"error": "…"}`, the
OpenAI-compatible ones `{"error": {"message": "…"}}`. Mid-stream errors arrive
as an NDJSON line of the first shape.
-}
errorDecoder : Decode.Decoder String
errorDecoder =
    Decode.field "error"
        (Decode.oneOf
            [ Decode.string
            , Decode.field "message" Decode.string
            ]
        )
