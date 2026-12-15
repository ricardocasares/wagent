module Ollama.Client exposing (Config, Error(..), KeepAlive(..), Option(..), cloud, encodeKeepAlive, errorDecoder, expectBytes, expectJson, fromResponse, get, headers, local, options, post)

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
import Json.Encode as Encode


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


{-| How long the model stays loaded after a request (`keep_alive`; the server's
default, 5 minutes unless configured, when left out). `Seconds` is positive:
zero is `Unload`, a negative number `Forever`.
-}
type KeepAlive
    = Seconds Int
    | Forever
    | Unload


encodeKeepAlive : KeepAlive -> Encode.Value
encodeKeepAlive keepAlive =
    case keepAlive of
        Seconds seconds ->
            Encode.int seconds

        Forever ->
            Encode.int -1

        Unload ->
            Encode.int 0


{-| Runtime model options (the documented ones). Only those listed are sent;
the rest keep the model's defaults. `NumCtx` is the context length and
`NumPredict` the maximum number of tokens to generate.
-}
type Option
    = Seed Int
    | Temperature Float
    | TopK Int
    | TopP Float
    | MinP Float
    | Stop (List String)
    | NumCtx Int
    | NumPredict Int


{-| The `options` field of a request body: nothing when the list is empty.
-}
options : List Option -> List ( String, Encode.Value )
options list =
    if List.isEmpty list then
        []

    else
        [ ( "options", Encode.object (List.map encodeOption list) ) ]


encodeOption : Option -> ( String, Encode.Value )
encodeOption option =
    case option of
        Seed seed ->
            ( "seed", Encode.int seed )

        Temperature temperature ->
            ( "temperature", Encode.float temperature )

        TopK k ->
            ( "top_k", Encode.int k )

        TopP p ->
            ( "top_p", Encode.float p )

        MinP p ->
            ( "min_p", Encode.float p )

        Stop sequences ->
            ( "stop", Encode.list Encode.string sequences )

        NumCtx tokens ->
            ( "num_ctx", Encode.int tokens )

        NumPredict tokens ->
            ( "num_predict", Encode.int tokens )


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
