module Codex exposing
    ( Request, Code, Grant, Session
    , askCode, poll, exchange, refresh
    , verification, expiring, encode, decode
    )

{-| Signing in to ChatGPT the way the Codex CLI does on a device without a
browser: OpenAI gives a code, the user enters it at `verification`, and the
app polls until they have. Requests go through the dev server's proxy
(`/openai/auth`, in `vite.config.ts`).

@docs Request, Code, Grant, Session
@docs askCode, poll, exchange, refresh
@docs verification, expiring, encode, decode

-}

import Base64
import Bytes
import Bytes.Decode
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Time
import Url


{-| A POST to OpenAI and what its response means.
-}
type alias Request a =
    { url : String
    , mime : String
    , body : String
    , expect : Http.Response String -> Result String a
    }


{-| The code the user enters, and how often to ask whether they did, in
seconds. `id` is OpenAI's, for polling.
-}
type alias Code =
    { id : String, user : String, interval : Float }


{-| What OpenAI hands over once the user entered the code, to trade for tokens.
-}
type alias Grant =
    { code : String, verifier : String }


{-| What the model's requests go with. `account` and `expires` come from the
access token.
-}
type alias Session =
    { access : String
    , refresh : String
    , account : String
    , expires : Time.Posix
    }


{-| The Codex CLI's.
-}
client : String
client =
    "app_EMoamEEZ73f0CkXaXp7hrann"


issuer : String
issuer =
    "https://auth.openai.com"


{-| Where the user enters the code.
-}
verification : String
verification =
    issuer ++ "/codex/device"


askCode : Request Code
askCode =
    { url = "/openai/auth/api/accounts/deviceauth/usercode"
    , mime = "application/json"
    , body = Encode.encode 0 (Encode.object [ ( "client_id", Encode.string client ) ])
    , expect =
        expectJson
            (Decode.map3 Code
                (Decode.field "device_auth_id" Decode.string)
                (Decode.field "user_code" Decode.string)
                (Decode.field "interval" (Decode.string |> Decode.andThen (String.toFloat >> Maybe.map Decode.succeed >> Maybe.withDefault (Decode.fail "not a number"))))
            )
    }


{-| `Nothing` while the user has yet to enter the code.
-}
poll : Code -> Request (Maybe Grant)
poll code =
    { url = "/openai/auth/api/accounts/deviceauth/token"
    , mime = "application/json"
    , body = Encode.encode 0 (Encode.object [ ( "device_auth_id", Encode.string code.id ), ( "user_code", Encode.string code.user ) ])
    , expect =
        \response ->
            case response of
                Http.BadStatus_ { statusCode } _ ->
                    if statusCode == 403 || statusCode == 404 then
                        Ok Nothing

                    else
                        expectJson grant response |> Result.map Just

                _ ->
                    expectJson grant response |> Result.map Just
    }


grant : Decode.Decoder Grant
grant =
    Decode.map2 Grant
        (Decode.field "authorization_code" Decode.string)
        (Decode.field "code_verifier" Decode.string)


exchange : Grant -> Request Session
exchange { code, verifier } =
    { url = "/openai/auth/oauth/token"
    , mime = "application/x-www-form-urlencoded"
    , body =
        [ ( "grant_type", "authorization_code" )
        , ( "code", code )
        , ( "redirect_uri", issuer ++ "/deviceauth/callback" )
        , ( "client_id", client )
        , ( "code_verifier", verifier )
        ]
            |> List.map (\( key, value ) -> key ++ "=" ++ Url.percentEncode value)
            |> String.join "&"
    , expect = expectJson tokens
    }


{-| A new session for the refresh token, which only works once: the old
session's is spent.
-}
refresh : String -> Request Session
refresh token =
    { url = "/openai/auth/oauth/token"
    , mime = "application/json"
    , body =
        Encode.encode 0
            (Encode.object
                [ ( "grant_type", Encode.string "refresh_token" )
                , ( "client_id", Encode.string client )
                , ( "refresh_token", Encode.string token )
                ]
            )
    , expect = expectJson tokens
    }


tokens : Decode.Decoder Session
tokens =
    Decode.map2 Tuple.pair
        (Decode.field "access_token" Decode.string)
        (Decode.field "refresh_token" Decode.string)
        |> Decode.andThen (\( access, token ) -> session access token)


{-| The access token is a JWT: its payload says whose it is and until when.
-}
session : String -> String -> Decode.Decoder Session
session access token =
    let
        claims =
            Decode.map2 (Session access token)
                (Decode.at [ "https://api.openai.com/auth", "chatgpt_account_id" ] Decode.string)
                (Decode.field "exp" (Decode.map (\seconds -> Time.millisToPosix (seconds * 1000)) Decode.int))
    in
    case String.split "." access of
        [ _, payload, _ ] ->
            case
                Base64.toBytes (String.replace "-" "+" (String.replace "_" "/" payload))
                    |> Maybe.andThen (\bytes -> Bytes.Decode.decode (Bytes.Decode.string (Bytes.width bytes)) bytes)
            of
                Just json ->
                    case Decode.decodeString claims json of
                        Ok decoded ->
                            Decode.succeed decoded

                        Err error ->
                            Decode.fail ("the access token's claims: " ++ Decode.errorToString error)

                Nothing ->
                    Decode.fail "the access token's payload isn't base64"

        _ ->
            Decode.fail "the access token isn't a JWT"


{-| Whether the session ends within a day: time to refresh it.
-}
expiring : Time.Posix -> Session -> Bool
expiring now { expires } =
    Time.posixToMillis now + 24 * 60 * 60 * 1000 >= Time.posixToMillis expires


{-| For local storage: the tokens, as the rest comes from them.
-}
encode : Session -> String
encode stored =
    Encode.encode 0 (Encode.object [ ( "access", Encode.string stored.access ), ( "refresh", Encode.string stored.refresh ) ])


decode : String -> Result String Session
decode stored =
    Decode.decodeString
        (Decode.map2 Tuple.pair (Decode.field "access" Decode.string) (Decode.field "refresh" Decode.string)
            |> Decode.andThen (\( access, token ) -> session access token)
        )
        stored
        |> Result.mapError Decode.errorToString


{-| The body of a 2xx, else what OpenAI said went wrong.
-}
expectJson : Decode.Decoder a -> Http.Response String -> Result String a
expectJson decoder response =
    case response of
        Http.GoodStatus_ _ body ->
            Decode.decodeString decoder body |> Result.mapError (\error -> "unexpected answer: " ++ Decode.errorToString error)

        Http.BadStatus_ { statusCode } body ->
            Err
                (case Decode.decodeString (Decode.oneOf [ Decode.at [ "error", "message" ] Decode.string, Decode.field "error_description" Decode.string, Decode.field "detail" Decode.string ]) body of
                    Ok said ->
                        "HTTP " ++ String.fromInt statusCode ++ ": " ++ said

                    Err _ ->
                        "HTTP " ++ String.fromInt statusCode
                )

        Http.BadUrl_ url ->
            Err ("bad URL " ++ url)

        Http.Timeout_ ->
            Err "timed out"

        Http.NetworkError_ ->
            Err "network error"
