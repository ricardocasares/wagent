module CodexTest exposing (suite)

import Codex
import Dict
import Expect
import Http
import Json.Decode
import Json.Encode
import Test
import Time
import Token


suite : Test.Test
suite =
    Test.describe "Codex"
        [ Test.test "the code comes with how often to poll" <|
            \() ->
                ok """{"device_auth_id":"deviceauth_1","user_code":"ABCD-EFGH","interval":"5","expires_at":"2025-12-14T09:15:00+00:00"}"""
                    |> Codex.askCode.expect
                    |> Expect.equal (Ok { id = "deviceauth_1", user = "ABCD-EFGH", interval = 5 })
        , Test.test "the code goes to OpenAI with the Codex client" <|
            \() ->
                Codex.askCode.body
                    |> Expect.equal """{"client_id":"app_EMoamEEZ73f0CkXaXp7hrann"}"""
        , Test.test "polling waits while OpenAI answers 403 or 404" <|
            \() ->
                [ status 403 "", status 404 "" ]
                    |> List.map (Codex.poll code).expect
                    |> Expect.equal [ Ok Nothing, Ok Nothing ]
        , Test.test "polling ends with what to trade for tokens" <|
            \() ->
                ok """{"status":"success","authorization_code":"auth-code","code_challenge":"challenge","code_verifier":"verifier"}"""
                    |> (Codex.poll code).expect
                    |> Expect.equal (Ok (Just { code = "auth-code", verifier = "verifier" }))
        , Test.test "polling fails on any other status, with what OpenAI said" <|
            \() ->
                status 400 """{"error":{"message":"The code expired."}}"""
                    |> (Codex.poll code).expect
                    |> Expect.equal (Err "HTTP 400: The code expired.")
        , Test.test "the trade is a form, with the device callback" <|
            \() ->
                (Codex.exchange { code = "auth-code", verifier = "a/b" }).body
                    |> Expect.equal "grant_type=authorization_code&code=auth-code&redirect_uri=https%3A%2F%2Fauth.openai.com%2Fdeviceauth%2Fcallback&client_id=app_EMoamEEZ73f0CkXaXp7hrann&code_verifier=a%2Fb"
        , Test.test "tokens become a session, whose account and end come from the access token" <|
            \() ->
                ok (tokens 1893456000)
                    |> (Codex.exchange { code = "auth-code", verifier = "verifier" }).expect
                    |> Result.map (\{ refresh, account, expires } -> ( refresh, account, Time.posixToMillis expires ))
                    |> Expect.equal (Ok ( "refresh-token", "account", 1893456000000 ))
        , Test.test "an access token that isn't a JWT is an error" <|
            \() ->
                ok """{"access_token":"opaque","refresh_token":"refresh-token"}"""
                    |> (Codex.refresh "refresh-token").expect
                    |> Result.mapError (String.contains "isn't a JWT")
                    |> Expect.equal (Err True)
        , Test.test "refreshing sends the refresh token as JSON" <|
            \() ->
                (Codex.refresh "refresh-token").body
                    |> Json.Decode.decodeString (Json.Decode.dict Json.Decode.string)
                    |> Expect.equal (Ok (Dict.fromList [ ( "grant_type", "refresh_token" ), ( "client_id", "app_EMoamEEZ73f0CkXaXp7hrann" ), ( "refresh_token", "refresh-token" ) ]))
        , Test.test "a stored session reads back" <|
            \() ->
                Codex.decode (Token.session 1893456000)
                    |> Result.andThen (Codex.encode >> Codex.decode)
                    |> Result.map (\{ access, account } -> ( access, account ))
                    |> Expect.equal (Ok ( Token.access 1893456000, "account" ))
        , Test.test "a session is renewed within a day of its end" <|
            \() ->
                Codex.decode (Token.session 1765789200)
                    |> Result.map (\session -> ( Codex.expiring (Time.millisToPosix 1765702799000) session, Codex.expiring (Time.millisToPosix 1765702801000) session ))
                    |> Expect.equal (Ok ( False, True ))
        ]


code : Codex.Code
code =
    { id = "deviceauth_1", user = "ABCD-EFGH", interval = 5 }


tokens : Int -> String
tokens exp =
    Json.Encode.encode 0
        (Json.Encode.object
            [ ( "access_token", Json.Encode.string (Token.access exp) )
            , ( "refresh_token", Json.Encode.string "refresh-token" )
            , ( "id_token", Json.Encode.string "id-token" )
            , ( "expires_in", Json.Encode.int 864000 )
            ]
        )


ok : String -> Http.Response String
ok =
    Http.GoodStatus_ (metadata 200)


status : Int -> String -> Http.Response String
status statusCode =
    Http.BadStatus_ (metadata statusCode)


metadata : Int -> Http.Metadata
metadata statusCode =
    { url = "https://auth.openai.com", statusCode = statusCode, statusText = "", headers = Dict.empty }
