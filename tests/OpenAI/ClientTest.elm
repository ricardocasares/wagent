module OpenAI.ClientTest exposing (suite)

import Expect
import Json.Decode as Decode
import OpenAI.Client as Client
import Test


suite : Test.Test
suite =
    Test.describe "OpenAI.Client"
        [ Test.test "reads a proxy's bare error" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":"Invalid API key"}"""
                    |> Expect.equal (Ok "Invalid API key")
        , Test.test "reads an error body" <|
            \() ->
                Decode.decodeString Client.errorDecoder """{"error":{"message":"model not found","type":"api_error"}}"""
                    |> Expect.equal (Ok "model not found")
        , Test.test "sends the key as a bearer token" <|
            \() ->
                Client.headers { url = "", key = Just "secret" }
                    |> Expect.equal [ ( "Authorization", "Bearer secret" ) ]
        , Test.test "without a key there are no headers" <|
            \() ->
                Client.headers { url = "", key = Nothing } |> Expect.equal []
        ]
