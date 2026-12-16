module OpenAI.StreamTest exposing (suite)

import Expect
import Json.Encode as Encode
import OpenAI.Client as Client
import OpenAI.Stream as Stream
import Test


suite : Test.Test
suite =
    Test.describe "OpenAI.Stream"
        [ Test.test "request has the URL, headers and encoded body" <|
            \() ->
                Stream.request
                    { url = "https://api.openai.com", key = Just "secret" }
                    { id = "1", path = "/v1/chat/completions", body = Encode.object [ ( "model", Encode.string "gpt-6-luna" ) ] }
                    |> Expect.equal
                        { id = "1"
                        , url = "https://api.openai.com/v1/chat/completions"
                        , method = "POST"
                        , headers = [ ( "Content-Type", "application/json" ), ( "Authorization", "Bearer secret" ) ]
                        , body = """{"model":"gpt-6-luna"}"""
                        }
        , Test.test "request without a key sends no authorization, to the page's origin" <|
            \() ->
                Stream.request { url = "", key = Nothing } { id = "2", path = "/v1/chat/completions", body = Encode.null }
                    |> Expect.equal
                        { id = "2"
                        , url = "/v1/chat/completions"
                        , method = "POST"
                        , headers = [ ( "Content-Type", "application/json" ) ]
                        , body = "null"
                        }
        , Test.test "a chunk can hold several lines" <|
            \() ->
                received 200 [ "data: 1\n\ndata: 2\n\n" ]
                    |> Expect.equal (Ok [ "data: 1", "data: 2" ])
        , Test.test "a line can span chunks" <|
            \() ->
                received 200 [ "da", "ta: ", "1\nda", "ta: 2\n" ]
                    |> Expect.equal (Ok [ "data: 1", "data: 2" ])
        , Test.test "lines can end in CRLF, also one split between chunks" <|
            \() ->
                received 200 [ "data: 1\u{000D}\n\u{000D}\ndata: 2\u{000D}", "\n\u{000D}\n" ]
                    |> Expect.equal (Ok [ "data: 1", "data: 2" ])
        , Test.test "a line is read as soon as it's complete" <|
            \() ->
                Stream.respond 200
                    |> Stream.read "data: 1\ndata: 2"
                    |> Tuple.second
                    |> Expect.equal [ "data: 1" ]
        , Test.test "the end completes the last line" <|
            \() ->
                received 200 [ "data: 1\ndata: 2" ]
                    |> Expect.equal (Ok [ "data: 1", "data: 2" ])
        , Test.test "an error response with a JSON body carries its message" <|
            \() ->
                received 404 [ """{"error":"model 'nope' """, """not found"}""" ]
                    |> Expect.equal (Err (Client.BadStatus { status = 404, message = "model 'nope' not found" }))
        , Test.test "an error response with a plain-text body carries the text" <|
            \() ->
                received 502 [ "Bad\nGateway" ]
                    |> Expect.equal (Err (Client.BadStatus { status = 502, message = "Bad\nGateway" }))
        ]


{-| All the lines of a response with this status, whose body comes in these
chunks.
-}
received : Int -> List String -> Result Client.Error (List String)
received status chunks =
    let
        ( stream, lines ) =
            List.foldl
                (\chunk ( before, read ) -> Stream.read chunk before |> Tuple.mapSecond ((++) read))
                ( Stream.respond status, [] )
                chunks
    in
    Stream.end stream |> Result.map ((++) lines)
