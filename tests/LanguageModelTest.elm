module LanguageModelTest exposing (suite)

import Base64
import Bytes
import Bytes.Encode
import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import LanguageModel
import Test


suite : Test.Test
suite =
    Test.describe "LanguageModel"
        [ Test.test "the stream gives text and calls, and keeps an event cut in two for later" <|
            \() ->
                LanguageModel.read
                    ("event: response.created\ndata: {\"type\":\"response.created\"}\n\n"
                        ++ "data: {\"type\":\"response.output_text.delta\",\"delta\":\"Hi\"}\n\n"
                        ++ "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\"}}\n\n"
                        ++ "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"call_id\":\"1\",\"name\":\"list_chats\",\"arguments\":\"{\\\"chat\\\":\\\"Ana\\\"}\"}}\n\n"
                        ++ "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"function_call\",\"call_id\":\"2\",\"name\":\"open_file\",\"arguments\":\"{\"}}\n\n"
                        ++ "data: {\"type\":\"respon"
                    )
                    |> Tuple.mapFirst (List.map shown)
                    |> Expect.equal ( [ "text Hi", "call 1 list_chats {\"chat\":\"Ana\"}", "call 2 open_file \"{\"" ], "data: {\"type\":\"respon" )
        , Test.test "the stream says why the model gave up" <|
            \() ->
                LanguageModel.read
                    ("data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"message\":\"Overloaded\"}}}\n\n"
                        ++ "data: {\"type\":\"response.incomplete\",\"response\":{\"incomplete_details\":{\"reason\":\"max_output_tokens\"}}}\n\n"
                        ++ "data: {\"type\":\"error\",\"message\":\"Too many requests\"}\n\n"
                        ++ "data: {\"type\":\"error\"}\n\n"
                    )
                    |> Tuple.mapFirst (List.map shown)
                    |> Expect.equal ( [ "failed Overloaded", "failed the answer was cut short: max_output_tokens", "failed Too many requests", "failed the model failed" ], "" )
        , Test.test "a refusal says what the server answered, if it did" <|
            \() ->
                [ LanguageModel.refusal 400 "{\"error\":{\"message\":\"Bad model\"}}", LanguageModel.refusal 401 "{\"detail\":\"Unauthorized\"}", LanguageModel.refusal 502 "<html>" ]
                    |> Expect.equal [ "HTTP 400: Bad model", "HTTP 401: Unauthorized", "HTTP 502" ]
        , Test.test "a prompt carries its images after its text" <|
            \() ->
                [ LanguageModel.User { content = "What's this?", images = [ file "AAAA" ] } ]
                    |> input
                    |> Expect.equal (Ok [ "user: input_text What's this?, input_image data:image/png;base64,AAAA" ])
        , Test.test "each result names the call it answers, in their order" <|
            \() ->
                [ LanguageModel.User { content = "Hi", images = [] }
                , LanguageModel.Assistant { content = "Let me look.", calls = [ call "1" "list_chats", call "2" "open_file" ] }
                , result "list_chats" "{}" [] Nothing
                , result "open_file" "gone" [] Nothing
                , LanguageModel.Assistant { content = "It's gone.", calls = [] }
                ]
                    |> input
                    |> Expect.equal
                        (Ok
                            [ "user: input_text Hi"
                            , "assistant: output_text Let me look."
                            , "call 1 list_chats {\"chat\":\"Ana\"}"
                            , "call 2 open_file {\"chat\":\"Ana\"}"
                            , "output 1 {}"
                            , "output 2 gone"
                            , "assistant: output_text It's gone."
                            ]
                        )
        , Test.test "what tools return in files goes with their result" <|
            \() ->
                [ LanguageModel.User { content = "Hi", images = [] }
                , LanguageModel.Assistant { content = "", calls = [ call "1" "open_file", call "2" "open_file" ] }
                , result "open_file" "a photo" [ file "AAAA" ] Nothing
                , result "open_file" "an audio" [] (Just (file "BBBB"))
                ]
                    |> input
                    |> Expect.equal
                        (Ok
                            [ "user: input_text Hi"
                            , "call 1 open_file {\"chat\":\"Ana\"}"
                            , "call 2 open_file {\"chat\":\"Ana\"}"
                            , "output 1 input_text a photo, input_image data:image/png;base64,AAAA"
                            , "output 2 input_text an audio, input_audio data:audio/wav;base64,BBBB"
                            ]
                        )
        , Test.test "the request is streamed, stored nowhere, with the system prompt and tools" <|
            \() ->
                LanguageModel.request { system = "Be brief.", tools = [ { name = "list_chats", description = "List chats", parameters = Encode.object [] } ], messages = [] }
                    |> Decode.decodeValue
                        (Decode.map5 (\model stream store instructions tools -> { model = model, stream = stream, store = store, instructions = instructions, tools = tools })
                            (Decode.field "model" Decode.string)
                            (Decode.field "stream" Decode.bool)
                            (Decode.field "store" Decode.bool)
                            (Decode.field "instructions" Decode.string)
                            (Decode.field "tools" (Decode.list (Decode.map2 Tuple.pair (Decode.field "type" Decode.string) (Decode.field "name" Decode.string))))
                        )
                    |> Expect.equal (Ok { model = "gpt-6.3-astra", stream = True, store = False, instructions = "Be brief.", tools = [ ( "function", "list_chats" ) ] })
        ]


call : String -> String -> LanguageModel.Call
call id name =
    { id = id, name = name, arguments = Encode.object [ ( "chat", Encode.string "Ana" ) ] }


result : String -> String -> List Bytes.Bytes -> Maybe Bytes.Bytes -> LanguageModel.Message
result name content images audio =
    LanguageModel.ToolResult { name = name, content = content, images = images, audio = audio }


file : String -> Bytes.Bytes
file =
    Base64.toBytes >> Maybe.withDefault (Bytes.Encode.encode (Bytes.Encode.sequence []))


{-| The request's `input` in words, an item a line.
-}
input : List LanguageModel.Message -> Result Decode.Error (List String)
input messages =
    let
        part =
            Decode.map2 (\kind value -> kind ++ " " ++ value)
                (Decode.field "type" Decode.string)
                (Decode.oneOf [ Decode.field "text" Decode.string, Decode.field "image_url" Decode.string, Decode.field "audio_url" Decode.string ])

        item =
            Decode.field "type" Decode.string
                |> Decode.andThen
                    (\kind ->
                        case kind of
                            "message" ->
                                Decode.map2 (\role parts -> role ++ ": " ++ String.join ", " parts)
                                    (Decode.field "role" Decode.string)
                                    (Decode.field "content" (Decode.list part))

                            "function_call" ->
                                Decode.map3 (\id name arguments -> String.join " " [ "call", id, name, arguments ])
                                    (Decode.field "call_id" Decode.string)
                                    (Decode.field "name" Decode.string)
                                    (Decode.field "arguments" Decode.string)

                            _ ->
                                Decode.map2 (\id output -> "output " ++ id ++ " " ++ output)
                                    (Decode.field "call_id" Decode.string)
                                    (Decode.field "output" (Decode.oneOf [ Decode.string, Decode.map (String.join ", ") (Decode.list part) ]))
                    )
    in
    LanguageModel.request { system = "", tools = [], messages = messages }
        |> Decode.decodeValue (Decode.field "input" (Decode.list item))


shown : LanguageModel.Event -> String
shown event =
    case event of
        LanguageModel.Text text ->
            "text " ++ text

        LanguageModel.Called { id, name, arguments } ->
            "call " ++ id ++ " " ++ name ++ " " ++ Encode.encode 0 arguments

        LanguageModel.Failed reason ->
            "failed " ++ reason
