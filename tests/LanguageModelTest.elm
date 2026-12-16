module LanguageModelTest exposing (suite)

import Base64
import Bytes
import Bytes.Encode
import Expect
import Json.Encode as Encode
import LanguageModel
import Test


suite : Test.Test
suite =
    Test.describe "LanguageModel"
        [ Test.test "a prompt carries its images after its text" <|
            \() ->
                [ LanguageModel.User { content = "What's this?", images = [ file "AAAA" ] } ]
                    |> turns
                    |> Expect.equal [ "user: text What's this?, image AAAA" ]
        , Test.test "each result names the call it answers, in their order" <|
            \() ->
                [ LanguageModel.User { content = "Hi", images = [] }
                , LanguageModel.Assistant { content = "Let me look.", calls = [ call "1" "list_chats", call "2" "open_file" ] }
                , result "list_chats" "{}" [] Nothing
                , result "open_file" "gone" [] Nothing
                , LanguageModel.Assistant { content = "It's gone.", calls = [] }
                ]
                    |> turns
                    |> Expect.equal
                        [ "user: text Hi"
                        , "assistant: text Let me look., call 1 list_chats, call 2 open_file"
                        , "user: response 1 list_chats {}"
                        , "user: response 2 open_file gone"
                        , "assistant: text It's gone."
                        ]
        , Test.test "what tools return in files follows the last result of the turn" <|
            \() ->
                [ LanguageModel.User { content = "Hi", images = [] }
                , LanguageModel.Assistant { content = "", calls = [ call "1" "open_file", call "2" "open_file" ] }
                , result "open_file" "a photo" [ file "AAAA" ] Nothing
                , result "open_file" "an audio" [] (Just (file "BBBB"))
                , LanguageModel.User { content = "And now?", images = [] }
                ]
                    |> turns
                    |> Expect.equal
                        [ "user: text Hi"
                        , "assistant: call 1 open_file, call 2 open_file"
                        , "user: response 1 open_file a photo"
                        , "user: response 2 open_file an audio"
                        , "user: text The files the tools returned:, image AAAA, audio BBBB"
                        , "user: text And now?"
                        ]
        ]


call : String -> String -> LanguageModel.Call
call id name =
    { id = id, name = name, arguments = Encode.object [] }


result : String -> String -> List Bytes.Bytes -> Maybe Bytes.Bytes -> LanguageModel.Message
result name content images audio =
    LanguageModel.ToolResult { name = name, content = content, images = images, audio = audio }


file : String -> Bytes.Bytes
file =
    Base64.toBytes >> Maybe.withDefault (Bytes.Encode.encode (Bytes.Encode.sequence []))


{-| `Bytes` can't be compared with `==`, so this is in words.
-}
turns : List LanguageModel.Message -> List String
turns =
    LanguageModel.turns
        >> List.map
            (\{ role, content } ->
                (case role of
                    LanguageModel.TheUser ->
                        "user: "

                    LanguageModel.TheAssistant ->
                        "assistant: "
                )
                    ++ String.join ", " (List.map part content)
            )


part : LanguageModel.Part -> String
part given =
    case given of
        LanguageModel.Text text ->
            "text " ++ text

        LanguageModel.Image image ->
            "image " ++ Base64.fromBytes image

        LanguageModel.Audio audio ->
            "audio " ++ Base64.fromBytes audio

        LanguageModel.ToolCall { id, name } ->
            String.join " " [ "call", id, name ]

        LanguageModel.ToolResponse { id, name, content } ->
            String.join " " [ "response", id, name, content ]
