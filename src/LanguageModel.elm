module LanguageModel exposing
    ( Message(..), Answer, Call, nothing
    , Tool, request
    )

{-| The model behind Codex, through the Responses API with the user's ChatGPT
account (`Codex.Session`). `main.ts` makes the calls; this is what goes in and
comes out.

Each request has the whole conversation in it: Codex keeps nothing.


# Conversation

@docs Message, Answer, Call, nothing


# Wire

@docs Tool, request

-}

import Base64
import Bytes
import Json.Decode as Decode
import Json.Encode as Encode


{-| What the user says may carry images, or be their voice with no text at
all, and what tools return also has sound (raw bytes of files the browser can
decode, the sound as WAV). The `ToolResult`s after an `Assistant` answer its
calls, in their order.
-}
type Message
    = User { content : String, images : List Bytes.Bytes, audio : Maybe Bytes.Bytes }
    | Assistant Answer
    | ToolResult { name : String, content : String, images : List Bytes.Bytes, audio : Maybe Bytes.Bytes }


{-| What the assistant said. `calls` is empty when it called no tools.
-}
type alias Answer =
    { content : String
    , calls : List Call
    }


{-| `arguments` is what the model wrote for the tool's `parameters` schema,
unchecked.
-}
type alias Call =
    { id : String
    , name : String
    , arguments : Decode.Value
    }


{-| An answer that has yet to start.
-}
nothing : Answer
nothing =
    { content = "", calls = [] }


{-| A function the model may call. `parameters` is a JSON schema.
-}
type alias Tool =
    { name : String
    , description : String
    , parameters : Encode.Value
    }


{-| The body of a request for what comes after `messages`: streamed, and
stored nowhere, as Codex wants it.
-}
request : { system : String, tools : List Tool, messages : List Message } -> Encode.Value
request { system, tools, messages } =
    Encode.object
        [ ( "model", Encode.string "gpt-6.3-astra" )
        , ( "stream", Encode.bool True )
        , ( "store", Encode.bool False )
        , ( "instructions", Encode.string system )
        , ( "input", Encode.list identity (input messages) )
        , ( "tools", Encode.list tool tools )
        , ( "tool_choice", Encode.string "auto" )
        ]


tool : Tool -> Encode.Value
tool { name, description, parameters } =
    Encode.object
        [ ( "type", Encode.string "function" )
        , ( "name", Encode.string name )
        , ( "description", Encode.string description )
        , ( "parameters", parameters )
        , ( "strict", Encode.bool False )
        ]


{-| The conversation as Responses API items. Each tool result names the call
it answers, and carries the pictures and sound the tool found.
-}
input : List Message -> List Encode.Value
input messages =
    let
        next message ( calls, done ) =
            case message of
                User said ->
                    ( []
                    , [ item "user"
                            ((if String.isEmpty said.content then
                                []

                              else
                                [ part "input_text" "text" said.content ]
                             )
                                ++ List.map image said.images
                                ++ List.filterMap (Maybe.map sound) [ said.audio ]
                            )
                      ]
                        :: done
                    )

                Assistant answer ->
                    ( answer.calls
                    , ((if String.isEmpty answer.content then
                            []

                        else
                            [ item "assistant" [ part "output_text" "text" answer.content ] ]
                       )
                        ++ List.map called answer.calls
                      )
                        :: done
                    )

                ToolResult result ->
                    ( List.drop 1 calls
                    , [ Encode.object
                            [ ( "type", Encode.string "function_call_output" )
                            , ( "call_id", Encode.string (List.head calls |> Maybe.map .id |> Maybe.withDefault "") )
                            , ( "output"
                              , case List.map image result.images ++ List.filterMap (Maybe.map sound) [ result.audio ] of
                                    [] ->
                                        Encode.string result.content

                                    files ->
                                        Encode.list identity (part "input_text" "text" result.content :: files)
                              )
                            ]
                      ]
                        :: done
                    )
    in
    List.foldl next ( [], [] ) messages |> Tuple.second |> List.reverse |> List.concat


item : String -> List Encode.Value -> Encode.Value
item role content =
    Encode.object [ ( "type", Encode.string "message" ), ( "role", Encode.string role ), ( "content", Encode.list identity content ) ]


part : String -> String -> String -> Encode.Value
part kind field value =
    Encode.object [ ( "type", Encode.string kind ), ( field, Encode.string value ) ]


{-| OpenAI looks at the bytes for the format, whatever the URL says.
-}
image : Bytes.Bytes -> Encode.Value
image bytes =
    part "input_image" "image_url" ("data:image/png;base64," ++ Base64.fromBytes bytes)


sound : Bytes.Bytes -> Encode.Value
sound bytes =
    part "input_audio" "audio_url" ("data:audio/wav;base64," ++ Base64.fromBytes bytes)


called : Call -> Encode.Value
called { id, name, arguments } =
    Encode.object
        [ ( "type", Encode.string "function_call" )
        , ( "call_id", Encode.string id )
        , ( "name", Encode.string name )
        , ( "arguments", Encode.string (Encode.encode 0 arguments) )
        ]
