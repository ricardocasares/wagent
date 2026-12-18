module LanguageModel exposing
    ( Message(..), Answer, Call, nothing
    , Tool, request
    , Event(..), read, refusal
    )

{-| The model behind Codex, through the Responses API with the user's ChatGPT
account (`Codex.Session`). `main.ts` makes the calls and hands back the
stream as it comes; this is what goes in and what to make of what comes out.

Each request has the whole conversation in it: Codex keeps nothing.


# Conversation

@docs Message, Answer, Call, nothing


# Wire

@docs Tool, request


# Stream

@docs Event, read, refusal

-}

import Base64
import Bytes
import Json.Decode as Decode
import Json.Encode as Encode


{-| What the user says may carry images, and what tools return also sound (raw
bytes of files the browser can decode, the sound as WAV). The `ToolResult`s
after an `Assistant` answer its calls, in their order.
-}
type Message
    = User { content : String, images : List Bytes.Bytes }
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
                    ( [], [ item "user" (part "input_text" "text" said.content :: List.map image said.images) ] :: done )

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


{-| What the stream brings: more of the answer's text, a call it makes, or why
it won't go on.
-}
type Event
    = Text String
    | Called Call
    | Failed String


{-| The events in what arrived of the stream (server-sent events, a blank line
after each), and the unfinished rest, to put before what comes next.
-}
read : String -> ( List Event, String )
read stream =
    case List.reverse (String.split "\n\n" stream) of
        rest :: blocks ->
            ( List.filterMap event (List.reverse blocks), rest )

        [] ->
            ( [], "" )


{-| What matters of a server-sent event is in its `data`.
-}
event : String -> Maybe Event
event block =
    case String.lines block |> List.filter (String.startsWith "data:") |> List.map (String.dropLeft 5 >> String.trim) |> String.concat of
        "" ->
            Nothing

        data ->
            case Decode.decodeString happening data of
                Ok happened ->
                    happened

                Err error ->
                    Just (Failed (Decode.errorToString error))


happening : Decode.Decoder (Maybe Event)
happening =
    let
        failure =
            Decode.oneOf
                [ Decode.field "message" Decode.string
                , Decode.at [ "error", "message" ] Decode.string
                , Decode.succeed "the model failed"
                ]
    in
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                case kind of
                    "response.output_text.delta" ->
                        Decode.map (Text >> Just) (Decode.field "delta" Decode.string)

                    "response.output_item.done" ->
                        Decode.field "item" made

                    "response.failed" ->
                        Decode.oneOf [ Decode.at [ "response", "error", "message" ] Decode.string, Decode.succeed "the model failed" ]
                            |> Decode.map (Failed >> Just)

                    "response.incomplete" ->
                        Decode.oneOf [ Decode.at [ "response", "incomplete_details", "reason" ] Decode.string, Decode.succeed "no reason given" ]
                            |> Decode.map (\reason -> Just (Failed ("the answer was cut short: " ++ reason)))

                    "error" ->
                        Decode.map (Failed >> Just) failure

                    _ ->
                        Decode.succeed Nothing
            )


{-| A finished item of the answer, when it's a call. Arguments that aren't
JSON stay as the model wrote them, for the tool to turn down.
-}
made : Decode.Decoder (Maybe Event)
made =
    Decode.field "type" Decode.string
        |> Decode.andThen
            (\kind ->
                if kind == "function_call" then
                    Decode.map3 (\id name arguments -> Just (Called { id = id, name = name, arguments = arguments }))
                        (Decode.field "call_id" Decode.string)
                        (Decode.field "name" Decode.string)
                        (Decode.field "arguments" Decode.string
                            |> Decode.map (\written -> Decode.decodeString Decode.value written |> Result.withDefault (Encode.string written))
                        )

                else
                    Decode.succeed Nothing
            )


{-| Why the server turned the request down, from its status and what it
answered.
-}
refusal : Int -> String -> String
refusal status body =
    let
        reason =
            Decode.oneOf [ Decode.at [ "error", "message" ] Decode.string, Decode.field "detail" Decode.string ]
    in
    case Decode.decodeString reason body of
        Ok why ->
            "HTTP " ++ String.fromInt status ++ ": " ++ why

        Err _ ->
            "HTTP " ++ String.fromInt status
