module OpenAI.Chat exposing
    ( Request, request, Message(..), Answer, Call, Tool, Format(..), Effort(..)
    , send, Reply, Reason(..)
    , stream, Progress(..), started, step, end
    , encode, decoder
    )

{-| `POST /v1/chat/completions`: the next message in a conversation, with
thinking, structured outputs, images and tool calling.

    Chat.send config (Chat.request "gpt-6.2-sol" [ Chat.User { content = "Hi", images = [] } ]) GotReply

A tool round trip sends the assistant's message back, then one `ToolResult`
per call, in the order of the calls:

    request.messages
        ++ [ Chat.Assistant reply.message
           , Chat.ToolResult { name = "get_temperature", content = "22°C", images = [] }
           ]

Streaming goes through `OpenAI.Stream`: `stream` makes the request, and the app
keeps a `Progress` in its model, `step`s it with each line and `end`s it after
the last one. Stopping, and a connection that fails, are the app's to handle;
what arrived until then is in `Streaming`.

    GotText text ->
        let
            ( stream, lines ) =
                Stream.read text model.stream
        in
        { model | stream = stream, reply = List.foldl Chat.step model.reply lines }

    GotEnd ->
        case Stream.end model.stream of
            Ok lines ->
                { model | reply = Chat.end (List.foldl Chat.step model.reply lines) }

            Err error ->
                { model | error = Just error }


# Request

@docs Request, request, Message, Answer, Call, Tool, Format, Effort


# Send

@docs send, Reply, Reason


# Stream

@docs stream, Progress, started, step, end


# Wire

@docs encode, decoder

-}

import Base64
import Bytes
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Client as Client
import OpenAI.Stream as Stream


{-| `effort` absent uses the model's default.
-}
type alias Request =
    { model : String
    , messages : List Message
    , tools : List Tool
    , format : Maybe Format
    , options : List Client.Option
    , effort : Maybe Effort
    }


{-| A request with only a model and messages, everything else left to the
server.
-}
request : String -> List Message -> Request
request model messages =
    { model = model
    , messages = messages
    , tools = []
    , format = Nothing
    , options = []
    , effort = Nothing
    }


{-| What the user says and what tools return may carry images (raw bytes: PNG,
JPEG, GIF or WebP). The `ToolResult`s after an `Assistant` answer its calls, in
their order.
-}
type Message
    = System String
    | User { content : String, images : List Bytes.Bytes }
    | Assistant Answer
    | ToolResult { name : String, content : String, images : List Bytes.Bytes }


{-| What the assistant said. `thinking` is empty when the model didn't think or
the server keeps it to itself, `calls` when it called no tools.
-}
type alias Answer =
    { content : String
    , thinking : String
    , calls : List Call
    }


{-| A tool call. `arguments` is the JSON the model wrote for the tool's
`parameters` schema, unchecked: it may not even be JSON, and it isn't complete
while the call is still `Streaming`.
-}
type alias Call =
    { id : String
    , name : String
    , arguments : String
    }


{-| A function the model may call. `parameters` is a JSON schema.
-}
type alias Tool =
    { name : String
    , description : String
    , parameters : Encode.Value
    }


{-| `Json` asks for any JSON object, `Schema` for JSON matching a JSON schema.
-}
type Format
    = Json
    | Schema { name : String, schema : Encode.Value }


{-| How much the model thinks before it answers.
-}
type Effort
    = Off
    | Low
    | Medium
    | High


{-| The request body, without `stream` (which `send` and `stream` set).
-}
encode : Request -> Encode.Value
encode =
    fields >> Encode.object


fields : Request -> List ( String, Encode.Value )
fields req =
    List.concat
        [ [ ( "model", Encode.string req.model )
          , ( "messages", Encode.list identity (encodeMessages req.messages) )
          ]
        , if List.isEmpty req.tools then
            []

          else
            [ ( "tools", Encode.list encodeTool req.tools ) ]
        , case req.format of
            Just Json ->
                [ ( "response_format", Encode.object [ ( "type", Encode.string "json_object" ) ] ) ]

            Just (Schema { name, schema }) ->
                [ ( "response_format"
                  , Encode.object
                        [ ( "type", Encode.string "json_schema" )
                        , ( "json_schema", Encode.object [ ( "name", Encode.string name ), ( "schema", schema ) ] )
                        ]
                  )
                ]

            Nothing ->
                []
        , Client.options req.options
        , case req.effort of
            Just effort ->
                [ ( "reasoning_effort"
                  , Encode.string
                        (case effort of
                            Off ->
                                "none"

                            Low ->
                                "low"

                            Medium ->
                                "medium"

                            High ->
                                "high"
                        )
                  )
                ]

            Nothing ->
                []
        ]


{-| Each tool result names the call it answers. Tools can only return text, and
nothing may come between the results of one turn, so their images follow in a
message of the user's.
-}
encodeMessages : List Message -> List Encode.Value
encodeMessages messages =
    let
        shown images =
            if List.isEmpty images then
                []

            else
                [ user "The images the tools returned:" images ]

        encodeNext message { calls, images, done } =
            case message of
                ToolResult result ->
                    { calls = List.drop 1 calls
                    , images = images ++ result.images
                    , done =
                        Encode.object
                            [ ( "role", Encode.string "tool" )
                            , ( "tool_call_id", Encode.string (List.head calls |> Maybe.map .id |> Maybe.withDefault "") )
                            , ( "content", Encode.string result.content )
                            ]
                            :: done
                    }

                System content ->
                    { calls = []
                    , images = []
                    , done = Encode.object [ ( "role", Encode.string "system" ), ( "content", Encode.string content ) ] :: shown images ++ done
                    }

                User said ->
                    { calls = [], images = [], done = user said.content said.images :: shown images ++ done }

                Assistant answer ->
                    { calls = answer.calls
                    , images = []
                    , done =
                        Encode.object
                            (( "role", Encode.string "assistant" )
                                :: ( "content", Encode.string answer.content )
                                :: (if List.isEmpty answer.calls then
                                        []

                                    else
                                        [ ( "tool_calls", Encode.list encodeCall answer.calls ) ]
                                   )
                            )
                            :: shown images
                            ++ done
                    }

        encoded =
            List.foldl encodeNext { calls = [], images = [], done = [] } messages
    in
    List.reverse (shown encoded.images ++ encoded.done)


user : String -> List Bytes.Bytes -> Encode.Value
user content images =
    Encode.object
        [ ( "role", Encode.string "user" )
        , ( "content"
          , if List.isEmpty images then
                Encode.string content

            else
                Encode.list identity
                    (Encode.object [ ( "type", Encode.string "text" ), ( "text", Encode.string content ) ]
                        :: List.map encodeImage images
                    )
          )
        ]


encodeImage : Bytes.Bytes -> Encode.Value
encodeImage image =
    let
        data =
            Base64.fromBytes image

        -- The formats the API takes, by their first bytes.
        mimetype =
            if String.startsWith "/9j/" data then
                "image/jpeg"

            else if String.startsWith "R0lG" data then
                "image/gif"

            else if String.startsWith "UklG" data then
                "image/webp"

            else
                "image/png"
    in
    Encode.object
        [ ( "type", Encode.string "image_url" )
        , ( "image_url", Encode.object [ ( "url", Encode.string ("data:" ++ mimetype ++ ";base64," ++ data) ) ] )
        ]


encodeCall : Call -> Encode.Value
encodeCall call =
    Encode.object
        [ ( "id", Encode.string call.id )
        , ( "type", Encode.string "function" )
        , ( "function"
          , Encode.object
                [ ( "name", Encode.string call.name )
                , ( "arguments", Encode.string call.arguments )
                ]
          )
        ]


encodeTool : Tool -> Encode.Value
encodeTool tool =
    Encode.object
        [ ( "type", Encode.string "function" )
        , ( "function"
          , Encode.object
                [ ( "name", Encode.string tool.name )
                , ( "description", Encode.string tool.description )
                , ( "parameters", tool.parameters )
                ]
          )
        ]



-- SEND


{-| A finished reply: the assistant's message and why generation stopped.
-}
type alias Reply =
    { message : Answer
    , reason : Reason
    }


{-| `Truncated` hit `MaxTokens` or the context length (`"length"`).
-}
type Reason
    = Stopped
    | Called
    | Truncated
    | Other String


{-| Ask for the whole reply at once (`"stream": false`).
-}
send : Client.Config -> Request -> (Result Client.Error Reply -> msg) -> Cmd msg
send config req toMsg =
    Client.post config
        path
        (Http.jsonBody (Encode.object (( "stream", Encode.bool False ) :: fields req)))
        (Client.expectJson toMsg decoder)


path : String
path =
    "/v1/chat/completions"


{-| Decodes a non-streamed response.
-}
decoder : Decode.Decoder Reply
decoder =
    Decode.field "choices"
        (Decode.index 0
            (Decode.map2 Reply
                (Decode.field "message"
                    (Decode.map3 Answer
                        (optional "content" Decode.string "")
                        (optional "reasoning_content" Decode.string "")
                        (optional "tool_calls" (Decode.list callDecoder) [])
                    )
                )
                (Decode.field "finish_reason" (Decode.map reason Decode.string))
            )
        )


reason : String -> Reason
reason name =
    case name of
        "stop" ->
            Stopped

        "tool_calls" ->
            Called

        "length" ->
            Truncated

        _ ->
            Other name


{-| In a stream, only the first piece of a call has its `id` and `name`.
-}
callDecoder : Decode.Decoder Call
callDecoder =
    Decode.map3 Call
        (optional "id" Decode.string "")
        (Decode.field "function" (optional "name" Decode.string ""))
        (Decode.field "function" (optional "arguments" Decode.string ""))


{-| A missing or `null` field is `default`; one of the wrong type still fails.
-}
optional : String -> Decode.Decoder a -> a -> Decode.Decoder a
optional name valueDecoder default =
    Decode.maybe (Decode.field name Decode.value)
        |> Decode.andThen
            (\present ->
                case present of
                    Just _ ->
                        Decode.field name (Decode.nullable valueDecoder) |> Decode.map (Maybe.withDefault default)

                    Nothing ->
                        Decode.succeed default
            )



-- STREAM


{-| The request for a streamed reply, tagged with the caller's stream `id`.
-}
stream : Client.Config -> String -> Request -> Stream.Request
stream config id req =
    Stream.request config
        { id = id
        , path = path
        , body = Encode.object (( "stream", Encode.bool True ) :: fields req)
        }


{-| A streamed reply. `Streaming` holds what arrived so far, to render while
it grows; only a stream that got its `finish_reason` is `Finished`. `Failed`
keeps what arrived before the error.
-}
type Progress
    = Streaming Answer
    | Finished Reply
    | Failed { error : Client.Error, partial : Answer }


{-| A stream that has received nothing yet.
-}
started : Progress
started =
    Streaming { content = "", thinking = "", calls = [] }


{-| Fold in one line of the stream. Lines that aren't data (comments that keep the
connection alive, event names) and lines after the end change nothing.
-}
step : String -> Progress -> Progress
step line progress =
    case progress of
        Streaming partial ->
            if String.startsWith "data:" line && String.trim (String.dropLeft 5 line) /= "[DONE]" then
                case Decode.decodeString chunkDecoder (String.dropLeft 5 line) of
                    Ok (Ok deltas) ->
                        List.foldl grow progress deltas

                    Ok (Err message) ->
                        Failed { error = Client.Interrupted message, partial = partial }

                    Err error ->
                        Failed { error = Client.BadBody (Decode.errorToString error), partial = partial }

            else
                progress

        _ ->
            progress


{-| The stream ended. Still `Streaming` means it never sent a
`finish_reason`: the reply is incomplete.
-}
end : Progress -> Progress
end progress =
    case progress of
        Streaming partial ->
            Failed { error = Client.Interrupted "the stream ended before the reply did", partial = partial }

        _ ->
            progress


{-| A piece of the message. Those of a call say which one they belong to, by its
place among the calls.
-}
type alias Delta =
    { content : String
    , thinking : String
    , calls : List ( Int, Call )
    , reason : Maybe Reason
    }


grow : Delta -> Progress -> Progress
grow delta progress =
    case progress of
        Streaming partial ->
            let
                message =
                    { content = partial.content ++ delta.content
                    , thinking = partial.thinking ++ delta.thinking
                    , calls = List.foldl growCall partial.calls delta.calls
                    }
            in
            case delta.reason of
                Just why ->
                    Finished { message = message, reason = why }

                Nothing ->
                    Streaming message

        _ ->
            progress


growCall : ( Int, Call ) -> List Call -> List Call
growCall ( index, piece ) calls =
    if index < List.length calls then
        List.indexedMap
            (\at call ->
                if at == index then
                    { call | arguments = call.arguments ++ piece.arguments }

                else
                    call
            )
            calls

    else
        calls ++ [ piece ]


{-| One event's data: the pieces it brings (none when it only counts tokens), or
the message of an error that arrived after the `200 OK`.
-}
chunkDecoder : Decode.Decoder (Result String (List Delta))
chunkDecoder =
    Decode.oneOf
        [ Decode.map Err Client.errorDecoder
        , Decode.field "choices"
            (Decode.list
                (Decode.map4 Delta
                    (Decode.field "delta" (optional "content" Decode.string ""))
                    (Decode.field "delta" (optional "reasoning_content" Decode.string ""))
                    (Decode.field "delta" (optional "tool_calls" (Decode.list (Decode.map2 Tuple.pair (Decode.field "index" Decode.int) callDecoder)) []))
                    (optional "finish_reason" (Decode.map (reason >> Just) Decode.string) Nothing)
                )
            )
            |> Decode.map Ok
        ]
