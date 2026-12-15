module Ollama.Chat exposing
    ( Request, request, Message(..), Answer, Call, Tool, Format(..), Think(..), Option(..)
    , send, Reply, Reason(..), Metrics
    , stream, Progress(..), started, step, end
    , Chunk(..), chunk
    , encode, decoder
    )

{-| `POST /api/chat`: the next message in a conversation, with thinking,
structured outputs, images and tool calling.

    Chat.send Client.local (Chat.request "qwen3" [ Chat.User { content = "Hi", images = [] } ]) GotReply

A tool round trip sends the assistant's message back, then one `ToolResult`
per call:

    request.messages
        ++ [ Chat.Assistant reply.message
           , Chat.ToolResult { name = "get_temperature", content = "22°C" }
           ]

Streaming goes through `Ollama.Stream`: `stream` starts it, and the app keeps
a `Progress` in its model, `step`s it with each `Stream.Line` and `end`s it on
`Stream.Ended`. `Stream.Aborted` and `Stream.Failed` are the app's to handle;
what arrived until then is in `Streaming`.

    GotStream (Stream.Line { line }) ->
        { model | reply = Chat.step line model.reply }

    GotStream (Stream.Ended _) ->
        { model | reply = Chat.end model.reply }


# Request

@docs Request, request, Message, Answer, Call, Tool, Format, Think, Option


# Send

@docs send, Reply, Reason, Metrics


# Stream

@docs stream, Progress, started, step, end


# Lines

@docs Chunk, chunk


# Wire

@docs encode, decoder

-}

import Base64
import Bytes
import Http
import Json.Decode as Decode
import Json.Encode as Encode
import Ollama.Client as Client
import Ollama.Stream as Stream


{-| `think` absent uses the model's default. `keepAlive` is in seconds: `0`
unloads the model right after the reply, a negative number keeps it loaded.
-}
type alias Request =
    { model : String
    , messages : List Message
    , tools : List Tool
    , format : Maybe Format
    , options : List Option
    , think : Maybe Think
    , keepAlive : Maybe Int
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
    , think = Nothing
    , keepAlive = Nothing
    }


{-| Only user messages carry images (raw bytes: PNG, JPEG, …). A `ToolResult`
answers one of the assistant's calls, by the tool's name.
-}
type Message
    = System String
    | User { content : String, images : List Bytes.Bytes }
    | Assistant Answer
    | ToolResult { name : String, content : String }


{-| What the assistant said. `thinking` is empty when the model didn't think
(or `think` was off), `calls` when it called no tools.
-}
type alias Answer =
    { content : String
    , thinking : String
    , calls : List Call
    }


{-| A tool call. `arguments` is the JSON object the model filled in, matching
the tool's `parameters` schema (unchecked).
-}
type alias Call =
    { name : String
    , arguments : Decode.Value
    }


{-| A function the model may call. `parameters` is a JSON schema.
-}
type alias Tool =
    { name : String
    , description : String
    , parameters : Encode.Value
    }


{-| `Json` asks for any JSON, `Schema` for JSON matching a JSON schema.
-}
type Format
    = Json
    | Schema Encode.Value


{-| `Level` names are model-defined ("low", "medium", "high", …): use one
from the model's `thinking.values` in `/api/show`.
-}
type Think
    = On
    | Off
    | Level String


{-| Runtime options. Only the ones in the list are sent; the rest keep the
model's defaults. `NumCtx` is the context length and `NumPredict` the
maximum number of tokens to generate, in tokens.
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


{-| The request body, without `stream` (which `send` and `stream` set).
-}
encode : Request -> Encode.Value
encode =
    fields >> Encode.object


fields : Request -> List ( String, Encode.Value )
fields req =
    List.concat
        [ [ ( "model", Encode.string req.model )
          , ( "messages", Encode.list encodeMessage req.messages )
          ]
        , if List.isEmpty req.tools then
            []

          else
            [ ( "tools", Encode.list encodeTool req.tools ) ]
        , case req.format of
            Just Json ->
                [ ( "format", Encode.string "json" ) ]

            Just (Schema schema) ->
                [ ( "format", schema ) ]

            Nothing ->
                []
        , if List.isEmpty req.options then
            []

          else
            [ ( "options", Encode.object (List.map encodeOption req.options) ) ]
        , case req.think of
            Just On ->
                [ ( "think", Encode.bool True ) ]

            Just Off ->
                [ ( "think", Encode.bool False ) ]

            Just (Level level) ->
                [ ( "think", Encode.string level ) ]

            Nothing ->
                []
        , case req.keepAlive of
            Just seconds ->
                [ ( "keep_alive", Encode.int seconds ) ]

            Nothing ->
                []
        ]


encodeMessage : Message -> Encode.Value
encodeMessage message =
    case message of
        System content ->
            Encode.object
                [ ( "role", Encode.string "system" )
                , ( "content", Encode.string content )
                ]

        User user ->
            Encode.object
                (( "role", Encode.string "user" )
                    :: ( "content", Encode.string user.content )
                    :: (if List.isEmpty user.images then
                            []

                        else
                            [ ( "images", Encode.list (Base64.fromBytes >> Encode.string) user.images ) ]
                       )
                )

        Assistant answer ->
            Encode.object
                (List.concat
                    [ [ ( "role", Encode.string "assistant" )
                      , ( "content", Encode.string answer.content )
                      ]
                    , if String.isEmpty answer.thinking then
                        []

                      else
                        [ ( "thinking", Encode.string answer.thinking ) ]
                    , if List.isEmpty answer.calls then
                        []

                      else
                        [ ( "tool_calls", Encode.list identity (List.indexedMap encodeCall answer.calls) ) ]
                    ]
                )

        ToolResult result ->
            Encode.object
                [ ( "role", Encode.string "tool" )
                , ( "tool_name", Encode.string result.name )
                , ( "content", Encode.string result.content )
                ]


encodeCall : Int -> Call -> Encode.Value
encodeCall index call =
    Encode.object
        [ ( "type", Encode.string "function" )
        , ( "function"
          , Encode.object
                [ ( "index", Encode.int index )
                , ( "name", Encode.string call.name )
                , ( "arguments", call.arguments )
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



-- SEND


{-| A finished reply: the assistant's message, why generation stopped and
how long it took.
-}
type alias Reply =
    { message : Answer
    , reason : Reason
    , metrics : Metrics
    }


{-| `Truncated` hit `NumPredict` or the context length (`"length"`).
-}
type Reason
    = Stopped
    | Truncated
    | Other String


{-| Durations in nanoseconds. `prompt.cached` of the `prompt.count` tokens
came from the cache; `prompt.duration` is for the rest.
-}
type alias Metrics =
    { total : Int
    , load : Int
    , prompt : { count : Int, cached : Int, duration : Int }
    , eval : { count : Int, duration : Int }
    }


{-| Ask for the whole reply at once (`"stream": false`).
-}
send : Client.Config -> Request -> (Result Client.Error Reply -> msg) -> Cmd msg
send config req toMsg =
    Client.post config
        "/api/chat"
        (Http.jsonBody (Encode.object (( "stream", Encode.bool False ) :: fields req)))
        (Client.expectJson toMsg decoder)


{-| Decodes a non-streamed response, which is also the shape of a stream's
last (`"done": true`) line.
-}
decoder : Decode.Decoder Reply
decoder =
    Decode.map3 Reply
        (Decode.field "message" answerDecoder)
        (Decode.field "done_reason" (Decode.map reason Decode.string))
        metricsDecoder


reason : String -> Reason
reason name =
    case name of
        "stop" ->
            Stopped

        "length" ->
            Truncated

        _ ->
            Other name


answerDecoder : Decode.Decoder Answer
answerDecoder =
    Decode.map3 Answer
        (optional "content" Decode.string "")
        (optional "thinking" Decode.string "")
        (optional "tool_calls" (Decode.list callDecoder) [])


callDecoder : Decode.Decoder Call
callDecoder =
    Decode.field "function"
        (Decode.map2 Call
            (Decode.field "name" Decode.string)
            (optional "arguments" Decode.value (Encode.object []))
        )


metricsDecoder : Decode.Decoder Metrics
metricsDecoder =
    Decode.map4 Metrics
        (count "total_duration")
        (count "load_duration")
        (Decode.map3 (\n cached duration -> { count = n, cached = cached, duration = duration })
            (count "prompt_eval_count")
            (count "prompt_eval_cached_count")
            (count "prompt_eval_duration")
        )
        (Decode.map2 (\n duration -> { count = n, duration = duration })
            (count "eval_count")
            (count "eval_duration")
        )


{-| The server leaves out zero metrics.
-}
count : String -> Decode.Decoder Int
count name =
    optional name Decode.int 0


optional : String -> Decode.Decoder a -> a -> Decode.Decoder a
optional name valueDecoder default =
    Decode.oneOf
        [ Decode.field name (Decode.nullable valueDecoder)
            |> Decode.map (Maybe.withDefault default)
        , Decode.succeed default
        ]



-- STREAM


{-| Start streaming a reply, tagged with the caller's stream `id`. `out` is
the app's outgoing port.
-}
stream : (Encode.Value -> cmd) -> Client.Config -> String -> Request -> cmd
stream out config id req =
    Stream.start out
        config
        { id = id
        , path = "/api/chat"
        , body = Encode.object (( "stream", Encode.bool True ) :: fields req)
        }


{-| A streamed reply. `Streaming` holds what arrived so far, to render while
it grows; only a stream that got its `"done": true` line is `Finished`.
`Failed` keeps what arrived before the error.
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


{-| Fold in one `Stream.Line`. Lines after the end change nothing.
-}
step : String -> Progress -> Progress
step line progress =
    case progress of
        Streaming partial ->
            case chunk line of
                Delta delta ->
                    Streaming (append partial delta)

                Done reply ->
                    Finished { reply | message = append partial reply.message }

                Error error ->
                    Failed { error = error, partial = partial }

        _ ->
            progress


{-| The stream ended (`Stream.Ended`). Still `Streaming` means it never sent
`"done": true`: the reply is incomplete.
-}
end : Progress -> Progress
end progress =
    case progress of
        Streaming partial ->
            Failed { error = Client.BadBody "the stream ended before its \"done\": true line", partial = partial }

        _ ->
            progress


append : Answer -> Answer -> Answer
append before after =
    { content = before.content ++ after.content
    , thinking = before.thinking ++ after.thinking
    , calls = before.calls ++ after.calls
    }


{-| One NDJSON line of a stream. `Delta` is a piece of the message, `Done`
the last line (whose message is usually empty), `Error` an `{"error": …}`
line or one that doesn't decode.
-}
type Chunk
    = Delta Answer
    | Done Reply
    | Error Client.Error


{-| Decode one line. `step` does this for you; use it to react to single
lines (say, the first `thinking` delta).
-}
chunk : String -> Chunk
chunk line =
    case Decode.decodeString chunkDecoder line of
        Ok parsed ->
            parsed

        Err error ->
            Error (Client.BadBody (Decode.errorToString error))


{-| An error line arrives after a `200 OK`, so its `status` is 200.
-}
chunkDecoder : Decode.Decoder Chunk
chunkDecoder =
    Decode.oneOf
        [ Client.errorDecoder
            |> Decode.map (\message -> Error (Client.BadStatus { status = 200, message = message }))
        , Decode.field "done" Decode.bool
            |> Decode.andThen
                (\done ->
                    if done then
                        Decode.map Done decoder

                    else
                        Decode.map Delta (Decode.field "message" answerDecoder)
                )
        ]
