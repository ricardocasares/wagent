module OpenAI.Stream exposing (Event(..), abort, decoder, start)

{-| Streamed responses (server-sent events) over a port. elm/http only hands Elm a whole
body, so `src/openai.ts` does the `fetch`, splits the body into lines and
sends each one back; this module is the Elm half of that protocol.

Both halves take the port from the app, so they work with any port setup:

    -- Elm: `send` is any `Json.Encode.Value -> cmd`, e.g. an outgoing port
    Stream.start send config { id = "1", path = "/v1/chat/completions", body = body }

    // TS: hand each message to the wrapper with the port's `send`
    app.ports.openaiOut.subscribe((msg) => openai(msg, app.ports.openaiIn.send));

Every `Start` gets `Started` (with the `AbortController`, kept in Elm as an
opaque value), then `Line`s, then exactly one of `Ended`, `Aborted` or
`Failed`. `abort` stops a stream: its reply is that stream's `Aborted`, and no
`Line` follows it. Aborting a stream that already ended does nothing. An
`abort` whose `controller` is not an `AbortController` stops nothing and gets a
`Failed` (as a `NetworkError`) for its `id`: drop the stream on its first
`Ended`, `Aborted` or `Failed`, and ignore anything else for that `id`.

Lines are those of the event stream (`data: …`): decoding them is up to the
endpoint module (`OpenAI.Chat`), as is noticing an error among them, or a stream
that ended before its reply did.

-}

import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Client as Client


type Event
    = Started { id : String, controller : Decode.Value }
    | Line { id : String, line : String }
    | Ended { id : String }
    | Aborted { id : String }
    | Failed { id : String, error : Client.Error }


{-| Ask TS to `POST` `body` to `path` and stream the response back, tagged with
`id` (the caller's, to tell concurrent streams apart).
-}
start : (Encode.Value -> cmd) -> Client.Config -> { id : String, path : String, body : Encode.Value } -> cmd
start send config request =
    send
        (Encode.object
            [ ( "tag", Encode.string "Start" )
            , ( "id", Encode.string request.id )
            , ( "url", Encode.string (config.url ++ request.path) )
            , ( "headers", Encode.object (List.map (Tuple.mapSecond Encode.string) (Client.headers config)) )
            , ( "body", request.body )
            ]
        )


{-| Stop a stream, given what its `Started` carried. The `id` only labels the
reply when `controller` is not an `AbortController`.
-}
abort : (Encode.Value -> cmd) -> { id : String, controller : Decode.Value } -> cmd
abort send stream =
    send
        (Encode.object
            [ ( "tag", Encode.string "Abort" )
            , ( "id", Encode.string stream.id )
            , ( "controller", stream.controller )
            ]
        )


{-| Decodes what TS sends back. A `Failed` with a `status` got an HTTP error
response (its body is in `error`); without one, the connection failed, before
or during the response.
-}
decoder : Decode.Decoder Event
decoder =
    Decode.field "tag" Decode.string
        |> Decode.andThen
            (\tag ->
                case tag of
                    "Started" ->
                        Decode.map2 (\id controller -> Started { id = id, controller = controller })
                            (Decode.field "id" Decode.string)
                            (Decode.field "controller" Decode.value)

                    "Line" ->
                        Decode.map2 (\id line -> Line { id = id, line = line })
                            (Decode.field "id" Decode.string)
                            (Decode.field "line" Decode.string)

                    "Ended" ->
                        Decode.map (\id -> Ended { id = id }) (Decode.field "id" Decode.string)

                    "Aborted" ->
                        Decode.map (\id -> Aborted { id = id }) (Decode.field "id" Decode.string)

                    "Failed" ->
                        Decode.map3 (\id status error -> Failed { id = id, error = failure status error })
                            (Decode.field "id" Decode.string)
                            (Decode.field "status" (Decode.nullable Decode.int))
                            (Decode.field "error" Decode.string)

                    _ ->
                        Decode.fail ("unknown stream event " ++ tag)
            )


failure : Maybe Int -> String -> Client.Error
failure status error =
    case status of
        Just code ->
            Client.BadStatus
                { status = code
                , message = Decode.decodeString Client.errorDecoder error |> Result.withDefault error
                }

        Nothing ->
            Client.NetworkError
