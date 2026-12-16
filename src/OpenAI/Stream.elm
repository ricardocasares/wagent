module OpenAI.Stream exposing (Request, Stream, end, open, read, request, respond)

{-| Streamed responses (server-sent events). elm/http only hands Elm a whole
body, so the app does the request through a port to `fetch`, which sends the
response back as it arrives. This module makes the request and makes sense of
the response: the app keeps a `Stream` in its model, tells it the status with
`respond`, gets lines out of each piece of text with `read`, and the last one,
or why the server refused, with `end`.

Lines are those of the event stream (`data: …`): decoding them is up to the
endpoint module (`OpenAI.Chat`), as is noticing an error among them, or a stream
that ended before its reply did.

-}

import Json.Encode as Encode
import OpenAI.Client as Client


{-| What `fetch` needs to know. `id` is the caller's, to tell concurrent
streams apart.
-}
type alias Request =
    { id : String
    , url : String
    , method : String
    , headers : List ( String, String )
    , body : String
    }


request : Client.Config -> { id : String, path : String, body : Encode.Value } -> Request
request config { id, path, body } =
    { id = id
    , url = config.url ++ path
    , method = "POST"
    , headers = ( "Content-Type", "application/json" ) :: Client.headers config
    , body = Encode.encode 0 body
    }


{-| A response on its way. `Lines` holds the line that hasn't ended yet, and
`Refused` what came of an error response's body.
-}
type Stream
    = Lines String
    | Refused Int String


{-| A stream that has received nothing yet.
-}
open : Stream
open =
    Lines ""


{-| The response's HTTP status, which comes before its text.
-}
respond : Int -> Stream
respond status =
    if status >= 200 && status < 300 then
        open

    else
        Refused status ""


{-| Take in a piece of the body: the lines it completes, without the empty ones
between events.
-}
read : String -> Stream -> ( Stream, List String )
read text stream =
    case stream of
        Lines rest ->
            case List.reverse (String.split "\n" (rest ++ text)) of
                unterminated :: complete ->
                    ( Lines unterminated, List.reverse complete |> List.filterMap line )

                [] ->
                    ( stream, [] )

        Refused status body ->
            ( Refused status (body ++ text), [] )


{-| The body is complete: its last line, if it didn't end in a line break, or
the server's error.
-}
end : Stream -> Result Client.Error (List String)
end stream =
    case stream of
        Lines rest ->
            Ok (List.filterMap line [ rest ])

        Refused status body ->
            Err (Client.badStatus status body)


line : String -> Maybe String
line raw =
    let
        text =
            if String.endsWith "\u{000D}" raw then
                String.dropRight 1 raw

            else
                raw
    in
    if text == "" then
        Nothing

    else
        Just text
