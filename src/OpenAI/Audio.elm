module OpenAI.Audio exposing (Request, decoder, fields, transcribe)

{-| Speech to text through `POST /v1/audio/transcriptions`, for transcription
models (`gpt-4o-transcribe`, `whisper-1`, …).

Only the `json` response format is used: `text` carries the same transcript
without the wrapper. Streaming isn't covered.

-}

import Bytes
import Http
import Json.Decode as Decode
import OpenAI.Client as Client


{-| `audio` is a WAV file of up to 25 MB. `language` is an ISO 639-1 code such as
`"fr"`; without one the model detects it. `prompt` guides the model's style or
spelling. `temperature` defaults to 0 on the server.
-}
type alias Request =
    { model : String
    , audio : Bytes.Bytes
    , language : Maybe String
    , prompt : Maybe String
    , temperature : Maybe Float
    }


{-| The form fields sent next to the `file` part, in order.
-}
fields : Request -> List ( String, String )
fields request =
    [ Just ( "model", request.model )
    , Just ( "response_format", "json" )
    , Maybe.map (Tuple.pair "language") request.language
    , Maybe.map (Tuple.pair "prompt") request.prompt
    , Maybe.map (String.fromFloat >> Tuple.pair "temperature") request.temperature
    ]
        |> List.filterMap identity


{-| The transcript in a `json` response: `{"text": "…"}`.
-}
decoder : Decode.Decoder String
decoder =
    Decode.field "text" Decode.string


transcribe : Client.Config -> Request -> (Result Client.Error String -> msg) -> Cmd msg
transcribe config request toMsg =
    Client.post config
        "/v1/audio/transcriptions"
        (Http.multipartBody
            (List.map (\( name, value ) -> Http.stringPart name value) (fields request)
                ++ [ Http.bytesPart "file" "audio/wav" request.audio ]
            )
        )
        (Client.expectJson toMsg decoder)
