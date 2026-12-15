module Ollama.Speech exposing (Format(..), Input, Problem(..), Request, encode, input, speak)

{-| Text to speech through the OpenAI-compatible `POST /v1/audio/speech`, for
speech models (`phonon`, …).

The server streams the audio as it is generated; `speak` waits for all of it.
Audio is 16-bit, mono, 24 kHz. Speed, `instructions` and other formats are
rejected by the server, so they can't be expressed here.

-}

import Bytes
import Http
import Json.Encode as Encode
import Ollama.Client as Client


{-| `voice` is one of the model's voices (`voices` in `/api/show`, such as
`"Zoey"`), in any case and with or without accents; `Nothing` is the model's
`default` voice. An unknown voice is a 400 that lists the available ones.
-}
type alias Request =
    { model : String
    , input : Input
    , voice : Maybe String
    , format : Format
    }


{-| `Wav` has its size fields set to the maximum, because the server writes the
header before it knows the length. `Pcm` is raw little-endian samples with no
header.
-}
type Format
    = Wav
    | Pcm


{-| Text the server accepts: not blank and at most 4,096 characters.
-}
type Input
    = Input String


type Problem
    = Blank
    | TooLong


{-| Characters are Unicode code points, as the server counts them, so an emoji
is one. Longer text has to be split (`ollama run` splits at paragraph and
sentence breaks).
-}
input : String -> Result Problem Input
input text =
    if String.isEmpty (String.trim text) then
        Err Blank

    else if String.foldl (\_ count -> count + 1) 0 text > 4096 then
        Err TooLong

    else
        Ok (Input text)


encode : Request -> Encode.Value
encode request =
    let
        (Input text) =
            request.input
    in
    Encode.object
        ([ Just ( "model", Encode.string request.model )
         , Just ( "input", Encode.string text )
         , Maybe.map (Encode.string >> Tuple.pair "voice") request.voice
         , Just
            ( "response_format"
            , Encode.string
                (case request.format of
                    Wav ->
                        "wav"

                    Pcm ->
                        "pcm"
                )
            )
         ]
            |> List.filterMap identity
        )


speak : Client.Config -> Request -> (Result Client.Error Bytes.Bytes -> msg) -> Cmd msg
speak config request toMsg =
    Client.post config "/v1/audio/speech" (Http.jsonBody (encode request)) (Client.expectBytes toMsg)
