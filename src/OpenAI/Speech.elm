module OpenAI.Speech exposing (Format(..), Input, Problem(..), Request, encode, input, speak)

{-| Text to speech through `POST /v1/audio/speech`, for speech models
(`gpt-4o-mini-tts`, `tts-1`, …).

The server streams the audio as it is generated; `speak` waits for all of it.
Audio is 16-bit, mono, 24 kHz.

-}

import Bytes
import Http
import Json.Encode as Encode
import OpenAI.Client as Client


{-| `voice` is one of the API's voices, such as `"alloy"`.
-}
type alias Request =
    { model : String
    , input : Input
    , voice : String
    , format : Format
    }


{-| `Pcm` is raw little-endian samples with no header.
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


{-| Characters are Unicode code points, so an emoji is one.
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
        [ ( "model", Encode.string request.model )
        , ( "input", Encode.string text )
        , ( "voice", Encode.string request.voice )
        , ( "response_format"
          , Encode.string
                (case request.format of
                    Wav ->
                        "wav"

                    Pcm ->
                        "pcm"
                )
          )
        ]


speak : Client.Config -> Request -> (Result Client.Error Bytes.Bytes -> msg) -> Cmd msg
speak config request toMsg =
    Client.post config "/v1/audio/speech" (Http.jsonBody (encode request)) (Client.expectBytes toMsg)
