module InteropDefinitions exposing (Decoded, Flags, FromElm(..), ToElm(..), interop)

import Base64
import Bytes
import Json.Decode
import OpenAI.Stream
import Theme
import Time
import TsJson.Decode as TsDecode
import TsJson.Encode as TsEncode
import When


interop :
    { toElm : TsDecode.Decoder ToElm
    , fromElm : TsEncode.Encoder FromElm
    , flags : TsDecode.Decoder Flags
    }
interop =
    { toElm = toElm
    , fromElm = fromElm
    , flags = flags
    }



-- Messages Elm sends out to TypeScript


type FromElm
    = ReadLocalStorage String
    | WriteLocalStorage { key : String, value : Maybe String } -- `Nothing` deletes it
    | OpenSocket { url : String }
    | SendSocket { socket : Json.Decode.Value, frames : List Bytes.Bytes }
    | CloseSocket Json.Decode.Value
    | OpenDatabase { name : String }
    | ReadDatabase Json.Decode.Value
    | WriteDatabase { db : Json.Decode.Value, entries : List { key : String, value : Maybe String } }
    | Fetch OpenAI.Stream.Request
    | AbortFetch Json.Decode.Value
    | DecodeMedia { key : String, video : Bool, data : Bytes.Bytes }
    | EncodeVoice { id : Int, pcm : Bytes.Bytes } -- 16-bit, mono, 24 kHz, as `OpenAI.Speech` gives it


fromElm : TsEncode.Encoder FromElm
fromElm =
    TsEncode.union
        (\vRead vWrite vOpen vSend vClose vOpenDb vReadDb vWriteDb vFetch vAbort vDecode vVoice value ->
            case value of
                ReadLocalStorage key ->
                    vRead key

                WriteLocalStorage entry ->
                    vWrite entry

                OpenSocket request ->
                    vOpen request

                SendSocket message ->
                    vSend message

                CloseSocket socket ->
                    vClose socket

                OpenDatabase request ->
                    vOpenDb request

                ReadDatabase db ->
                    vReadDb db

                WriteDatabase request ->
                    vWriteDb request

                Fetch request ->
                    vFetch request

                AbortFetch controller ->
                    vAbort controller

                DecodeMedia file ->
                    vDecode file

                EncodeVoice speech ->
                    vVoice speech
        )
        |> TsEncode.variantTagged "ReadLocalStorage"
            (TsEncode.object [ TsEncode.required "key" identity TsEncode.string ])
        |> TsEncode.variantTagged "WriteLocalStorage"
            (TsEncode.object
                [ TsEncode.required "key" .key TsEncode.string
                , TsEncode.required "value" .value (TsEncode.maybe TsEncode.string)
                ]
            )
        |> TsEncode.variantTagged "OpenSocket"
            (TsEncode.object [ TsEncode.required "url" .url TsEncode.string ])
        |> TsEncode.variantTagged "SendSocket"
            (TsEncode.object
                [ TsEncode.required "socket" .socket TsEncode.value
                , TsEncode.required "frames" .frames (TsEncode.list bytesEncoder)
                ]
            )
        |> TsEncode.variantTagged "CloseSocket"
            (TsEncode.object [ TsEncode.required "socket" identity TsEncode.value ])
        |> TsEncode.variantTagged "OpenDatabase"
            (TsEncode.object [ TsEncode.required "name" .name TsEncode.string ])
        |> TsEncode.variantTagged "ReadDatabase"
            (TsEncode.object [ TsEncode.required "db" identity TsEncode.value ])
        |> TsEncode.variantTagged "WriteDatabase"
            (TsEncode.object
                [ TsEncode.required "db" .db TsEncode.value
                , TsEncode.required "entries"
                    .entries
                    (TsEncode.list
                        (TsEncode.object
                            [ TsEncode.required "key" .key TsEncode.string
                            , TsEncode.required "value" .value (TsEncode.maybe TsEncode.string)
                            ]
                        )
                    )
                ]
            )
        |> TsEncode.variantTagged "Fetch"
            (TsEncode.object
                [ TsEncode.required "id" .id TsEncode.string
                , TsEncode.required "url" .url TsEncode.string
                , TsEncode.required "method" .method TsEncode.string
                , TsEncode.required "headers" .headers (TsEncode.list (TsEncode.tuple TsEncode.string TsEncode.string))
                , TsEncode.required "body" .body TsEncode.string
                ]
            )
        |> TsEncode.variantTagged "AbortFetch"
            (TsEncode.object [ TsEncode.required "controller" identity TsEncode.value ])
        |> TsEncode.variantTagged "DecodeMedia"
            (TsEncode.object
                [ TsEncode.required "key" .key TsEncode.string
                , TsEncode.required "video" .video TsEncode.bool
                , TsEncode.required "data" .data bytesEncoder
                ]
            )
        |> TsEncode.variantTagged "EncodeVoice"
            (TsEncode.object
                [ TsEncode.required "id" .id TsEncode.int
                , TsEncode.required "pcm" .pcm bytesEncoder
                ]
            )
        |> TsEncode.buildUnion



-- Messages TypeScript sends into Elm


type ToElm
    = SystemColorSchemeChanged Theme.ColorScheme
    | LocalStorageReadOk { key : String, value : Maybe String }
    | LocalStorageReadErr { key : String, error : String }
    | LocalStorageWriteOk { key : String }
    | LocalStorageWriteErr { key : String, error : String }
    | SocketOpenOk { socket : Json.Decode.Value }
    | SocketOpenErr { error : String }
    | SocketSendOk
    | SocketSendErr { error : String }
    | SocketCloseOk
    | SocketCloseErr { error : String }
    | SocketMessage Bytes.Bytes
    | SocketClosed { code : Int, reason : String }
    | DatabaseOpenOk { db : Json.Decode.Value }
    | DatabaseOpenErr { error : String }
    | DatabaseReadOk { entries : List { key : String, value : String } }
    | DatabaseReadErr { error : String }
    | DatabaseWriteOk
    | DatabaseWriteErr { error : String }
    | FetchStarted { id : String, controller : Json.Decode.Value } -- then a response, its text in chunks and `FetchOk`, or `FetchErr` at any point
    | FetchResponse { id : String, status : Int }
    | FetchChunk { id : String, text : String }
    | FetchOk { id : String }
    | FetchErr { id : String, error : String }
    | FetchAbortOk
    | FetchAbortErr { error : String }
    | MediaDecodeOk { key : String, media : Decoded }
    | MediaDecodeErr { key : String, error : String }
    | VoiceEncodeOk { id : Int, packets : List Bytes.Bytes, waveform : Bytes.Bytes } -- Opus, 20 ms each
    | VoiceEncodeErr { id : Int, error : String }


{-| What models can take in of a video or an audio file: JPEG stills spread
over a video, and the sound as WAV, unless there is none to hear.
-}
type alias Decoded =
    { seconds : Float, frames : List Bytes.Bytes, audio : Maybe Bytes.Bytes }


toElm : TsDecode.Decoder ToElm
toElm =
    TsDecode.discriminatedUnion "tag"
        [ ( "SystemColorSchemeChanged", TsDecode.map SystemColorSchemeChanged (TsDecode.field "scheme" colorScheme) )
        , ( "LocalStorageReadOk"
          , TsDecode.map2 (\key value -> LocalStorageReadOk { key = key, value = value })
                (TsDecode.field "key" TsDecode.string)
                (TsDecode.field "value" (TsDecode.nullable TsDecode.string))
          )
        , ( "LocalStorageReadErr"
          , TsDecode.map2 (\key error -> LocalStorageReadErr { key = key, error = error })
                (TsDecode.field "key" TsDecode.string)
                (TsDecode.field "error" TsDecode.string)
          )
        , ( "LocalStorageWriteOk"
          , TsDecode.map (\key -> LocalStorageWriteOk { key = key })
                (TsDecode.field "key" TsDecode.string)
          )
        , ( "LocalStorageWriteErr"
          , TsDecode.map2 (\key error -> LocalStorageWriteErr { key = key, error = error })
                (TsDecode.field "key" TsDecode.string)
                (TsDecode.field "error" TsDecode.string)
          )
        , ( "SocketOpenOk", TsDecode.map (\socket -> SocketOpenOk { socket = socket }) (TsDecode.field "socket" TsDecode.value) )
        , ( "SocketOpenErr", TsDecode.map (\error -> SocketOpenErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "SocketSendOk", TsDecode.succeed SocketSendOk )
        , ( "SocketSendErr", TsDecode.map (\error -> SocketSendErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "SocketCloseOk", TsDecode.succeed SocketCloseOk )
        , ( "SocketCloseErr", TsDecode.map (\error -> SocketCloseErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "SocketMessage", TsDecode.map SocketMessage (TsDecode.field "data" bytesDecoder) )
        , ( "DatabaseOpenOk", TsDecode.map (\db -> DatabaseOpenOk { db = db }) (TsDecode.field "db" TsDecode.value) )
        , ( "DatabaseOpenErr", TsDecode.map (\error -> DatabaseOpenErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "DatabaseReadOk"
          , TsDecode.map (\entries -> DatabaseReadOk { entries = entries })
                (TsDecode.field "entries"
                    (TsDecode.list
                        (TsDecode.map2 (\key value -> { key = key, value = value })
                            (TsDecode.field "key" TsDecode.string)
                            (TsDecode.field "value" TsDecode.string)
                        )
                    )
                )
          )
        , ( "DatabaseReadErr", TsDecode.map (\error -> DatabaseReadErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "DatabaseWriteOk", TsDecode.succeed DatabaseWriteOk )
        , ( "DatabaseWriteErr", TsDecode.map (\error -> DatabaseWriteErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "FetchStarted"
          , TsDecode.map2 (\id controller -> FetchStarted { id = id, controller = controller })
                (TsDecode.field "id" TsDecode.string)
                (TsDecode.field "controller" TsDecode.value)
          )
        , ( "FetchResponse"
          , TsDecode.map2 (\id status -> FetchResponse { id = id, status = status })
                (TsDecode.field "id" TsDecode.string)
                (TsDecode.field "status" TsDecode.int)
          )
        , ( "FetchChunk"
          , TsDecode.map2 (\id text -> FetchChunk { id = id, text = text })
                (TsDecode.field "id" TsDecode.string)
                (TsDecode.field "text" TsDecode.string)
          )
        , ( "FetchOk", TsDecode.map (\id -> FetchOk { id = id }) (TsDecode.field "id" TsDecode.string) )
        , ( "FetchErr"
          , TsDecode.map2 (\id error -> FetchErr { id = id, error = error })
                (TsDecode.field "id" TsDecode.string)
                (TsDecode.field "error" TsDecode.string)
          )
        , ( "FetchAbortOk", TsDecode.succeed FetchAbortOk )
        , ( "FetchAbortErr", TsDecode.map (\error -> FetchAbortErr { error = error }) (TsDecode.field "error" TsDecode.string) )
        , ( "MediaDecodeOk"
          , TsDecode.map2 (\key media -> MediaDecodeOk { key = key, media = media })
                (TsDecode.field "key" TsDecode.string)
                (TsDecode.map3 Decoded
                    (TsDecode.field "seconds" TsDecode.float)
                    (TsDecode.field "frames" (TsDecode.list bytesDecoder))
                    (TsDecode.field "audio" (TsDecode.nullable bytesDecoder))
                )
          )
        , ( "MediaDecodeErr"
          , TsDecode.map2 (\key error -> MediaDecodeErr { key = key, error = error })
                (TsDecode.field "key" TsDecode.string)
                (TsDecode.field "error" TsDecode.string)
          )
        , ( "VoiceEncodeOk"
          , TsDecode.map3 (\id packets waveform -> VoiceEncodeOk { id = id, packets = packets, waveform = waveform })
                (TsDecode.field "id" TsDecode.int)
                (TsDecode.field "packets" (TsDecode.list bytesDecoder))
                (TsDecode.field "waveform" bytesDecoder)
          )
        , ( "VoiceEncodeErr"
          , TsDecode.map2 (\id error -> VoiceEncodeErr { id = id, error = error })
                (TsDecode.field "id" TsDecode.int)
                (TsDecode.field "error" TsDecode.string)
          )
        , ( "SocketClosed"
          , TsDecode.map2 (\code reason -> SocketClosed { code = code, reason = reason })
                (TsDecode.field "code" TsDecode.int)
                (TsDecode.field "reason" TsDecode.string)
          )
        ]



-- Flags passed on init


type alias Flags =
    { scheme : Theme.ColorScheme
    , seed : Bytes.Bytes
    , clock : When.Clock
    }


{-| `seed` is at least 32 bytes from `crypto.getRandomValues`, for `Drbg`.
-}
flags : TsDecode.Decoder Flags
flags =
    TsDecode.map3 Flags
        (TsDecode.field "scheme" colorScheme)
        (TsDecode.field "seed" bytesDecoder
            |> TsDecode.andThen
                (TsDecode.andThenInit
                    (\seed ->
                        if Bytes.width seed >= 32 then
                            TsDecode.succeed seed

                        else
                            TsDecode.fail "seed must be at least 32 bytes"
                    )
                )
        )
        (TsDecode.map2 When.Clock
            (TsDecode.field "zone" zone)
            (TsDecode.field "now" (TsDecode.map Time.millisToPosix TsDecode.int))
        )


{-| The UTC offset in minutes before any era, then the eras, latest first:
from which minute since the epoch, and with which offset. `Time.here` only
has today's offset, which is an hour off across a daylight saving change.
-}
zone : TsDecode.Decoder Time.Zone
zone =
    TsDecode.map2 Time.customZone
        (TsDecode.field "offset" TsDecode.int)
        (TsDecode.field "eras"
            (TsDecode.list
                (TsDecode.map2 (\start offset -> { start = start, offset = offset })
                    (TsDecode.field "start" TsDecode.int)
                    (TsDecode.field "offset" TsDecode.int)
                )
            )
        )



-- Shared decoders


colorScheme : TsDecode.Decoder Theme.ColorScheme
colorScheme =
    TsDecode.stringUnion
        [ ( "Light", Theme.Light )
        , ( "Dark", Theme.Dark )
        ]


{-| Binary data crosses the ports as base64.
-}
bytesDecoder : TsDecode.Decoder Bytes.Bytes
bytesDecoder =
    TsDecode.string
        |> TsDecode.andThen
            (TsDecode.andThenInit
                (\encoded ->
                    case Base64.toBytes encoded of
                        Just data ->
                            TsDecode.succeed data

                        Nothing ->
                            TsDecode.fail "invalid base64"
                )
            )


bytesEncoder : TsEncode.Encoder Bytes.Bytes
bytesEncoder =
    TsEncode.string |> TsEncode.map Base64.fromBytes
