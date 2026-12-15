module InteropDefinitions exposing (Flags, FromElm(..), ToElm(..), interop)

import Base64
import Bytes
import Json.Decode
import Ollama.Stream
import Theme
import TsJson.Decode as TsDecode
import TsJson.Encode as TsEncode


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
    | WriteLocalStorage { key : String, value : String }
    | OpenSocket { url : String }
    | SendSocket { socket : Json.Decode.Value, frames : List Bytes.Bytes }
    | CloseSocket Json.Decode.Value
    | OpenDatabase { name : String }
    | ReadDatabase Json.Decode.Value
    | WriteDatabase { db : Json.Decode.Value, entries : List { key : String, value : Maybe String } }
    | StreamOllama Json.Decode.Value -- an `Ollama.Stream` message, for `ollama` in src/ollama.ts


fromElm : TsEncode.Encoder FromElm
fromElm =
    TsEncode.union
        (\vRead vWrite vOpen vSend vClose vOpenDb vReadDb vWriteDb vOllama value ->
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

                StreamOllama message ->
                    vOllama message
        )
        |> TsEncode.variantTagged "ReadLocalStorage"
            (TsEncode.object [ TsEncode.required "key" identity TsEncode.string ])
        |> TsEncode.variantTagged "WriteLocalStorage"
            (TsEncode.object
                [ TsEncode.required "key" .key TsEncode.string
                , TsEncode.required "value" .value TsEncode.string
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
        |> TsEncode.variantTagged "StreamOllama"
            (TsEncode.object [ TsEncode.required "message" identity TsEncode.value ])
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
    | OllamaEvent Ollama.Stream.Event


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
        , ( "OllamaEvent"
          , TsDecode.field "event" TsDecode.value
                |> TsDecode.andThen
                    (TsDecode.andThenInit
                        (\event ->
                            case Json.Decode.decodeValue Ollama.Stream.decoder event of
                                Ok decoded ->
                                    TsDecode.succeed (OllamaEvent decoded)

                                Err error ->
                                    TsDecode.fail (Json.Decode.errorToString error)
                        )
                    )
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
    }


{-| `seed` is at least 32 bytes from `crypto.getRandomValues`, for `Drbg`.
-}
flags : TsDecode.Decoder Flags
flags =
    TsDecode.map2 Flags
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
