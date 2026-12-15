module WhatsApp.Message exposing
    ( Message, Body(..), Distribution
    , decode, text, deviceSent, distribution
    , pad, unpad, id
    , MediaMessage, Kind(..), kindToString, media
    , History
    )

{-| The end-to-end `Message` protobuf (`WAProto.proto`): the parts this client
shows and sends, and the padding around it.

@docs Message, Body, Distribution
@docs decode, text, deviceSent, distribution
@docs pad, unpad, id
@docs MediaMessage, Kind, kindToString, media
@docs History

-}

import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode
import Protobuf.Types.Int64 as Int64
import WhatsApp.MediaCrypto as MediaCrypto


{-| A decrypted message: what it says, the chat it was for when it is a copy
of one we sent from another device, and the group sender key it carries.
-}
type alias Message =
    { body : Body
    , destination : Maybe String
    , distribution : Maybe Distribution
    , history : Maybe History
    }


type Body
    = Text String
    | Media MediaMessage
    | Reaction String
    | Unsupported


{-| A `SenderKeyDistributionMessage`: the sender's key for a group.
-}
type alias Distribution =
    { groupId : String, bytes : Bytes.Bytes }



-- DECODING


{-| The fields of one `Message` level. Wrappers (`ephemeralMessage`,
`viewOnceMessage`, `deviceSentMessage`, …) nest another level.
-}
type Raw
    = Raw
        { conversation : Maybe String
        , extendedText : Maybe String
        , media : Maybe MediaMessage
        , history : Maybe History
        , reaction : Maybe String
        , distribution : Maybe Distribution
        , destination : Maybe String
        , inner : Maybe Raw
        }


emptyRaw : Raw
emptyRaw =
    Raw { conversation = Nothing, extendedText = Nothing, media = Nothing, history = Nothing, reaction = Nothing, distribution = Nothing, destination = Nothing, inner = Nothing }


rawDecoder : Decode.Decoder Raw
rawDecoder =
    let
        update f (Raw r) =
            Raw (f r)

        wrapper =
            Decode.message Nothing [ Decode.optional 1 (Decode.map Just (Decode.lazy (\_ -> rawDecoder))) always ]

        deviceSentDecoder =
            Decode.message { destination = Nothing, message = Nothing }
                [ Decode.optional 1 (Decode.map Just Decode.string) (\v r -> { r | destination = v })
                , Decode.optional 2 (Decode.map Just (Decode.lazy (\_ -> rawDecoder))) (\v r -> { r | message = v })
                ]

        distributionDecoder =
            Decode.message { groupId = Nothing, bytes = Nothing }
                [ Decode.optional 1 (Decode.map Just Decode.string) (\v r -> { r | groupId = v })
                , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | bytes = v })
                ]
                |> Decode.map (\r -> Maybe.map2 Distribution r.groupId r.bytes)

        wrapped field =
            Decode.optional field wrapper (\v -> update (\r -> { r | inner = orElse r.inner v }))
    in
    Decode.message emptyRaw
        [ Decode.optional 1 Decode.string (\v -> update (\r -> { r | conversation = Just v }))
        , Decode.optional 2 distributionDecoder (\v -> update (\r -> { r | distribution = v }))
        , Decode.optional 3 (mediaDecoder Image) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 6 (Decode.message Nothing [ Decode.optional 1 (Decode.map Just Decode.string) always ]) (\v -> update (\r -> { r | extendedText = v }))
        , Decode.optional 7 (mediaDecoder Document) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 8 (mediaDecoder Audio) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 9 (mediaDecoder Video) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 12 protocolDecoder (\v -> update (\r -> { r | history = v }))
        , Decode.optional 26 (mediaDecoder Sticker) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 31 deviceSentDecoder (\v -> update (\r -> { r | destination = v.destination, inner = orElse r.inner v.message }))
        , wrapped 37
        , wrapped 40
        , Decode.optional 46 (Decode.message Nothing [ Decode.optional 2 (Decode.map Just Decode.string) always ]) (\v -> update (\r -> { r | reaction = v }))
        , wrapped 53
        , wrapped 55
        , wrapped 58
        , Decode.optional 66 (mediaDecoder Video) (\v -> update (\r -> { r | media = Just v }))
        ]


orElse : Maybe a -> Maybe a -> Maybe a
orElse current new =
    case new of
        Just _ ->
            new

        Nothing ->
            current


{-| Decodes an (unpadded) `Message`, looking through wrappers for what it
says.
-}
decode : Bytes.Bytes -> Maybe Message
decode bytes =
    Decode.decode rawDecoder bytes
        |> Maybe.map
            (\raw ->
                { body = body raw
                , destination = destinationOf raw
                , distribution = distributionOf raw
                , history = historyOf raw
                }
            )


body : Raw -> Body
body (Raw r) =
    case ( r.conversation, r.extendedText, ( r.media, r.reaction, r.inner ) ) of
        ( Just t, _, _ ) ->
            Text t

        ( _, Just t, _ ) ->
            Text t

        ( _, _, ( Just m, _, _ ) ) ->
            Media m

        ( _, _, ( _, Just emoji, _ ) ) ->
            Reaction emoji

        ( _, _, ( _, _, Just inner ) ) ->
            body inner

        _ ->
            Unsupported


destinationOf : Raw -> Maybe String
destinationOf (Raw r) =
    case r.destination of
        Just d ->
            Just d

        Nothing ->
            Maybe.andThen destinationOf r.inner


distributionOf : Raw -> Maybe Distribution
distributionOf (Raw r) =
    case r.distribution of
        Just d ->
            Just d

        Nothing ->
            Maybe.andThen distributionOf r.inner


historyOf : Raw -> Maybe History
historyOf (Raw r) =
    case r.history of
        Just h ->
            Just h

        Nothing ->
            Maybe.andThen historyOf r.inner



-- ENCODING


{-| A text message (`extendedTextMessage`).
-}
text : String -> Bytes.Bytes
text t =
    Encode.encode (Encode.message [ ( 6, Encode.message [ ( 1, Encode.string t ) ] ) ])


{-| What our other devices get for a message we sent to `destination`.
-}
deviceSent : String -> Bytes.Bytes -> Bytes.Bytes
deviceSent destination message =
    Encode.encode (Encode.message [ ( 31, Encode.message [ ( 1, Encode.string destination ), ( 2, Encode.bytes message ) ] ) ])


{-| A message that hands our group sender key to a recipient, alongside the
message itself.
-}
distribution : Distribution -> Bytes.Bytes -> Bytes.Bytes
distribution d message =
    Bytes.Encode.encode
        (Bytes.Encode.sequence
            [ Bytes.Encode.bytes message
            , Bytes.Encode.bytes (Encode.encode (Encode.message [ ( 2, Encode.message [ ( 1, Encode.string d.groupId ), ( 2, Encode.bytes d.bytes ) ] ) ]))
            ]
        )



-- PADDING AND IDS


{-| Appends 1–16 bytes, each holding the pad length. `random` is any byte.
-}
pad : Int -> Bytes.Bytes -> Bytes.Bytes
pad random bytes =
    let
        length =
            modBy 16 random + 1
    in
    Bytes.Encode.encode
        (Bytes.Encode.sequence
            (Bytes.Encode.bytes bytes :: List.repeat length (Bytes.Encode.unsignedInt8 length))
        )


unpad : Bytes.Bytes -> Maybe Bytes.Bytes
unpad bytes =
    let
        width =
            Bytes.width bytes

        last =
            Bytes.Decode.decode (Bytes.Decode.map2 (\_ b -> b) (Bytes.Decode.bytes (width - 1)) Bytes.Decode.unsignedInt8) bytes
    in
    last
        |> Maybe.andThen
            (\length ->
                if length == 0 || length > width then
                    Nothing

                else
                    Bytes.Decode.decode (Bytes.Decode.bytes (width - length)) bytes
            )


{-| A message id like WhatsApp Web's: `3EB0` and 18 hex digits of a hash of
16 random bytes.
-}
id : Bytes.Bytes -> String
id random =
    "3EB0" ++ String.left 18 (hex (Crypto.sha256 random))


hex : Bytes.Bytes -> String
hex bytes =
    let
        digit n =
            String.slice n (n + 1) "0123456789ABCDEF"

        step ( n, acc ) =
            if n == 0 then
                Bytes.Decode.succeed (Bytes.Decode.Done (String.concat (List.reverse acc)))

            else
                Bytes.Decode.map (\b -> Bytes.Decode.Loop ( n - 1, (digit (b // 16) ++ digit (modBy 16 b)) :: acc )) Bytes.Decode.unsignedInt8
    in
    Bytes.Decode.decode (Bytes.Decode.loop ( Bytes.width bytes, [] ) step) bytes
        |> Maybe.withDefault ""



-- MEDIA


{-| An image, video, audio, document or sticker message: what to show before
downloading (caption, file name, thumbnail) and where the encrypted file is.
`reference` is `Nothing` when the message carries no media key. `timestamp`
is when the media key was made.
-}
type alias MediaMessage =
    { kind : Kind
    , caption : Maybe String
    , mimetype : Maybe String
    , name : Maybe String
    , thumbnail : Maybe Bytes.Bytes
    , reference : Maybe MediaCrypto.Reference
    , timestamp : Maybe Int
    }


type Kind
    = Image
    | Video
    | Audio
    | Document
    | Sticker


kindToString : Kind -> String
kindToString kind =
    case kind of
        Image ->
            "image"

        Video ->
            "video"

        Audio ->
            "audio"

        Document ->
            "document"

        Sticker ->
            "sticker"


{-| Where each kind keeps its fields (`0`: it has no such field), and which
`Message` field holds it. They differ per kind in `WAProto.proto`.
-}
type alias Fields =
    { message : Int
    , url : Int
    , mimetype : Int
    , caption : Int
    , sha256 : Int
    , length : Int
    , key : Int
    , encSha256 : Int
    , path : Int
    , timestamp : Int
    , thumbnail : Int
    , name : Int
    }


fields : Kind -> Fields
fields kind =
    case kind of
        Image ->
            { message = 3, url = 1, mimetype = 2, caption = 3, sha256 = 4, length = 5, key = 8, encSha256 = 9, path = 11, timestamp = 12, thumbnail = 16, name = 0 }

        Video ->
            { message = 9, url = 1, mimetype = 2, caption = 7, sha256 = 3, length = 4, key = 6, encSha256 = 11, path = 13, timestamp = 14, thumbnail = 16, name = 0 }

        Audio ->
            { message = 8, url = 1, mimetype = 2, caption = 0, sha256 = 3, length = 4, key = 7, encSha256 = 8, path = 9, timestamp = 10, thumbnail = 0, name = 0 }

        Document ->
            { message = 7, url = 1, mimetype = 2, caption = 20, sha256 = 4, length = 5, key = 7, encSha256 = 9, path = 10, timestamp = 11, thumbnail = 16, name = 8 }

        Sticker ->
            { message = 26, url = 1, mimetype = 5, caption = 0, sha256 = 2, length = 9, key = 4, encSha256 = 3, path = 8, timestamp = 10, thumbnail = 16, name = 0 }


type alias RawMedia =
    { url : Maybe String
    , mimetype : Maybe String
    , caption : Maybe String
    , sha256 : Maybe Bytes.Bytes
    , length : Maybe Int
    , key : Maybe Bytes.Bytes
    , encSha256 : Maybe Bytes.Bytes
    , path : Maybe String
    , timestamp : Maybe Int
    , thumbnail : Maybe Bytes.Bytes
    , name : Maybe String
    }


mediaDecoder : Kind -> Decode.Decoder MediaMessage
mediaDecoder kind =
    let
        f =
            fields kind

        string n set =
            Decode.optional n (Decode.map Just Decode.string) set

        bytes n set =
            Decode.optional n (Decode.map Just Decode.bytes) set

        int n set =
            Decode.optional n (Decode.map Just uint64) set
    in
    Decode.message
        { url = Nothing, mimetype = Nothing, caption = Nothing, sha256 = Nothing, length = Nothing, key = Nothing, encSha256 = Nothing, path = Nothing, timestamp = Nothing, thumbnail = Nothing, name = Nothing }
        (List.filter (\( n, _ ) -> n /= 0)
            [ ( f.url, string f.url (\v r -> { r | url = v }) )
            , ( f.mimetype, string f.mimetype (\v r -> { r | mimetype = v }) )
            , ( f.caption, string f.caption (\v r -> { r | caption = v }) )
            , ( f.sha256, bytes f.sha256 (\v r -> { r | sha256 = v }) )
            , ( f.length, int f.length (\v r -> { r | length = v }) )
            , ( f.key, bytes f.key (\v r -> { r | key = v }) )
            , ( f.encSha256, bytes f.encSha256 (\v r -> { r | encSha256 = v }) )
            , ( f.path, string f.path (\v r -> { r | path = v }) )
            , ( f.timestamp, int f.timestamp (\v r -> { r | timestamp = v }) )
            , ( f.thumbnail, bytes f.thumbnail (\v r -> { r | thumbnail = v }) )
            , ( f.name, string f.name (\v r -> { r | name = v }) )
            ]
            |> List.map Tuple.second
        )
        |> Decode.map
            (\r ->
                { kind = kind
                , caption = r.caption
                , mimetype = r.mimetype
                , name = r.name
                , thumbnail = r.thumbnail
                , reference =
                    r.key
                        |> Maybe.andThen
                            (\key ->
                                if Bytes.width key == 0 then
                                    Nothing

                                else
                                    Just { key = key, path = r.path, url = r.url, sha256 = r.sha256, encSha256 = r.encSha256, length = r.length }
                            )
                , timestamp = r.timestamp
                }
            )


{-| A media message, with the fields the kind has.
-}
media : MediaMessage -> Bytes.Bytes
media m =
    let
        f =
            fields m.kind

        field n encoder value =
            case ( n, value ) of
                ( 0, _ ) ->
                    Nothing

                ( _, Just v ) ->
                    Just ( n, encoder v )

                ( _, Nothing ) ->
                    Nothing

        reference =
            m.reference

        get g =
            Maybe.andThen g reference
    in
    Encode.encode
        (Encode.message
            [ ( f.message
              , Encode.message
                    (List.filterMap identity
                        [ field f.url Encode.string (get .url)
                        , field f.mimetype Encode.string m.mimetype
                        , field f.caption Encode.string m.caption
                        , field f.sha256 Encode.bytes (get .sha256)
                        , field f.length (toInt64 >> Encode.uint64) (get .length)
                        , field f.key Encode.bytes (Maybe.map .key reference)
                        , field f.name Encode.string m.name
                        , field f.encSha256 Encode.bytes (get .encSha256)
                        , field f.path Encode.string (get .path)
                        , field f.timestamp (toInt64 >> Encode.int64) m.timestamp
                        , field f.thumbnail Encode.bytes m.thumbnail
                        ]
                        |> List.sortBy Tuple.first
                    )
              )
            ]
        )



-- HISTORY SYNC


{-| A `HistorySyncNotification` (in a `protocolMessage` of type 5): one chunk
of history, inline (zlib-compressed) or as a blob on the media CDN. `sync` is
the `HistorySyncType` (0, the initial bootstrap, when absent).
-}
type alias History =
    { sync : Int
    , blob : Maybe MediaCrypto.Reference
    , inline : Maybe Bytes.Bytes
    , chunk : Maybe Int
    , progress : Maybe Int
    }


protocolDecoder : Decode.Decoder (Maybe History)
protocolDecoder =
    Decode.message { kind = 0, history = Nothing }
        [ Decode.optional 2 Decode.int32 (\v r -> { r | kind = v })
        , Decode.optional 6 (Decode.map Just historyDecoder) (\v r -> { r | history = v })
        ]
        |> Decode.map
            (\r ->
                if r.kind == 5 then
                    r.history

                else
                    Nothing
            )


historyDecoder : Decode.Decoder History
historyDecoder =
    Decode.message
        { sha256 = Nothing, length = Nothing, key = Nothing, encSha256 = Nothing, path = Nothing, sync = 0, chunk = Nothing, progress = Nothing, inline = Nothing }
        [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | sha256 = v })
        , Decode.optional 2 (Decode.map Just uint64) (\v r -> { r | length = v })
        , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | key = v })
        , Decode.optional 4 (Decode.map Just Decode.bytes) (\v r -> { r | encSha256 = v })
        , Decode.optional 5 (Decode.map Just Decode.string) (\v r -> { r | path = v })
        , Decode.optional 6 Decode.int32 (\v r -> { r | sync = v })
        , Decode.optional 7 (Decode.map Just Decode.uint32) (\v r -> { r | chunk = v })
        , Decode.optional 9 (Decode.map Just Decode.uint32) (\v r -> { r | progress = v })
        , Decode.optional 11 (Decode.map Just Decode.bytes) (\v r -> { r | inline = v })
        ]
        |> Decode.map
            (\r ->
                { sync = r.sync
                , blob =
                    Maybe.map2 (\key path -> { key = key, path = Just path, url = Nothing, sha256 = r.sha256, encSha256 = r.encSha256, length = r.length })
                        r.key
                        (r.path |> Maybe.andThen nonEmpty)
                , inline =
                    r.inline
                        |> Maybe.andThen
                            (\b ->
                                if Bytes.width b == 0 then
                                    Nothing

                                else
                                    Just b
                            )
                , chunk = r.chunk
                , progress = r.progress
                }
            )



-- 64-BIT INTEGERS


uint64 : Decode.Decoder Int
uint64 =
    Decode.map
        (\v ->
            let
                ( high, low ) =
                    Int64.toInts v
            in
            high * 4294967296 + modBy 4294967296 low
        )
        Decode.uint64


toInt64 : Int -> Int64.Int64
toInt64 n =
    let
        high =
            floor (toFloat n / 4294967296)
    in
    Int64.fromInts high (n - high * 4294967296)


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s
