module WhatsApp.Message exposing
    ( Message, Body(..), Distribution, SharedKey
    , decode, text, deviceSent, distribution
    , pad, unpad, id
    )

{-| The end-to-end `Message` protobuf (`WAProto.proto`): the parts this client
shows and sends, and the padding around it.

@docs Message, Body, Distribution, SharedKey
@docs decode, text, deviceSent, distribution
@docs pad, unpad, id

-}

import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode


{-| A decrypted message: what it says, the chat it was for when it is a copy
of one we sent from another device, the group sender key it carries, and the
app-state keys it shares (a `protocolMessage` of type
`APP_STATE_SYNC_KEY_SHARE`, from our phone).
-}
type alias Message =
    { body : Body
    , destination : Maybe String
    , distribution : Maybe Distribution
    , keyShare : Maybe (List SharedKey)
    }


type Body
    = Text String
    | Media { kind : String, caption : Maybe String }
    | Reaction String
    | Unsupported


{-| A `SenderKeyDistributionMessage`: the sender's key for a group.
-}
type alias Distribution =
    { groupId : String, bytes : Bytes.Bytes }


{-| An app-state sync key as the phone shares it: its wire id and its 32
bytes.
-}
type alias SharedKey =
    { id : Bytes.Bytes, data : Bytes.Bytes }



-- DECODING


{-| The fields of one `Message` level. Wrappers (`ephemeralMessage`,
`viewOnceMessage`, `deviceSentMessage`, …) nest another level.
-}
type Raw
    = Raw
        { conversation : Maybe String
        , extendedText : Maybe String
        , media : Maybe { kind : String, caption : Maybe String }
        , reaction : Maybe String
        , distribution : Maybe Distribution
        , destination : Maybe String
        , keyShare : Maybe (List SharedKey)
        , inner : Maybe Raw
        }


emptyRaw : Raw
emptyRaw =
    Raw { conversation = Nothing, extendedText = Nothing, media = Nothing, reaction = Nothing, distribution = Nothing, destination = Nothing, keyShare = Nothing, inner = Nothing }


rawDecoder : Decode.Decoder Raw
rawDecoder =
    let
        update f (Raw r) =
            Raw (f r)

        media kind captionField =
            Decode.message Nothing [ Decode.optional captionField (Decode.map Just Decode.string) always ]
                |> Decode.map (\caption -> { kind = kind, caption = caption })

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

        bytesField =
            Decode.message Nothing [ Decode.optional 1 (Decode.map Just Decode.bytes) always ]

        sharedKey =
            Decode.message { id = Nothing, data = Nothing }
                [ Decode.optional 1 bytesField (\v r -> { r | id = v })
                , Decode.optional 2 bytesField (\v r -> { r | data = v })
                ]
                |> Decode.map (\r -> Maybe.map2 SharedKey r.id r.data)

        protocolDecoder =
            Decode.message { kind = Nothing, keys = [] }
                [ Decode.optional 2 (Decode.map Just Decode.int32) (\v r -> { r | kind = v })
                , Decode.optional 7 (Decode.message [] [ Decode.repeated 1 sharedKey identity always ]) (\v r -> { r | keys = v })
                ]
                |> Decode.map
                    (\r ->
                        if r.kind == Just 6 then
                            Just (List.filterMap identity r.keys)

                        else
                            Nothing
                    )
    in
    Decode.message emptyRaw
        [ Decode.optional 1 Decode.string (\v -> update (\r -> { r | conversation = Just v }))
        , Decode.optional 2 distributionDecoder (\v -> update (\r -> { r | distribution = v }))
        , Decode.optional 3 (media "image" 3) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 6 (Decode.message Nothing [ Decode.optional 1 (Decode.map Just Decode.string) always ]) (\v -> update (\r -> { r | extendedText = v }))
        , Decode.optional 7 (media "document" 20) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 8 (media "audio" 0) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 9 (media "video" 7) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 12 protocolDecoder (\v -> update (\r -> { r | keyShare = v }))
        , Decode.optional 26 (media "sticker" 0) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 31 deviceSentDecoder (\v -> update (\r -> { r | destination = v.destination, inner = orElse r.inner v.message }))
        , wrapped 37
        , wrapped 40
        , Decode.optional 46 (Decode.message Nothing [ Decode.optional 2 (Decode.map Just Decode.string) always ]) (\v -> update (\r -> { r | reaction = v }))
        , wrapped 53
        , wrapped 55
        , wrapped 58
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
                , keyShare = keyShareOf raw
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


keyShareOf : Raw -> Maybe (List SharedKey)
keyShareOf (Raw r) =
    case r.keyShare of
        Just keys ->
            Just keys

        Nothing ->
            Maybe.andThen keyShareOf r.inner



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
