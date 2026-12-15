module WhatsApp.Message exposing
    ( Message, Body(..), Distribution, Key, Context, Quote
    , decode, text, deviceSent, distribution
    , Encoded, words, reaction, edit, revoke
    , pad, unpad, id
    )

{-| The end-to-end `Message` protobuf (`WAProto.proto`): the parts this client
shows and sends, and the padding around it.

@docs Message, Body, Distribution, Key, Context, Quote
@docs decode, text, deviceSent, distribution
@docs Encoded, words, reaction, edit, revoke
@docs pad, unpad, id

-}

import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode
import Protobuf.Types.Int64 as Int64


{-| A decrypted message: what it says, the chat it was for when it is a copy
of one we sent from another device, the group sender key it carries, and the
context of its text (the message it quotes, who it mentions, when it
disappears).
-}
type alias Message =
    { body : Body
    , destination : Maybe String
    , distribution : Maybe Distribution
    , context : Context
    }


{-| What a message says. A `Reaction` with empty text takes the sender's
reaction back, `Edit` is the new text of an earlier message, `Revoke` deletes
one for everyone, and `Disappearing` sets the chat's timer in seconds (0 turns
it off). Timestamps are milliseconds since the epoch.
-}
type Body
    = Text String
    | Media { kind : String, caption : Maybe String }
    | Reaction { key : Key, text : String, timestamp : Int }
    | Edit { key : Key, text : String }
    | Revoke Key
    | Disappearing Int
    | Unsupported


{-| A `MessageKey`: which message of which chat, whether the one holding the
key sent it, and (in groups) who did.
-}
type alias Key =
    { chat : String, fromMe : Bool, id : String, participant : Maybe String }


{-| A text's `ContextInfo`: the message it replies to, the JIDs it mentions,
and its disappearing timer in seconds (0: it stays).
-}
type alias Context =
    { quote : Maybe Quote, mentions : List String, expiration : Int }


{-| A quoted message: its id, its author's user JID, and what it said when the
quote embeds it.
-}
type alias Quote =
    { id : String, participant : Maybe String, message : Maybe Body }


noContext : Context
noContext =
    { quote = Nothing, mentions = [], expiration = 0 }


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
        , context : Maybe Context
        , media : Maybe { kind : String, caption : Maybe String }
        , reaction : Maybe { key : Key, text : String, timestamp : Int }
        , protocol : Maybe Body
        , association : Maybe Int
        , distribution : Maybe Distribution
        , destination : Maybe String
        , inner : Maybe Raw
        }


emptyRaw : Raw
emptyRaw =
    Raw { conversation = Nothing, extendedText = Nothing, context = Nothing, media = Nothing, reaction = Nothing, protocol = Nothing, association = Nothing, distribution = Nothing, destination = Nothing, inner = Nothing }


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

        extendedTextDecoder =
            Decode.message { text = Nothing, context = Nothing }
                [ Decode.optional 1 (Decode.map Just Decode.string) (\v r -> { r | text = v })
                , Decode.optional 17 (Decode.map Just (contextDecoder (Decode.lazy (\_ -> rawDecoder)))) (\v r -> { r | context = v })
                ]

        associationDecoder =
            Decode.message Nothing
                [ Decode.optional 10 (Decode.message Nothing [ Decode.optional 1 (Decode.map Just Decode.int32) always ]) always ]
    in
    Decode.message emptyRaw
        [ Decode.optional 1 Decode.string (\v -> update (\r -> { r | conversation = Just v }))
        , Decode.optional 2 distributionDecoder (\v -> update (\r -> { r | distribution = v }))
        , Decode.optional 3 (media "image" 3) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 6 extendedTextDecoder (\v -> update (\r -> { r | extendedText = v.text, context = v.context }))
        , Decode.optional 7 (media "document" 20) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 8 (media "audio" 0) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 9 (media "video" 7) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 12 (protocolDecoder (Decode.lazy (\_ -> rawDecoder))) (\v -> update (\r -> { r | protocol = Just v }))
        , Decode.optional 26 (media "sticker" 0) (\v -> update (\r -> { r | media = Just v }))
        , Decode.optional 31 deviceSentDecoder (\v -> update (\r -> { r | destination = v.destination, inner = orElse r.inner v.message }))
        , Decode.optional 35 associationDecoder (\v -> update (\r -> { r | association = v }))
        , wrapped 37
        , wrapped 40
        , Decode.optional 46 reactionDecoder (\v -> update (\r -> { r | reaction = v }))
        , wrapped 53
        , wrapped 55
        , wrapped 58
        , wrapped 59
        , wrapped 91
        ]


{-| A `MessageKey`; one without an id names no message.
-}
keyDecoder : Decode.Decoder (Maybe Key)
keyDecoder =
    Decode.message { chat = "", fromMe = False, id = Nothing, participant = Nothing }
        [ Decode.optional 1 Decode.string (\v r -> { r | chat = v })
        , Decode.optional 2 Decode.bool (\v r -> { r | fromMe = v })
        , Decode.optional 3 (Decode.map Just Decode.string) (\v r -> { r | id = v })
        , Decode.optional 4 (Decode.map Just Decode.string) (\v r -> { r | participant = v })
        ]
        |> Decode.map (\k -> Maybe.map (\i -> { chat = k.chat, fromMe = k.fromMe, id = i, participant = k.participant }) k.id)


reactionDecoder : Decode.Decoder (Maybe { key : Key, text : String, timestamp : Int })
reactionDecoder =
    Decode.message { key = Nothing, text = "", timestamp = 0 }
        [ Decode.optional 1 keyDecoder (\v r -> { r | key = v })
        , Decode.optional 2 Decode.string (\v r -> { r | text = v })
        , Decode.optional 4 (Decode.map fromInt64 Decode.int64) (\v r -> { r | timestamp = v })
        ]
        |> Decode.map (\r -> Maybe.map (\k -> { key = k, text = r.text, timestamp = r.timestamp }) r.key)


{-| A `ProtocolMessage`: a revoke, an edit (whose new text is in the message
it carries) or a disappearing-messages setting; other kinds aren't shown.
-}
protocolDecoder : Decode.Decoder Raw -> Decode.Decoder Body
protocolDecoder raw =
    Decode.message { key = Nothing, kind = 0, expiration = 0, edited = Nothing }
        [ Decode.optional 1 keyDecoder (\v r -> { r | key = v })
        , Decode.optional 2 Decode.int32 (\v r -> { r | kind = v })
        , Decode.optional 4 Decode.uint32 (\v r -> { r | expiration = v })
        , Decode.optional 14 (Decode.map Just raw) (\v r -> { r | edited = v })
        ]
        |> Decode.map
            (\p ->
                case ( p.kind, p.key ) of
                    ( 0, Just key ) ->
                        Revoke key

                    ( 3, _ ) ->
                        Disappearing p.expiration

                    ( 14, Just key ) ->
                        case p.edited |> Maybe.map (unwrap >> body) of
                            Just (Text t) ->
                                Edit { key = key, text = t }

                            Just (Media { caption }) ->
                                caption |> Maybe.map (\c -> Edit { key = key, text = c }) |> Maybe.withDefault Unsupported

                            _ ->
                                Unsupported

                    _ ->
                        Unsupported
            )


contextDecoder : Decode.Decoder Raw -> Decode.Decoder Context
contextDecoder raw =
    Decode.message { id = Nothing, participant = Nothing, quoted = Nothing, mentions = [], expiration = 0 }
        [ Decode.optional 1 (Decode.map Just Decode.string) (\v r -> { r | id = v })
        , Decode.optional 2 (Decode.map Just Decode.string) (\v r -> { r | participant = v })
        , Decode.optional 3 (Decode.map Just raw) (\v r -> { r | quoted = v })
        , Decode.repeated 15 Decode.string .mentions (\v r -> { r | mentions = v })
        , Decode.optional 25 Decode.uint32 (\v r -> { r | expiration = v })
        ]
        |> Decode.map
            (\r ->
                { quote =
                    Maybe.map
                        (\i ->
                            { id = i
                            , participant = r.participant
                            , message =
                                case Maybe.map (unwrap >> body) r.quoted of
                                    Just Unsupported ->
                                        Nothing

                                    quoted ->
                                        quoted
                            }
                        )
                        r.id
                , mentions = r.mentions
                , expiration = r.expiration
                }
            )


orElse : Maybe a -> Maybe a -> Maybe a
orElse current new =
    case new of
        Just _ ->
            new

        Nothing ->
            current


{-| Decodes an (unpadded) `Message`, looking through wrappers for what it
says. Another version of a message (the HD copy of a photo, the video of a
motion photo) says nothing of its own: WhatsApp shows it as its parent.
-}
decode : Bytes.Bytes -> Maybe Message
decode bytes =
    Decode.decode rawDecoder bytes
        |> Maybe.map
            (\raw ->
                let
                    (Raw content) =
                        unwrap raw
                in
                { body =
                    if alternate 0 raw then
                        Unsupported

                    else
                        body (Raw content)
                , destination = destinationOf raw
                , distribution = distributionOf raw
                , context = Maybe.withDefault noContext content.context
                }
            )


{-| Peels the wrappers (`deviceSentMessage`, `ephemeralMessage`, the
view-once and future-proof ones, `editedMessage`, …) off a message, at most
five deep like Baileys' `normalizeMessageContent`.
-}
unwrap : Raw -> Raw
unwrap =
    let
        peel depth ((Raw r) as raw) =
            case r.inner of
                Just inner ->
                    if depth < 5 then
                        peel (depth + 1) inner

                    else
                        raw

                Nothing ->
                    raw
    in
    peel 0


{-| Whether the first `messageAssociation` on the way in, outermost first,
makes the message an alternate version of its parent (HD image or video, HEVC
video, motion photo).
-}
alternate : Int -> Raw -> Bool
alternate depth (Raw r) =
    case ( r.association, r.inner ) of
        ( Just kind, _ ) ->
            List.member kind [ 5, 10, 12, 19 ]

        ( Nothing, Just inner ) ->
            depth < 5 && alternate (depth + 1) inner

        ( Nothing, Nothing ) ->
            False


body : Raw -> Body
body (Raw r) =
    case ( r.conversation, r.extendedText, ( r.media, r.protocol, r.reaction ) ) of
        ( Just t, _, _ ) ->
            Text t

        ( _, Just t, _ ) ->
            Text t

        ( _, _, ( Just m, _, _ ) ) ->
            Media m

        ( _, _, ( _, Just protocol, _ ) ) ->
            protocol

        ( _, _, ( _, _, Just reacted ) ) ->
            Reaction reacted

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



-- ENCODING


{-| A text message (`extendedTextMessage`).
-}
text : String -> Bytes.Bytes
text t =
    (words { text = t, quote = Nothing, expiration = 0 }).bytes


{-| A message to send, encoded, with the attributes its `<message>` stanza
(`type`, `edit`) and each of its `<enc>` nodes (`decrypt-fail`) carry.
-}
type alias Encoded =
    { bytes : Bytes.Bytes, attrs : List ( String, String ), enc : List ( String, String ) }


{-| A text, as robotina's `textMessage`: always an `extendedTextMessage`, with
a `contextInfo` only when it quotes a message (embedding the quoted text, as
robotina's `quoteContext` does) or disappears after `expiration` seconds.
-}
words : { text : String, quote : Maybe Quote, expiration : Int } -> Encoded
words w =
    let
        quoteFields =
            case w.quote of
                Just q ->
                    List.filterMap identity
                        [ Just ( 1, Encode.string q.id )
                        , Maybe.map (\p -> ( 2, Encode.string p )) q.participant
                        , case q.message of
                            Just (Text t) ->
                                Just ( 3, Encode.message [ ( 1, Encode.string t ) ] )

                            _ ->
                                Nothing
                        ]

                Nothing ->
                    []

        context =
            quoteFields
                ++ (if w.expiration > 0 then
                        [ ( 25, Encode.uint32 w.expiration ) ]

                    else
                        []
                   )
    in
    { bytes =
        Encode.encode
            (Encode.message
                [ ( 6
                  , Encode.message
                        (( 1, Encode.string w.text )
                            :: (if List.isEmpty context then
                                    []

                                else
                                    [ ( 17, Encode.message context ) ]
                               )
                        )
                  )
                ]
            )
    , attrs = [ ( "type", "text" ) ]
    , enc = []
    }


{-| A reaction to the message `key` names; empty text takes ours back. Its
stanza is a `reaction`, hidden rather than shown as undecryptable when it
fails, and a withdrawn one is marked as a sender revoke (`edit="7"`), as
whatsmeow sends them.
-}
reaction : { key : Key, text : String, timestamp : Int } -> Encoded
reaction r =
    { bytes =
        Encode.encode
            (Encode.message
                [ ( 46, Encode.message [ ( 1, encodeKey r.key ), ( 2, Encode.string r.text ), ( 4, int64 r.timestamp ) ] ) ]
            )
    , attrs =
        ( "type", "reaction" )
            :: (if r.text == "" then
                    [ ( "edit", "7" ) ]

                else
                    []
               )
    , enc = [ ( "decrypt-fail", "hide" ) ]
    }


{-| New text for one of our messages: a `MESSAGE_EDIT` protocol message inside
an `editedMessage`, sent as `edit="1"`, as whatsmeow's `BuildEdit`.
`timestamp` is in milliseconds.
-}
edit : { key : Key, text : String, timestamp : Int } -> Encoded
edit e =
    { bytes =
        Encode.encode
            (Encode.message
                [ ( 58
                  , Encode.message
                        [ ( 1
                          , Encode.message
                                [ ( 12
                                  , Encode.message
                                        [ ( 1, encodeKey e.key )
                                        , ( 2, Encode.int32 14 )
                                        , ( 14, Encode.message [ ( 1, Encode.string e.text ) ] )
                                        , ( 15, int64 e.timestamp )
                                        ]
                                  )
                                ]
                          )
                        ]
                  )
                ]
            )
    , attrs = [ ( "type", "text" ), ( "edit", "1" ) ]
    , enc = [ ( "decrypt-fail", "hide" ) ]
    }


{-| Deletes a message for everyone: a `REVOKE` protocol message, `edit="7"`
for our own message and `edit="8"` for an admin deleting someone else's.
-}
revoke : Key -> Encoded
revoke key =
    { bytes = Encode.encode (Encode.message [ ( 12, Encode.message [ ( 1, encodeKey key ), ( 2, Encode.int32 0 ) ] ) ])
    , attrs =
        [ ( "type", "text" )
        , ( "edit"
          , if key.fromMe then
                "7"

            else
                "8"
          )
        ]
    , enc = [ ( "decrypt-fail", "hide" ) ]
    }


encodeKey : Key -> Encode.Encoder
encodeKey key =
    Encode.message
        ([ ( 1, Encode.string key.chat ), ( 2, Encode.bool key.fromMe ), ( 3, Encode.string key.id ) ]
            ++ (key.participant |> Maybe.map (\p -> [ ( 4, Encode.string p ) ]) |> Maybe.withDefault [])
        )


{-| Milliseconds don't fit 32 bits: split them in two words, without `//`.
-}
int64 : Int -> Encode.Encoder
int64 n =
    let
        higher =
            floor (toFloat n / 4294967296)
    in
    Encode.int64 (Int64.fromInts higher (n - higher * 4294967296))


fromInt64 : Int64.Int64 -> Int
fromInt64 value =
    let
        ( higher, lower ) =
            Int64.toInts value
    in
    higher
        * 4294967296
        + (if lower < 0 then
            lower + 4294967296

           else
            lower
          )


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
