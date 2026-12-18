module WhatsApp.Message exposing
    ( Message, Body(..), Distribution, SharedKey, Key, Context, Quote
    , decode, text, deviceSent, distribution
    , Encoded, words, reaction, edit, revoke, Poll, poll, openVote
    , pad, unpad, id
    , MediaMessage, Kind(..), Voice, kindToString, media
    , History
    )

{-| The end-to-end `Message` protobuf (`WAProto.proto`): the parts this client
shows and sends, and the padding around it.

@docs Message, Body, Distribution, SharedKey, Key, Context, Quote
@docs decode, text, deviceSent, distribution
@docs Encoded, words, reaction, edit, revoke, Poll, poll, openVote
@docs pad, unpad, id
@docs MediaMessage, Kind, Voice, kindToString, media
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
of one we sent from another device, the group sender key it carries, the
context of its text (the message it quotes, who it mentions, when it
disappears), the chunk of history it announces, and the app-state keys it
shares (a `protocolMessage` of type `APP_STATE_SYNC_KEY_SHARE`, from our
phone).
-}
type alias Message =
    { body : Body
    , destination : Maybe String
    , distribution : Maybe Distribution
    , context : Context
    , history : Maybe History
    , keyShare : Maybe (List SharedKey)
    }


{-| What a message says. A `Reaction` with empty text takes the sender's
reaction back, `Edit` is the new text of an earlier message, `Revoke` deletes
one for everyone, `Vote` is an answer to a poll, sealed until `openVote`, and
`Disappearing` sets the chat's timer in seconds (0 turns
it off). Timestamps are milliseconds since the epoch.
-}
type Body
    = Text String
    | Media MediaMessage
    | Reaction { key : Key, text : String, timestamp : Int }
    | Edit { key : Key, text : String }
    | Revoke Key
    | Vote { key : Key, payload : Bytes.Bytes, iv : Bytes.Bytes }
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
        , context : Maybe Context
        , media : Maybe MediaMessage
        , reaction : Maybe { key : Key, text : String, timestamp : Int }
        , vote : Maybe { key : Key, payload : Bytes.Bytes, iv : Bytes.Bytes }
        , protocol : Maybe Body
        , history : Maybe History
        , keyShare : Maybe (List SharedKey)
        , association : Maybe Int
        , distribution : Maybe Distribution
        , destination : Maybe String
        , inner : Maybe Raw
        }


emptyRaw : Raw
emptyRaw =
    Raw { conversation = Nothing, extendedText = Nothing, context = Nothing, media = Nothing, reaction = Nothing, vote = Nothing, protocol = Nothing, history = Nothing, keyShare = Nothing, association = Nothing, distribution = Nothing, destination = Nothing, inner = Nothing }


rawDecoder : Decode.Decoder Raw
rawDecoder =
    let
        update f (Raw r) =
            Raw (f r)

        attached kind =
            Decode.optional (fields kind).message
                (mediaDecoder (Decode.lazy (\_ -> rawDecoder)) kind)
                (\( m, c ) -> update (\r -> { r | media = Just m, context = orElse r.context c }))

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
        , attached Image
        , Decode.optional 6 extendedTextDecoder (\v -> update (\r -> { r | extendedText = v.text, context = v.context }))
        , attached Document
        , attached Audio
        , attached Video
        , Decode.optional 12 (protocolDecoder (Decode.lazy (\_ -> rawDecoder))) (\v -> update (\r -> { r | protocol = Just v.body, history = v.history, keyShare = v.keyShare }))
        , attached Sticker
        , Decode.optional 31 deviceSentDecoder (\v -> update (\r -> { r | destination = v.destination, inner = orElse r.inner v.message }))
        , Decode.optional 35 associationDecoder (\v -> update (\r -> { r | association = v }))
        , wrapped 37
        , wrapped 40
        , Decode.optional 46 reactionDecoder (\v -> update (\r -> { r | reaction = v }))
        , Decode.optional 50 voteDecoder (\v -> update (\r -> { r | vote = v }))
        , wrapped 53
        , wrapped 55
        , wrapped 58
        , wrapped 59
        , Decode.optional 66 (mediaDecoder (Decode.lazy (\_ -> rawDecoder)) Video) (\( m, c ) -> update (\r -> { r | media = Just m, context = orElse r.context c }))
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


voteDecoder : Decode.Decoder (Maybe { key : Key, payload : Bytes.Bytes, iv : Bytes.Bytes })
voteDecoder =
    let
        sealed =
            Decode.message { payload = Nothing, iv = Nothing }
                [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | payload = v })
                , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | iv = v })
                ]
    in
    Decode.message { key = Nothing, payload = Nothing, iv = Nothing }
        [ Decode.optional 1 keyDecoder (\v r -> { r | key = v })
        , Decode.optional 2 sealed (\v r -> { r | payload = v.payload, iv = v.iv })
        ]
        |> Decode.map (\r -> Maybe.map3 (\key payload iv -> { key = key, payload = payload, iv = iv }) r.key r.payload r.iv)


{-| A `ProtocolMessage`, decoded once for everything it can carry: a revoke,
an edit (whose new text is in the message it carries) or a
disappearing-messages setting as its body (other kinds aren't shown), a
history sync notification (type 5) and an app-state key share (type 6).
-}
protocolDecoder : Decode.Decoder Raw -> Decode.Decoder { body : Body, history : Maybe History, keyShare : Maybe (List SharedKey) }
protocolDecoder raw =
    let
        bytesField =
            Decode.message Nothing [ Decode.optional 1 (Decode.map Just Decode.bytes) always ]

        sharedKey =
            Decode.message { id = Nothing, data = Nothing }
                [ Decode.optional 1 bytesField (\v r -> { r | id = v })
                , Decode.optional 2 bytesField (\v r -> { r | data = v })
                ]
                |> Decode.map (\r -> Maybe.map2 SharedKey r.id r.data)
    in
    Decode.message { key = Nothing, kind = 0, expiration = 0, edited = Nothing, history = Nothing, keys = [] }
        [ Decode.optional 1 keyDecoder (\v r -> { r | key = v })
        , Decode.optional 2 Decode.int32 (\v r -> { r | kind = v })
        , Decode.optional 4 Decode.uint32 (\v r -> { r | expiration = v })
        , Decode.optional 6 (Decode.map Just historyDecoder) (\v r -> { r | history = v })
        , Decode.optional 7 (Decode.message [] [ Decode.repeated 1 sharedKey identity always ]) (\v r -> { r | keys = v })
        , Decode.optional 14 (Decode.map Just raw) (\v r -> { r | edited = v })
        ]
        |> Decode.map
            (\p ->
                { body = protocolBody p
                , history =
                    if p.kind == 5 then
                        p.history

                    else
                        Nothing
                , keyShare =
                    if p.kind == 6 then
                        Just (List.filterMap identity p.keys)

                    else
                        Nothing
                }
            )


protocolBody : { a | key : Maybe Key, kind : Int, expiration : Int, edited : Maybe Raw } -> Body
protocolBody p =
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
                , history = historyOf raw
                , keyShare = keyShareOf raw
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
            r.vote |> Maybe.map Vote |> Maybe.withDefault Unsupported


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
    (words { text = t, quote = Nothing, expiration = 0 }).bytes


{-| A message to send, encoded, with the attributes its `<message>` stanza
(`type`, `edit`) and each of its `<enc>` nodes (`decrypt-fail`) carry, and
those of its `<meta>` node, if it has one.
-}
type alias Encoded =
    { bytes : Bytes.Bytes, attrs : List ( String, String ), enc : List ( String, String ), meta : List ( String, String ) }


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
    , meta = []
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
    , meta = []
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
    , meta = []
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
    , meta = []
    }


{-| The answers of a poll: people pick one of them, or any number when
`multiple`. They encrypt their votes with `secret`, 32 random bytes.
-}
type alias Poll =
    { options : List String, multiple : Bool, secret : Bytes.Bytes }


{-| A poll that asks `text`, as Baileys': a `pollCreationMessage`, or its
third version when there is one answer to pick.
-}
poll : { text : String, poll : Poll, expiration : Int } -> Encoded
poll p =
    let
        ( field, selectable ) =
            if p.poll.multiple then
                ( 49, 0 )

            else
                ( 64, 1 )
    in
    { bytes =
        Encode.encode
            (Encode.message
                [ ( 35, Encode.message [ ( 3, Encode.bytes p.poll.secret ) ] )
                , ( field
                  , Encode.message
                        (( 2, Encode.string p.text )
                            :: List.map (\option -> ( 3, Encode.message [ ( 1, Encode.string option ) ] )) p.poll.options
                            ++ ( 4, Encode.uint32 selectable )
                            :: (if p.expiration > 0 then
                                    [ ( 5, Encode.message [ ( 25, Encode.uint32 p.expiration ) ] ) ]

                                else
                                    []
                               )
                        )
                  )
                ]
            )
    , attrs = [ ( "type", "poll" ) ]
    , enc = []
    , meta = [ ( "polltype", "creation" ) ]
    }


{-| The options a vote in a poll (by its id) picks; none when it takes the voter's
earlier vote back. The key comes from the poll's secret and the user JIDs of
who sent the poll and who votes, as in Baileys' `decryptPollVote`. Either may
go by their number or their LID, so this tries all it is given: only the right
pair opens the vote.
-}
openVote : { poll : String, creators : List String, voters : List String } -> Poll -> { a | payload : Bytes.Bytes, iv : Bytes.Bytes } -> Maybe (List String)
openVote key { options, secret } { payload, iv } =
    let
        utf8 =
            Bytes.Encode.string >> Bytes.Encode.encode

        opened ( creator, voter ) =
            Crypto.aesGcmDecrypt
                { key = Crypto.hkdf { salt = utf8 "", info = utf8 (key.poll ++ creator ++ voter ++ "Poll Vote"), length = 32 } secret
                , iv = iv
                , aad = utf8 (key.poll ++ "\u{0000}" ++ voter)
                }
                payload

        picked hashes =
            List.filter (\option -> List.member (hex (Crypto.sha256 (utf8 option))) hashes) options
    in
    List.concatMap (\creator -> List.map (Tuple.pair creator) key.voters) key.creators
        |> List.filterMap opened
        |> List.head
        |> Maybe.andThen (Decode.decode (Decode.message [] [ Decode.repeated 1 (Decode.map hex Decode.bytes) identity always ]))
        |> Maybe.map picked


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
    Encode.int64 (toInt64 n)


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


{-| What our other devices get for a message we sent to `destination`. Its
`messageContextInfo` (a poll's secret) goes next to it too, as in Baileys'
`meMsg`.
-}
deviceSent : String -> Bytes.Bytes -> Bytes.Bytes
deviceSent destination message =
    let
        context =
            Decode.decode (Decode.message Nothing [ Decode.optional 35 (Decode.map Just Decode.bytes) always ]) message
                |> Maybe.andThen identity
    in
    Encode.encode
        (Encode.message
            (( 31, Encode.message [ ( 1, Encode.string destination ), ( 2, Encode.bytes message ) ] )
                :: (context |> Maybe.map (\info -> [ ( 35, Encode.bytes info ) ]) |> Maybe.withDefault [])
            )
        )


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
is when the media key was made. `size` is an image's, video's or sticker's, in
pixels.
-}
type alias MediaMessage =
    { kind : Kind
    , caption : Maybe String
    , mimetype : Maybe String
    , name : Maybe String
    , thumbnail : Maybe Bytes.Bytes
    , reference : Maybe MediaCrypto.Reference
    , timestamp : Maybe Int
    , voice : Maybe Voice
    , size : Maybe { width : Int, height : Int }
    }


{-| What makes an audio a voice message rather than an audio file. `waveform`
is 64 bytes, how loud it is along the way, from 0 to 100.
-}
type alias Voice =
    { seconds : Int, waveform : Bytes.Bytes }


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
    , height : Int
    , width : Int
    }


fields : Kind -> Fields
fields kind =
    case kind of
        Image ->
            { message = 3, url = 1, mimetype = 2, caption = 3, sha256 = 4, length = 5, key = 8, encSha256 = 9, path = 11, timestamp = 12, thumbnail = 16, name = 0, height = 6, width = 7 }

        Video ->
            { message = 9, url = 1, mimetype = 2, caption = 7, sha256 = 3, length = 4, key = 6, encSha256 = 11, path = 13, timestamp = 14, thumbnail = 16, name = 0, height = 9, width = 10 }

        Audio ->
            { message = 8, url = 1, mimetype = 2, caption = 0, sha256 = 3, length = 4, key = 7, encSha256 = 8, path = 9, timestamp = 10, thumbnail = 0, name = 0, height = 0, width = 0 }

        Document ->
            { message = 7, url = 1, mimetype = 2, caption = 20, sha256 = 4, length = 5, key = 7, encSha256 = 9, path = 10, timestamp = 11, thumbnail = 16, name = 8, height = 0, width = 0 }

        Sticker ->
            { message = 26, url = 1, mimetype = 5, caption = 0, sha256 = 2, length = 9, key = 4, encSha256 = 3, path = 8, timestamp = 10, thumbnail = 16, name = 0, height = 6, width = 7 }


{-| A media message of `kind` and the `contextInfo` (field 17 in every kind)
of its caption.
-}
mediaDecoder : Decode.Decoder Raw -> Kind -> Decode.Decoder ( MediaMessage, Maybe Context )
mediaDecoder raw kind =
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
        { url = Nothing, mimetype = Nothing, caption = Nothing, sha256 = Nothing, length = Nothing, key = Nothing, encSha256 = Nothing, path = Nothing, timestamp = Nothing, thumbnail = Nothing, name = Nothing, context = Nothing, ptt = False, seconds = 0, waveform = Nothing, height = 0, width = 0 }
        (Decode.optional 17 (Decode.map Just (contextDecoder raw)) (\v r -> { r | context = v })
            :: (List.filter (\( n, _ ) -> n /= 0)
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
                    , ( f.height, Decode.optional f.height Decode.uint32 (\v r -> { r | height = v }) )
                    , ( f.width, Decode.optional f.width Decode.uint32 (\v r -> { r | width = v }) )
                    ]
                    |> List.map Tuple.second
               )
            ++ (if kind == Audio then
                    [ Decode.optional 5 Decode.uint32 (\v r -> { r | seconds = v })
                    , Decode.optional 6 Decode.bool (\v r -> { r | ptt = v })
                    , Decode.optional 19 (Decode.map Just Decode.bytes) (\v r -> { r | waveform = v })
                    ]

                else
                    []
               )
        )
        |> Decode.map
            (\r ->
                ( { kind = kind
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
                  , voice =
                        if r.ptt then
                            Just { seconds = r.seconds, waveform = Maybe.withDefault (Encode.encode (Encode.message [])) r.waveform }

                        else
                            Nothing
                  , size =
                        if r.width > 0 && r.height > 0 then
                            Just { width = r.width, height = r.height }

                        else
                            Nothing
                  }
                , r.context
                )
            )


{-| A media message, with the fields the kind has. Its stanza is a `media`
one, and each `<enc>` names the `mediatype`, as robotina's `encAttrs` (`ptt`
for a voice message, as whatsmeow).
-}
media : MediaMessage -> Encoded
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
    { bytes =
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
                            , field f.height Encode.uint32 (Maybe.map .height m.size)
                            , field f.width Encode.uint32 (Maybe.map .width m.size)
                            , Maybe.map (\voice -> ( 5, Encode.uint32 voice.seconds )) m.voice
                            , Maybe.map (\_ -> ( 6, Encode.bool True )) m.voice
                            , Maybe.map (\voice -> ( 19, Encode.bytes voice.waveform )) m.voice
                            ]
                            |> List.sortBy Tuple.first
                        )
                  )
                ]
            )
    , attrs = [ ( "type", "media" ) ]
    , enc =
        [ ( "mediatype"
          , if m.voice == Nothing then
                kindToString m.kind

            else
                "ptt"
          )
        ]
    , meta = []
    }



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
    Decode.map fromInt64 Decode.uint64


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
