module WhatsApp.HistorySync exposing
    ( Queue, Job, Current(..), Import, empty, wanted
    , Item, Chunk, Conversation, inflate, open, slice, conversation, batch
    )

{-| History sync: after linking, the phone sends our chats in chunks, each
announced by a `HistorySyncNotification` from our own account. A chunk is a
zlib-compressed `HistorySync` protobuf, inline in the notification or as an
encrypted blob on the media CDN. A port of robotina's `HistorySync.ts`.

Chunks are handled one at a time, in the order they arrive, and each a step
at a time, so the page stays responsive: a chunk is inflated, then opened (its
conversations still undecoded), then its conversations are read a slice at a
time and their messages imported a batch at a time.

@docs Queue, Job, Current, Import, empty, wanted
@docs Item, Chunk, Conversation, inflate, open, slice, conversation, batch

-}

import Bytes
import Dict
import Flate
import Protobuf.Decode as Decode
import Protobuf.Types.Int64 as Int64
import WhatsApp.Chat as Chat
import WhatsApp.Jid as Jid
import WhatsApp.Message as Message
import WhatsApp.Messages as Messages


{-| The chunks waiting, oldest first, and the one being handled.
-}
type alias Queue =
    { jobs : List Job, current : Current }


{-| A chunk, announced by our phone's message `id`.
-}
type alias Job =
    { id : String, history : Message.History }


{-| `Inflating` holds a chunk as it came (decrypted), `Opening` what it
inflates to.
-}
type Current
    = Idle
    | Fetching Job
    | Inflating Bytes.Bytes
    | Opening Bytes.Bytes
    | Importing Import


{-| A chunk on its way in: the conversations not read yet, the messages read
and not imported yet, and what the authors of those read so far call
themselves, by JID (the last name of several).
-}
type alias Import =
    { conversations : List Bytes.Bytes, items : List Item, names : Dict.Dict String String }


empty : Queue
empty =
    { jobs = [], current = Idle }


{-| Whether a chunk holds conversations to import: the initial bootstrap,
recent and on-demand chunks, or what people call themselves. The full history
is not asked for, and status posts and non-blocking data have nowhere to go
here.
-}
wanted : Message.History -> Bool
wanted history =
    List.member history.sync [ initialBootstrap, recent, pushNames, onDemand ]


initialBootstrap : Int
initialBootstrap =
    0


full : Int
full =
    2


recent : Int
recent =
    3


pushNames : Int
pushNames =
    4


onDemand : Int
onDemand =
    6


{-| A message of the history, as a chat entry, with its media.
-}
type alias Item =
    { entry : Chat.Entry, media : Maybe Message.MediaMessage }


{-| What a chunk brings besides its conversations (undecoded, oldest first):
the phone numbers of LIDs, and what people call themselves, by JID.
-}
type alias Chunk =
    { conversations : List Bytes.Bytes, numbers : List ( String, String ), names : List ( String, String ) }


{-| What a conversation brings: its messages, the phone number of its LID,
and what the group is called, by JID.
-}
type alias Conversation =
    { items : List Item, numbers : List ( String, String ), names : List ( String, String ) }


inflate : Bytes.Bytes -> Result String Bytes.Bytes
inflate compressed =
    Flate.inflateZlib compressed |> Result.fromMaybe "the history chunk does not inflate"


{-| Decodes an inflated chunk, leaving its conversations for `conversation`.
-}
open : Bytes.Bytes -> Result String Chunk
open inflated =
    case Decode.decode historySync inflated of
        Nothing ->
            Err "the history chunk is not a HistorySync"

        Just sync ->
            if List.member sync.sync [ initialBootstrap, full, recent, onDemand ] then
                Ok { conversations = List.reverse sync.conversations, numbers = sync.numbers, names = [] }

            else if sync.sync == pushNames then
                Ok { conversations = [], numbers = sync.numbers, names = sync.names }

            else
                Ok { conversations = [], numbers = [], names = [] }


{-| The next conversations to read, about 250 kB of them (some 20 ms of
decoding) and at least one, and those left.
-}
slice : List Bytes.Bytes -> ( List Bytes.Bytes, List Bytes.Bytes )
slice conversations =
    let
        go room taken left =
            case left of
                next :: rest ->
                    if room > 0 then
                        go (room - Bytes.width next) (next :: taken) rest

                    else
                        ( List.reverse taken, left )

                [] ->
                    ( List.reverse taken, [] )
    in
    go 250000 [] conversations


{-| Reads a conversation: each message with a chat, an id and something to
show becomes an entry. `me` is our JID, the sender of our own messages.
Incoming messages are named after the sender's push name, or in a direct
chat, the name the chat has on the phone. `Nothing` when it doesn't decode.
-}
conversation : String -> Bytes.Bytes -> Maybe Conversation
conversation me bytes =
    Decode.decode conversationDecoder bytes
        |> Maybe.map
            (\decoded ->
                { items = conversationItems me decoded
                , numbers = conversationNumbers decoded
                , names = groupName decoded |> Maybe.map List.singleton |> Maybe.withDefault []
                }
            )


{-| The next batch to import (robotina stores 500 messages at a time) and
what is left.
-}
batch : List Item -> ( List Item, List Item )
batch remaining =
    ( List.take 500 remaining, List.drop 500 remaining )


conversationNumbers : Thread -> List ( String, String )
conversationNumbers thread =
    List.filterMap (Maybe.andThen (Jid.numbered thread.id)) [ thread.phone, thread.lid ]


{-| The other names come with the messages.
-}
groupName : Thread -> Maybe ( String, String )
groupName thread =
    if Jid.isGroup thread.id then
        Maybe.map (Tuple.pair thread.id) thread.name

    else
        Nothing


conversationItems : String -> Thread -> List Item
conversationItems me thread =
    let
        group =
            Maybe.map .server (Jid.parse thread.id) == Just "g.us"
    in
    if thread.id == "" then
        []

    else
        List.filterMap
            (\info ->
                case ( info.chat, info.id, info.message |> Maybe.andThen Message.decode ) of
                    ( Just chat, Just id, Just message ) ->
                        Messages.text message.body
                            |> Maybe.map
                                (\t ->
                                    { entry =
                                        { chat = chat
                                        , id = id
                                        , sender =
                                            if info.fromMe then
                                                me

                                            else
                                                info.participant |> Maybe.withDefault chat
                                        , name =
                                            if info.fromMe then
                                                Nothing

                                            else if group then
                                                info.pushName

                                            else
                                                orElse thread.name info.pushName
                                        , fromMe = info.fromMe
                                        , timestamp = info.timestamp
                                        , text = t
                                        , kind = Chat.Said
                                        , status =
                                            if info.fromMe then
                                                Chat.Sent

                                            else
                                                Chat.Read
                                        , quote =
                                            message.context.quote
                                                |> Maybe.map (\q -> { id = q.id, sender = q.participant, text = Maybe.andThen Messages.text q.message })
                                        , reactions = Dict.empty
                                        , revision = Chat.Original
                                        , timer =
                                            case message.body of
                                                Message.Disappearing seconds ->
                                                    Just seconds

                                                _ ->
                                                    Nothing
                                        }
                                    , media =
                                        case message.body of
                                            Message.Media m ->
                                                Just m

                                            _ ->
                                                Nothing
                                    }
                                )

                    _ ->
                        Nothing
            )
            (List.reverse thread.messages)



-- PROTOBUF


type alias HistorySync =
    { sync : Int, conversations : List Bytes.Bytes, numbers : List ( String, String ), names : List ( String, String ) }


type alias Thread =
    { id : String, messages : List WebMessage, name : Maybe String, phone : Maybe String, lid : Maybe String }


{-| A `WebMessageInfo`: its key, content (decoded when used) and timestamp.
-}
type alias WebMessage =
    { chat : Maybe String
    , fromMe : Bool
    , id : Maybe String
    , participant : Maybe String
    , message : Maybe Bytes.Bytes
    , timestamp : Int
    , pushName : Maybe String
    }


{-| Repeated fields are collected newest first (appending would be
quadratic) and reversed where they are read.
-}
historySync : Decode.Decoder HistorySync
historySync =
    let
        mapping =
            Decode.message { phone = "", lid = "" }
                [ Decode.optional 1 Decode.string (\v r -> { r | phone = v })
                , Decode.optional 2 Decode.string (\v r -> { r | lid = v })
                ]
                |> Decode.map (\r -> Jid.numbered r.lid r.phone)

        pushName =
            Decode.message ( "", "" )
                [ Decode.optional 1 Decode.string (\v -> Tuple.mapFirst (always v))
                , Decode.optional 2 Decode.string (\v -> Tuple.mapSecond (always v))
                ]
    in
    Decode.message { sync = 0, conversations = [], numbers = [], names = [] }
        [ Decode.optional 1 Decode.int32 (\v r -> { r | sync = v })
        , Decode.repeated 2 Decode.bytes (\_ -> []) (\v r -> { r | conversations = v ++ r.conversations })
        , Decode.repeated 7 pushName (\_ -> []) (\v r -> { r | names = v ++ r.names })
        , Decode.repeated 15 mapping (\_ -> []) (\v r -> { r | numbers = List.filterMap identity v ++ r.numbers })
        ]


conversationDecoder : Decode.Decoder Thread
conversationDecoder =
    Decode.message { id = "", messages = [], name = Nothing, displayName = Nothing, username = Nothing, phone = Nothing, lid = Nothing }
        [ Decode.optional 1 Decode.string (\v r -> { r | id = v })
        , Decode.repeated 2 historySyncMsg (\_ -> []) (\v r -> { r | messages = v ++ r.messages })
        , Decode.optional 13 (Decode.map nonEmpty Decode.string) (\v r -> { r | name = v })
        , Decode.optional 38 (Decode.map nonEmpty Decode.string) (\v r -> { r | displayName = v })
        , Decode.optional 39 (Decode.map nonEmpty Decode.string) (\v r -> { r | phone = v })
        , Decode.optional 42 (Decode.map nonEmpty Decode.string) (\v r -> { r | lid = v })
        , Decode.optional 43 (Decode.map nonEmpty Decode.string) (\v r -> { r | username = v })
        ]
        |> Decode.map (\r -> { id = r.id, messages = r.messages, name = orElse r.displayName (orElse r.name r.username), phone = r.phone, lid = r.lid })


{-| A `HistorySyncMsg`: the `WebMessageInfo` in field 1.
-}
historySyncMsg : Decode.Decoder WebMessage
historySyncMsg =
    Decode.message { chat = Nothing, fromMe = False, id = Nothing, participant = Nothing, message = Nothing, timestamp = 0, pushName = Nothing }
        [ Decode.optional 1 webMessage always ]


webMessage : Decode.Decoder WebMessage
webMessage =
    let
        key =
            Decode.message { chat = Nothing, fromMe = False, id = Nothing, participant = Nothing }
                [ Decode.optional 1 (Decode.map nonEmpty Decode.string) (\v r -> { r | chat = v })
                , Decode.optional 2 Decode.bool (\v r -> { r | fromMe = v })
                , Decode.optional 3 (Decode.map nonEmpty Decode.string) (\v r -> { r | id = v })
                , Decode.optional 4 (Decode.map nonEmpty Decode.string) (\v r -> { r | participant = v })
                ]
    in
    Decode.message { chat = Nothing, fromMe = False, id = Nothing, participant = Nothing, message = Nothing, timestamp = 0, pushName = Nothing }
        [ Decode.optional 1 key (\k r -> { r | chat = k.chat, fromMe = k.fromMe, id = k.id, participant = orElse k.participant r.participant })
        , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | message = v })
        , Decode.optional 3 uint64 (\v r -> { r | timestamp = v })
        , Decode.optional 5 (Decode.map nonEmpty Decode.string) (\v r -> { r | participant = orElse r.participant v })
        , Decode.optional 19 (Decode.map nonEmpty Decode.string) (\v r -> { r | pushName = v })
        ]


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


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s


orElse : Maybe a -> Maybe a -> Maybe a
orElse first second =
    case first of
        Just _ ->
            first

        Nothing ->
            second
