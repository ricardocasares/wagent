module WhatsApp.Chat exposing
    ( Chats, Entry, Kind(..), Summary
    , empty, insert, summaries, messages
    , key, encode, decoder
    , Status(..), get, advance, unread
    )

{-| The messages this device has seen, by chat.

@docs Chats, Entry, Kind, Summary
@docs empty, insert, summaries, messages
@docs key, encode, decoder
@docs Status, get, advance, unread

-}

import Dict
import Json.Decode as Decode
import Json.Encode as Encode


type alias Chats =
    Dict.Dict String (Dict.Dict String Entry)


{-| One message as shown: who wrote it (their JID and push name), when
(seconds since the epoch), what it says, and how far it got.
-}
type alias Entry =
    { chat : String
    , id : String
    , sender : String
    , name : Maybe String
    , fromMe : Bool
    , timestamp : Int
    , text : String
    , kind : Kind
    , status : Status
    }


{-| Something someone said, or a line about the chat itself (a group's
subject changed, someone joined).
-}
type Kind
    = Said
    | Info


{-| How far a message got, as WhatsApp counts it. Ours go `Pending` (not yet
acked by the server), `Sent`, `Delivered`, `Read`, `Played`, or `Failed` when
the server rejected it. Someone else's are `Delivered` (we sent the delivery
receipt) until we read them.
-}
type Status
    = Failed
    | Pending
    | Sent
    | Delivered
    | Read
    | Played


{-| A chat, with the number of messages from the other side we haven't read.
-}
type alias Summary =
    { jid : String, name : Maybe String, last : Entry, unread : Int }


empty : Chats
empty =
    Dict.empty


insert : Entry -> Chats -> Chats
insert entry =
    Dict.update entry.chat (Maybe.withDefault Dict.empty >> Dict.insert entry.id entry >> Just)


{-| Chats, most recent first, named after the other side's push name.
-}
summaries : Chats -> List Summary
summaries chats =
    chats
        |> Dict.toList
        |> List.filterMap
            (\( jid, entries ) ->
                let
                    sorted =
                        sortEntries (Dict.values entries)
                in
                List.head (List.reverse sorted)
                    |> Maybe.map
                        (\last ->
                            { jid = jid
                            , name = sorted |> List.filter (not << .fromMe) |> List.filterMap .name |> List.reverse |> List.head
                            , last = last
                            , unread = List.length (List.filter isUnread sorted)
                            }
                        )
            )
        |> List.sortBy (\s -> negate s.last.timestamp)


{-| A chat's messages, oldest first.
-}
messages : String -> Chats -> List Entry
messages jid chats =
    Dict.get jid chats |> Maybe.map (Dict.values >> sortEntries) |> Maybe.withDefault []


sortEntries : List Entry -> List Entry
sortEntries =
    List.sortBy (\e -> ( e.timestamp, e.id ))


get : String -> String -> Chats -> Maybe Entry
get chat id chats =
    Dict.get chat chats |> Maybe.andThen (Dict.get id)


{-| The entry at a later status; `Nothing` when that would not move it
forward. `Failed` always applies; anything after it does too.
-}
advance : Status -> Entry -> Maybe Entry
advance status entry =
    if status == Failed || rank status > rank entry.status then
        Just { entry | status = status }

    else
        Nothing


rank : Status -> Int
rank status =
    case status of
        Failed ->
            0

        Pending ->
            1

        Sent ->
            2

        Delivered ->
            3

        Read ->
            4

        Played ->
            5


{-| The messages of a chat the other side wrote that we haven't read, oldest
first.
-}
unread : String -> Chats -> List Entry
unread jid chats =
    List.filter isUnread (messages jid chats)


isUnread : Entry -> Bool
isUnread entry =
    not entry.fromMe && rank entry.status < rank Read



-- STORAGE


key : Entry -> String
key entry =
    "message:" ++ entry.chat ++ ":" ++ entry.id


encode : Entry -> Encode.Value
encode entry =
    Encode.object
        ([ ( "chat", Encode.string entry.chat )
         , ( "id", Encode.string entry.id )
         , ( "sender", Encode.string entry.sender )
         , ( "fromMe", Encode.bool entry.fromMe )
         , ( "timestamp", Encode.int entry.timestamp )
         , ( "text", Encode.string entry.text )
         , ( "status", Encode.string (statusToString entry.status) )
         ]
            ++ (entry.name |> Maybe.map (\n -> [ ( "name", Encode.string n ) ]) |> Maybe.withDefault [])
            ++ (case entry.kind of
                    Said ->
                        []

                    Info ->
                        [ ( "kind", Encode.string "info" ) ]
               )
        )


{-| Entries stored before kinds were kept are things said; before statuses
were kept, ours count as sent and theirs as read.
-}
decoder : Decode.Decoder Entry
decoder =
    Decode.succeed Entry
        |> andMap (Decode.field "chat" Decode.string)
        |> andMap (Decode.field "id" Decode.string)
        |> andMap (Decode.field "sender" Decode.string)
        |> andMap (Decode.maybe (Decode.field "name" Decode.string))
        |> andMap (Decode.field "fromMe" Decode.bool)
        |> andMap (Decode.field "timestamp" Decode.int)
        |> andMap (Decode.field "text" Decode.string)
        |> andMap
            (Decode.maybe (Decode.field "kind" Decode.string)
                |> Decode.andThen
                    (\kind ->
                        case kind of
                            Nothing ->
                                Decode.succeed Said

                            Just "info" ->
                                Decode.succeed Info

                            Just other ->
                                Decode.fail ("unknown entry kind " ++ other)
                    )
            )
        |> andMap
            (Decode.field "fromMe" Decode.bool
                |> Decode.andThen
                    (\fromMe ->
                        Decode.maybe (Decode.field "status" statusDecoder)
                            |> Decode.map
                                (Maybe.withDefault
                                    (if fromMe then
                                        Sent

                                     else
                                        Read
                                    )
                                )
                    )
            )


andMap : Decode.Decoder a -> Decode.Decoder (a -> b) -> Decode.Decoder b
andMap =
    Decode.map2 (|>)


statusToString : Status -> String
statusToString status =
    case status of
        Failed ->
            "Failed"

        Pending ->
            "Pending"

        Sent ->
            "Sent"

        Delivered ->
            "Delivered"

        Read ->
            "Read"

        Played ->
            "Played"


statusDecoder : Decode.Decoder Status
statusDecoder =
    Decode.string
        |> Decode.andThen
            (\s ->
                case s of
                    "Failed" ->
                        Decode.succeed Failed

                    "Pending" ->
                        Decode.succeed Pending

                    "Sent" ->
                        Decode.succeed Sent

                    "Delivered" ->
                        Decode.succeed Delivered

                    "Read" ->
                        Decode.succeed Read

                    "Played" ->
                        Decode.succeed Played

                    _ ->
                        Decode.fail ("unknown status " ++ s)
            )
