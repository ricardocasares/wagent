module WhatsApp.Chat exposing
    ( Chats, Entry, Summary, Quote, Revision(..)
    , empty, insert, summaries, messages, timer
    , key, encode, decoder
    )

{-| The messages this device has seen, by chat.

@docs Chats, Entry, Summary, Quote, Revision
@docs empty, insert, summaries, messages, timer
@docs key, encode, decoder

-}

import Dict
import Json.Decode as Decode
import Json.Encode as Encode


type alias Chats =
    Dict.Dict String (Dict.Dict String Entry)


{-| One message as shown: who wrote it (their JID and push name), when
(seconds since the epoch), and what it says; the message it replies to, the
reactions to it by sender user JID, whether it was edited or deleted, and,
for a disappearing-messages notice, the timer it set for the chat (seconds, 0
for off).
-}
type alias Entry =
    { chat : String
    , id : String
    , sender : String
    , name : Maybe String
    , fromMe : Bool
    , timestamp : Int
    , text : String
    , quote : Maybe Quote
    , reactions : Dict.Dict String String
    , revision : Revision
    , timer : Maybe Int
    }


{-| A replied-to message: its id, its author, and its text when the reply
carried it.
-}
type alias Quote =
    { id : String, sender : Maybe String, text : Maybe String }


type Revision
    = Original
    | Edited
    | Deleted


type alias Summary =
    { jid : String, name : Maybe String, last : Entry }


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


{-| The chat's disappearing-messages timer in seconds, as its latest notice
set it; 0 when its messages stay.
-}
timer : String -> Chats -> Int
timer jid chats =
    messages jid chats |> List.filterMap .timer |> List.reverse |> List.head |> Maybe.withDefault 0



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
         ]
            ++ (entry.name |> Maybe.map (\n -> [ ( "name", Encode.string n ) ]) |> Maybe.withDefault [])
            ++ (entry.quote |> Maybe.map (\q -> [ ( "quote", encodeQuote q ) ]) |> Maybe.withDefault [])
            ++ (if Dict.isEmpty entry.reactions then
                    []

                else
                    [ ( "reactions", Encode.dict identity Encode.string entry.reactions ) ]
               )
            ++ (case entry.revision of
                    Original ->
                        []

                    Edited ->
                        [ ( "revision", Encode.string "Edited" ) ]

                    Deleted ->
                        [ ( "revision", Encode.string "Deleted" ) ]
               )
            ++ (entry.timer |> Maybe.map (\t -> [ ( "timer", Encode.int t ) ]) |> Maybe.withDefault [])
        )


encodeQuote : Quote -> Encode.Value
encodeQuote quote =
    Encode.object
        (( "id", Encode.string quote.id )
            :: List.filterMap identity
                [ Maybe.map (\s -> ( "sender", Encode.string s )) quote.sender
                , Maybe.map (\t -> ( "text", Encode.string t )) quote.text
                ]
        )


{-| Entries stored before replies, reactions and edits existed read as plain
originals.
-}
decoder : Decode.Decoder Entry
decoder =
    let
        andMap =
            Decode.map2 (|>)
    in
    Decode.map7 Entry
        (Decode.field "chat" Decode.string)
        (Decode.field "id" Decode.string)
        (Decode.field "sender" Decode.string)
        (Decode.maybe (Decode.field "name" Decode.string))
        (Decode.field "fromMe" Decode.bool)
        (Decode.field "timestamp" Decode.int)
        (Decode.field "text" Decode.string)
        |> andMap
            (Decode.maybe
                (Decode.field "quote"
                    (Decode.map3 Quote
                        (Decode.field "id" Decode.string)
                        (Decode.maybe (Decode.field "sender" Decode.string))
                        (Decode.maybe (Decode.field "text" Decode.string))
                    )
                )
            )
        |> andMap (Decode.oneOf [ Decode.field "reactions" (Decode.dict Decode.string), Decode.succeed Dict.empty ])
        |> andMap
            (Decode.oneOf
                [ Decode.field "revision" Decode.string
                    |> Decode.andThen
                        (\revision ->
                            case revision of
                                "Edited" ->
                                    Decode.succeed Edited

                                "Deleted" ->
                                    Decode.succeed Deleted

                                _ ->
                                    Decode.fail ("unknown revision " ++ revision)
                        )
                , Decode.succeed Original
                ]
            )
        |> andMap (Decode.maybe (Decode.field "timer" Decode.int))
