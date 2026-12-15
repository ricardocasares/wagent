module WhatsApp.Chat exposing
    ( Chats, Entry, Summary
    , empty, insert, remove, summaries, messages
    , key, encode, decoder
    )

{-| The messages this device has seen, by chat.

@docs Chats, Entry, Summary
@docs empty, insert, remove, summaries, messages
@docs key, encode, decoder

-}

import Dict
import Json.Decode as Decode
import Json.Encode as Encode


type alias Chats =
    Dict.Dict String (Dict.Dict String Entry)


{-| One message as shown: who wrote it (their JID and push name), when
(seconds since the epoch), and what it says.
-}
type alias Entry =
    { chat : String
    , id : String
    , sender : String
    , name : Maybe String
    , fromMe : Bool
    , timestamp : Int
    , text : String
    }


type alias Summary =
    { jid : String, name : Maybe String, last : Entry }


empty : Chats
empty =
    Dict.empty


insert : Entry -> Chats -> Chats
insert entry =
    Dict.update entry.chat (Maybe.withDefault Dict.empty >> Dict.insert entry.id entry >> Just)


{-| Drops a message (by chat and id).
-}
remove : String -> String -> Chats -> Chats
remove chat id =
    Dict.update chat
        (Maybe.map (Dict.remove id)
            >> Maybe.andThen
                (\entries ->
                    if Dict.isEmpty entries then
                        Nothing

                    else
                        Just entries
                )
        )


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
        )


decoder : Decode.Decoder Entry
decoder =
    Decode.map7 Entry
        (Decode.field "chat" Decode.string)
        (Decode.field "id" Decode.string)
        (Decode.field "sender" Decode.string)
        (Decode.maybe (Decode.field "name" Decode.string))
        (Decode.field "fromMe" Decode.bool)
        (Decode.field "timestamp" Decode.int)
        (Decode.field "text" Decode.string)
