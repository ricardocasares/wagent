module ChangeTest exposing (suite)

{-| Reactions, edits and revokes on stored entries.
-}

import Dict
import Expect
import Hex
import Test
import WhatsApp.Change as Change
import WhatsApp.Chat as Chat


suite : Test.Test
suite =
    Test.describe "WhatsApp.Change"
        [ Test.test "a reaction is kept per sender, and an empty one takes it back" <|
            \() ->
                chats
                    |> applyAll [ react "1@s.whatsapp.net" "👍", react "2@s.whatsapp.net" "❤️", react "1@s.whatsapp.net" "😂", react "2@s.whatsapp.net" "" ]
                    |> Maybe.map .reactions
                    |> Expect.equal (Just (Dict.fromList [ ( "1@s.whatsapp.net", "😂" ) ]))
        , Test.test "its author edits a message" <|
            \() ->
                Change.apply (by ana (Change.Edit "hola!!")) chats
                    |> Maybe.map (\e -> ( e.text, e.revision ))
                    |> Expect.equal (Just ( "hola!!", Chat.Edited ))
        , Test.test "nobody else edits or deletes it" <|
            \() ->
                [ Change.Edit "mine now", Change.Revoke ]
                    |> List.map (\action -> Change.apply { ana | fromMe = True, action = action } chats)
                    |> Expect.equal [ Nothing, Nothing ]
        , Test.test "in a group, only the member who wrote it" <|
            \() ->
                let
                    group =
                        Chat.insert { entry | chat = "g@g.us", sender = "1:3@s.whatsapp.net" } Chat.empty

                    on change =
                        Change.apply { change | chat = "g@g.us" } group |> Maybe.map .text
                in
                [ on (by ana (Change.Edit "x")), on (by { ana | by = "2@s.whatsapp.net" } (Change.Edit "y")) ]
                    |> Expect.equal [ Just "x", Nothing ]
        , Test.test "a revoke deletes the message, its quote and its reactions" <|
            \() ->
                chats
                    |> applyAll [ react "2@s.whatsapp.net" "👍", by ana Change.Revoke ]
                    |> Maybe.map (\e -> ( e.text, e.revision, ( e.quote, Dict.size e.reactions ) ))
                    |> Expect.equal (Just ( "This message was deleted", Chat.Deleted, ( Nothing, 0 ) ))
        , Test.test "a vote finds its poll from the voter's other chat, and nothing else takes votes" <|
            \() ->
                let
                    -- Baileys' vote for "Sushi 🍣" in 3EB0POLL.
                    vote =
                        { chat = "111@lid"
                        , id = "3EB0POLL"
                        , by = "4915550001@s.whatsapp.net"
                        , fromMe = False
                        , action =
                            Change.Vote
                                { name = Just "Ana"
                                , creators = [ "15551234567@s.whatsapp.net" ]
                                , voters = [ "111@lid", "4915550001@s.whatsapp.net" ]
                                , payload = Hex.toBytes "545459c75e2c0b48acec7ca1a3a7d0d81a3d612b4ae3e981320ee06f072c986c1ac995bece39c35e7c0af0623936d898a48e"
                                , iv = Hex.toBytes "0102030405060708090a0b0c"
                                }
                        }

                    poll =
                        { options = [ "Pizza", "Sushi 🍣" ], multiple = False, secret = Hex.toBytes "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f" }

                    votes kind =
                        case Change.apply vote (Chat.insert { entry | chat = "4915550001@s.whatsapp.net", id = "3EB0POLL", fromMe = True, kind = kind } Chat.empty) |> Maybe.map .kind of
                            Just (Chat.Poll _ counted) ->
                                Dict.toList counted

                            _ ->
                                []
                in
                [ votes (Chat.Poll poll Dict.empty), votes Chat.Said ]
                    |> Expect.equal [ [ ( "4915550001@s.whatsapp.net", { name = Just "Ana", options = [ "Sushi 🍣" ] } ) ], [] ]
        , Test.test "a deleted message, a notice or an unknown one doesn't change" <|
            \() ->
                [ Change.apply (react "2@s.whatsapp.net" "👍") (Chat.insert { entry | revision = Chat.Deleted } Chat.empty)
                , Change.apply (react "2@s.whatsapp.net" "👍") (Chat.insert { entry | timer = Just 86400 } Chat.empty)
                , Change.apply { ana | id = "B", action = Change.Revoke } chats
                ]
                    |> Expect.equal [ Nothing, Nothing, Nothing ]
        ]


entry : Chat.Entry
entry =
    { chat = "1@s.whatsapp.net"
    , id = "A"
    , sender = "1@s.whatsapp.net"
    , name = Just "Ana"
    , fromMe = False
    , timestamp = 100
    , text = "hola"
    , kind = Chat.Said
    , status = Chat.Delivered
    , quote = Just { id = "Q", sender = Nothing, text = Just "¿?" }
    , reactions = Dict.empty
    , revision = Chat.Original
    , timer = Nothing
    }


chats : Chat.Chats
chats =
    Chat.insert entry Chat.empty


ana : Change.Change
ana =
    { chat = "1@s.whatsapp.net", id = "A", by = "1@s.whatsapp.net", fromMe = False, action = Change.Revoke }


by : Change.Change -> Change.Action -> Change.Change
by change action =
    { change | action = action }


react : String -> String -> Change.Change
react sender emoji =
    { ana | by = sender, fromMe = sender == "2@s.whatsapp.net", action = Change.React emoji }


{-| Applies each change to the entry as the one before left it.
-}
applyAll : List Change.Change -> Chat.Chats -> Maybe Chat.Entry
applyAll changes start =
    List.foldl
        (\change ( current, last ) ->
            case Change.apply change current of
                Just changed ->
                    ( Chat.insert changed current, Just changed )

                Nothing ->
                    ( current, last )
        )
        ( start, Nothing )
        changes
        |> Tuple.second
