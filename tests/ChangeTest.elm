module ChangeTest exposing (suite)

{-| Reactions, edits and revokes on stored entries.
-}

import Dict
import Expect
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
