module PresenceTest exposing (suite)

{-| Reading and writing `<presence>` and `<chatstate>`.
-}

import Expect
import Test
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Presence as Presence


suite : Test.Test
suite =
    Test.describe "Presence"
        [ Test.test "a presence without a type is available" <|
            \() ->
                Presence.parse (node "presence" [ ( "from", ana ) ] [])
                    |> Expect.equal (Just ( ana, Presence.Available ))
        , Test.test "unavailable carries when they were last seen" <|
            \() ->
                Presence.parse (node "presence" [ ( "from", ana ), ( "type", "unavailable" ), ( "last", "1765700000" ) ] [])
                    |> Expect.equal (Just ( ana, Presence.Unavailable (Just 1765700000) ))
        , Test.test "a hidden last seen is unavailable without a time" <|
            \() ->
                Presence.parse (node "presence" [ ( "from", ana ), ( "type", "unavailable" ), ( "last", "deny" ) ] [])
                    |> Expect.equal (Just ( ana, Presence.Unavailable Nothing ))
        , Test.test "composing is typing, paused is back to online" <|
            \() ->
                List.map Presence.parse
                    [ node "chatstate" [ ( "from", ana ) ] [ node "composing" [] [] ]
                    , node "chatstate" [ ( "from", ana ) ] [ node "paused" [] [] ]
                    ]
                    |> Expect.equal [ Just ( ana, Presence.Composing ), Just ( ana, Presence.Available ) ]
        , Test.test "other stanzas, a missing sender or an unknown state say nothing" <|
            \() ->
                List.map Presence.parse
                    [ node "chatstate" [ ( "from", ana ) ] [ node "dancing" [] [] ]
                    , node "chatstate" [] [ node "composing" [] [] ]
                    , node "presence" [ ( "from", ana ), ( "type", "subscribe" ) ] []
                    , node "message" [ ( "from", ana ) ] []
                    ]
                    |> Expect.equal [ Nothing, Nothing, Nothing, Nothing ]
        , Test.test "announces us under our push name, without @" <|
            \() ->
                [ Presence.announce { available = True, name = "Rick@home" }, Presence.announce { available = False, name = "Rick" } ]
                    |> List.map .attrs
                    |> Expect.equal [ [ ( "name", "Rickhome" ), ( "type", "available" ) ], [ ( "name", "Rick" ), ( "type", "unavailable" ) ] ]
        , Test.test "subscribes to a contact" <|
            \() ->
                Presence.subscribe ana
                    |> Expect.equal (node "presence" [ ( "type", "subscribe" ), ( "to", ana ) ] [])
        , Test.test "tells a chat we are typing, or stopped" <|
            \() ->
                [ Presence.chatstate { from = me, to = ana, composing = True }, Presence.chatstate { from = me, to = ana, composing = False } ]
                    |> Expect.equal
                        [ node "chatstate" [ ( "from", me ), ( "to", ana ) ] [ node "composing" [] [] ]
                        , node "chatstate" [ ( "from", me ), ( "to", ana ) ] [ node "paused" [] [] ]
                        ]
        ]


node : String -> List ( String, String ) -> List BinaryNode.Node -> BinaryNode.Node
node tag attrs children =
    { tag = tag
    , attrs = attrs
    , content =
        if List.isEmpty children then
            BinaryNode.Empty

        else
            BinaryNode.Nodes children
    }


ana : String
ana =
    "4915550001@s.whatsapp.net"


me : String
me =
    "15551234567:7@s.whatsapp.net"
