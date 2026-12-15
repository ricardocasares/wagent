module GroupTest exposing (suite)

{-| Group metadata and notifications; the metadata cases are robotina's
`Groups.test.ts`.
-}

import Expect
import Json.Decode
import Test
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Group as Group


suite : Test.Test
suite =
    Test.describe "WhatsApp.Group"
        [ Test.test "asks the group for its interactive metadata" <|
            \() ->
                Group.query group "7"
                    |> Expect.equal
                        { tag = "iq"
                        , attrs = [ ( "id", "7" ), ( "to", group ), ( "type", "get" ), ( "xmlns", "w:g2" ) ]
                        , content = BinaryNode.Nodes [ { tag = "query", attrs = [ ( "request", "interactive" ) ], content = BinaryNode.Empty } ]
                        }
        , Test.test "asks for all our groups at once, and reads each" <|
            \() ->
                ( Group.queryAll "7"
                , Group.parseAll (result (node "groups" [] [ node "group" [ ( "id", "14257775567-1395433389" ), ( "subject", "Old friends" ) ] [], node "group" [ ( "subject", "Nameless" ) ] [] ]))
                    |> List.map (\g -> ( g.id, g.subject ))
                )
                    |> Expect.equal
                        ( node "iq" [ ( "id", "7" ), ( "to", "@g.us" ), ( "type", "get" ), ( "xmlns", "w:g2" ) ] [ node "participating" [] [ node "participants" [] [], node "description" [] [] ] ]
                        , [ ( "14257775567-1395433389@g.us", "Old friends" ) ]
                        )
        , Test.test "creates a group, with the phone number of a member who goes by LID" <|
            \() ->
                Group.create { subject = "Colegio", members = [ { jid = alice, phone = alice }, { jid = carolLid, phone = carol } ] } "7"
                    |> Expect.equal
                        (node "iq"
                            [ ( "id", "7" ), ( "to", "@g.us" ), ( "type", "set" ), ( "xmlns", "w:g2" ) ]
                            [ node "create" [ ( "subject", "Colegio" ) ] [ node "participant" [ ( "jid", alice ) ] [], node "participant" [ ( "jid", carolLid ), ( "phone_number", carol ) ] [] ] ]
                        )
        , Test.test "who couldn't be added isn't a member, and goes by every address given" <|
            \() ->
                let
                    answer =
                        result
                            (node "group"
                                [ ( "id", group ), ( "subject", "Colegio" ) ]
                                [ node "participant" [ ( "jid", alice ) ] []
                                , node "participant" [ ( "jid", bob ), ( "error", "403" ) ] [ node "add_request" [ ( "code", "x" ) ] [] ]
                                , node "participant" [ ( "jid", carolLid ), ( "phone_number", carol ), ( "error", "403" ) ] []
                                ]
                            )
                in
                ( Group.parse answer |> Result.map (.participants >> List.map .jid), Group.refused answer, Group.numbers answer )
                    |> Expect.equal ( Ok [ alice ], [ bob, carolLid, carol ], [ ( carolLid, carol ) ] )
        , Test.test "reads the id, subject, owner, addressing and members" <|
            \() ->
                Group.parse full
                    |> Expect.equal
                        (Ok
                            { id = group
                            , subject = "Weekend plans"
                            , owner = Just alice
                            , addressing = Group.Lid
                            , participants =
                                [ { jid = alice, lid = Nothing, role = Group.SuperAdmin }
                                , { jid = bob, lid = Just "55443322@lid", role = Group.Admin }
                                , { jid = carolLid, lid = Nothing, role = Group.Member }
                                , { jid = bob, lid = Nothing, role = Group.Member }
                                ]
                            }
                        )
        , Test.test "keeps a full group JID as it is and defaults to phone number addressing" <|
            \() ->
                Group.parse (result (node "group" [ ( "id", group ), ( "subject", "Plain" ) ] []))
                    |> Expect.equal (Ok { id = group, subject = "Plain", owner = Nothing, addressing = Group.Pn, participants = [] })
        , Test.test "ignores a lid that is not a LID and participants without a jid" <|
            \() ->
                Group.parse (result (node "group" [ ( "id", group ), ( "subject", "Odd" ) ] [ node "participant" [ ( "jid", alice ), ( "lid", bob ) ] [], node "participant" [] [] ]))
                    |> Result.map .participants
                    |> Expect.equal (Ok [ { jid = alice, lid = Nothing, role = Group.Member } ])
        , Test.test "fails with the server error when there is no group" <|
            \() ->
                Group.parse (node "iq" [ ( "type", "error" ), ( "id", "7" ) ] [ node "error" [ ( "code", "403" ), ( "text", "forbidden" ) ] [] ])
                    |> Expect.equal (Err "group metadata: error 403 forbidden")
        , Test.test "fails on a result without a group or without an id" <|
            \() ->
                ( Group.parse (node "iq" [ ( "type", "result" ) ] []), Group.parse (result (node "group" [ ( "subject", "Nameless" ) ] [])) )
                    |> Expect.equal ( Err "group metadata: missing <group>", Err "group metadata: missing group id" )
        , Test.test "metadata round-trips through storage" <|
            \() ->
                Group.parse full
                    |> Result.andThen (\g -> Json.Decode.decodeValue Group.decoder (Group.encode g) |> Result.mapError Json.Decode.errorToString)
                    |> Expect.equal (Group.parse full)
        , Test.test "reads what a w:gp2 notification says" <|
            \() ->
                notification
                    [ node "subject" [ ( "subject", "Road trip" ), ( "s_o", alice ) ] []
                    , node "add" [] [ node "participant" [ ( "jid", carol ) ] [] ]
                    , node "remove" [] [ node "participant" [ ( "jid", bob ) ] [] ]
                    , node "promote" [] [ node "participant" [ ( "jid", carol ) ] [] ]
                    , node "demote" [] [ node "participant" [ ( "jid", alice ) ] [] ]
                    , node "announcement" [] []
                    , node "not_announcement" [] []
                    , node "locked" [] []
                    , node "unlocked" [] []
                    , node "description" [ ( "id", "d1" ) ] [ node "body" [] [] ]
                    , node "leave" [] [ node "participant" [ ( "jid", carol ) ] [] ]
                    , node "picture" [] []
                    ]
                    |> Group.changes
                    |> Expect.equal
                        [ Group.Renamed "Road trip"
                        , Group.Added [ carol ]
                        , Group.Removed [ bob ]
                        , Group.Promoted [ carol ]
                        , Group.Demoted [ alice ]
                        , Group.OnlyAdminsSend
                        , Group.EveryoneSends
                        , Group.OnlyAdminsEdit
                        , Group.EveryoneEdits
                        , Group.Described
                        , Group.Left [ carol ]
                        ]
        , Test.test "a created group comes with its metadata" <|
            \() ->
                notification [ node "create" [] [ node "group" [ ( "id", "120363000000000001" ), ( "subject", "New" ), ( "creator", alice ) ] [ node "participant" [ ( "jid", alice ), ( "type", "superadmin" ) ] [] ] ] ]
                    |> Group.changes
                    |> Expect.equal [ Group.Created { id = group, subject = "New", owner = Just alice, addressing = Group.Pn, participants = [ { jid = alice, lid = Nothing, role = Group.SuperAdmin } ] } ]
        , Test.test "changes update the members, their roles and the subject" <|
            \() ->
                Group.parse full
                    |> Result.map
                        (\g ->
                            List.foldl Group.apply
                                g
                                [ Group.Renamed "Road trip"
                                , Group.Removed [ "55443322@lid" ]
                                , Group.Added [ carol, alice ]
                                , Group.Promoted [ carol ]
                                , Group.Demoted [ "15551230001:2@s.whatsapp.net" ]
                                , Group.Left [ carolLid ]
                                ]
                        )
                    |> Result.map (\g -> ( g.subject, List.map (\p -> ( p.jid, p.role )) g.participants ))
                    |> Expect.equal (Ok ( "Road trip", [ ( alice, Group.Member ), ( bob, Group.Member ), ( carol, Group.Admin ) ] ))
        , Test.test "changes read as lines in the chat" <|
            \() ->
                [ Group.Renamed "Road trip", Group.Added [ carol ], Group.Added [ alice ], Group.Removed [ bob, carol ], Group.Removed [ alice ], Group.Promoted [ bob ], Group.OnlyAdminsSend ]
                    |> List.map (Group.describe name alice)
                    |> Expect.equal
                        [ "Alice changed the subject to “Road trip”"
                        , "Alice added Carol"
                        , "Alice joined"
                        , "Alice removed Bob, Carol"
                        , "Alice left"
                        , "Alice made Bob an admin"
                        , "Alice allowed only admins to send messages"
                        ]
        ]


group : String
group =
    "120363000000000001@g.us"


alice : String
alice =
    "15551230001@s.whatsapp.net"


bob : String
bob =
    "15551230002@s.whatsapp.net"


carol : String
carol =
    "15551230003@s.whatsapp.net"


carolLid : String
carolLid =
    "99887766@lid"


name : String -> String
name jid =
    if jid == alice then
        "Alice"

    else if jid == bob then
        "Bob"

    else
        "Carol"


full : BinaryNode.Node
full =
    result
        (node "group"
            [ ( "id", "120363000000000001" ), ( "subject", "Weekend plans" ), ( "creator", "15551230001:3@s.whatsapp.net" ), ( "creation", "1700000000" ), ( "addressing_mode", "lid" ) ]
            [ node "participant" [ ( "jid", alice ), ( "type", "superadmin" ) ] []
            , node "participant" [ ( "jid", bob ), ( "lid", "55443322@lid" ), ( "type", "admin" ) ] []
            , node "participant" [ ( "jid", carolLid ) ] []
            , node "participant" [ ( "jid", bob ), ( "type", "member" ) ] []
            , node "description" [ ( "id", "d1" ) ] []
            ]
        )


result : BinaryNode.Node -> BinaryNode.Node
result child =
    node "iq" [ ( "from", group ), ( "type", "result" ), ( "id", "7" ) ] [ child ]


notification : List BinaryNode.Node -> BinaryNode.Node
notification children =
    node "notification" [ ( "from", group ), ( "type", "w:gp2" ), ( "participant", alice ), ( "id", "N1" ), ( "t", "1700000100" ) ] children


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
