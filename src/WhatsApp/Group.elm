module WhatsApp.Group exposing
    ( Group, Participant, Role(..), Addressing(..)
    , query, parse, queryAll, parseAll, mode
    , create, refused, numbers
    , Change(..), changes, apply, describe
    , key, encode, decoder
    )

{-| Group metadata: the `w:g2` query that asks for it, the one that creates a
group, the parser for the answer to both, and the `w:gp2` notifications that change it.

    <iq to=group type=get xmlns=w:g2><query request=interactive/></iq>
    ->
    <iq type=result>
      <group id subject creator addressing_mode ...>
        <participant jid [lid] [type=admin|superadmin]/>...
      </group>
    </iq>

Only what messaging and the chat list need is kept: the id, the subject, the
creator, how members are addressed and the member list. A port of robotina's
`Groups.ts`; the notifications follow Baileys' `handleGroupNotification`.

@docs Group, Participant, Role, Addressing
@docs query, parse, queryAll, parseAll, mode
@docs create, refused, numbers
@docs Change, changes, apply, describe
@docs key, encode, decoder

-}

import Json.Decode as Decode
import Json.Encode as Encode
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Jid as Jid


{-| `id` is always a full `@g.us` JID, `owner` the creator without a device.
-}
type alias Group =
    { id : String
    , subject : String
    , owner : Maybe String
    , addressing : Addressing
    , participants : List Participant
    }


{-| A member as the group lists it (a phone number or LID JID), with their
LID when the server says so.
-}
type alias Participant =
    { jid : String, lid : Maybe String, role : Role }


type Role
    = Member
    | Admin
    | SuperAdmin


{-| `Lid` when the group addresses its members by LID, which also decides the
identity our sender key is filed under.
-}
type Addressing
    = Pn
    | Lid



-- QUERY


{-| The query for the full metadata of one group.
-}
query : String -> String -> BinaryNode.Node
query group id =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", group ), ( "type", "get" ), ( "xmlns", "w:g2" ) ]
    , content = BinaryNode.Nodes [ { tag = "query", attrs = [ ( "request", "interactive" ) ], content = BinaryNode.Empty } ]
    }


{-| The query for the metadata of every group we are in.
-}
queryAll : String -> BinaryNode.Node
queryAll id =
    let
        empty tag =
            { tag = tag, attrs = [], content = BinaryNode.Empty }
    in
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", "@g.us" ), ( "type", "get" ), ( "xmlns", "w:g2" ) ]
    , content = BinaryNode.Nodes [ { tag = "participating", attrs = [], content = BinaryNode.Nodes [ empty "participants", empty "description" ] } ]
    }


{-| The groups in the answer to `queryAll`.
-}
parseAll : BinaryNode.Node -> List Group
parseAll result =
    BinaryNode.child "groups" result
        |> Maybe.map (BinaryNode.children "group")
        |> Maybe.withDefault []
        |> List.filterMap (\group -> parse { result | content = BinaryNode.Nodes [ group ] } |> Result.toMaybe)


{-| Reads the `<group>` of a metadata result (or of a `<create>`
notification). A bare id becomes a `@g.us` JID; participants without a `jid`
are skipped, and so are those who couldn't be added (`refused`).
-}
parse : BinaryNode.Node -> Result String Group
parse result =
    case BinaryNode.child "group" result of
        Just group ->
            case BinaryNode.attr "id" group of
                Just id ->
                    Ok
                        { id =
                            if String.contains "@" id then
                                id

                            else
                                id ++ "@g.us"
                        , subject = Maybe.withDefault "" (BinaryNode.attr "subject" group)
                        , owner = BinaryNode.attr "creator" group |> Maybe.andThen Jid.parse |> Maybe.map Jid.user
                        , addressing =
                            if BinaryNode.attr "addressing_mode" group == Just "lid" then
                                Lid

                            else
                                Pn
                        , participants = List.filterMap participant (BinaryNode.children "participant" group |> List.filter (BinaryNode.attr "error" >> (==) Nothing))
                        }

                Nothing ->
                    Err "group metadata: missing group id"

        Nothing ->
            case BinaryNode.child "error" result of
                Just error ->
                    Err ("group metadata: error " ++ Maybe.withDefault "" (BinaryNode.attr "code" error) ++ " " ++ Maybe.withDefault "" (BinaryNode.attr "text" error))

                Nothing ->
                    Err "group metadata: missing <group>"


{-| Creates a group with these members, besides us. The server answers
`400 bad-request` to a LID without its `phone` number.
-}
create : { subject : String, members : List { a | jid : String, phone : String } } -> String -> BinaryNode.Node
create group id =
    let
        member { jid, phone } =
            { tag = "participant"
            , attrs =
                ( "jid", jid )
                    :: (if jid == phone then
                            []

                        else
                            [ ( "phone_number", phone ) ]
                       )
            , content = BinaryNode.Empty
            }
    in
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", "@g.us" ), ( "type", "set" ), ( "xmlns", "w:g2" ) ]
    , content =
        BinaryNode.Nodes
            [ { tag = "create"
              , attrs = [ ( "subject", group.subject ) ]
              , content = BinaryNode.Nodes (List.map member group.members)
              }
            ]
    }


{-| Who the server didn't add to a group it created, by every address it
gives: it marks them with an `error` (403 when their privacy settings ask for
an invitation).
-}
refused : BinaryNode.Node -> List String
refused result =
    BinaryNode.child "group" result
        |> Maybe.map (BinaryNode.children "participant")
        |> Maybe.withDefault []
        |> List.filter (BinaryNode.attr "error" >> (/=) Nothing)
        |> List.concatMap (\node -> List.filterMap (\name -> BinaryNode.attr name node) [ "jid", "phone_number", "lid" ])


{-| The members' LIDs with their phone numbers, wherever the node lists them.
-}
numbers : BinaryNode.Node -> List ( String, String )
numbers node =
    case ( node.tag, node.content ) of
        ( "participant", _ ) ->
            List.filterMap (\name -> Maybe.map2 Jid.numbered (BinaryNode.attr "jid" node) (BinaryNode.attr name node) |> Maybe.andThen identity) [ "phone_number", "lid" ]

        ( _, BinaryNode.Nodes children ) ->
            List.concatMap numbers children

        _ ->
            []


participant : BinaryNode.Node -> Maybe Participant
participant node =
    BinaryNode.attr "jid" node
        |> Maybe.map
            (\jid ->
                { jid = jid
                , lid =
                    BinaryNode.attr "lid" node
                        |> Maybe.andThen
                            (Jid.parse
                                >> Maybe.andThen
                                    (\l ->
                                        if l.server == "lid" then
                                            Just (Jid.toString l)

                                        else
                                            Nothing
                                    )
                            )
                , role = role (BinaryNode.attr "type" node)
                }
            )


role : Maybe String -> Role
role kind =
    case kind of
        Just "admin" ->
            Admin

        Just "superadmin" ->
            SuperAdmin

        _ ->
            Member


{-| The `addressing_mode` attribute.
-}
mode : Addressing -> String
mode addressing =
    case addressing of
        Pn ->
            "pn"

        Lid ->
            "lid"



-- NOTIFICATIONS


{-| What a `<notification type=w:gp2>` says happened to the group. Member
lists are the JIDs it names.
-}
type Change
    = Created Group
    | Renamed String
    | Added (List String)
    | Removed (List String)
    | Left (List String)
    | Promoted (List String)
    | Demoted (List String)
    | Described
    | OnlyAdminsSend
    | EveryoneSends
    | OnlyAdminsEdit
    | EveryoneEdits


{-| The changes a `w:gp2` notification carries, one per child it
understands.
-}
changes : BinaryNode.Node -> List Change
changes notification =
    case notification.content of
        BinaryNode.Nodes children ->
            List.filterMap change children

        _ ->
            []


change : BinaryNode.Node -> Maybe Change
change node =
    let
        members =
            List.filterMap (BinaryNode.attr "jid") (BinaryNode.children "participant" node)
    in
    case node.tag of
        "create" ->
            parse node |> Result.toMaybe |> Maybe.map Created

        "subject" ->
            BinaryNode.attr "subject" node |> Maybe.map Renamed

        "add" ->
            Just (Added members)

        "remove" ->
            Just (Removed members)

        "leave" ->
            Just (Left members)

        "promote" ->
            Just (Promoted members)

        "demote" ->
            Just (Demoted members)

        "description" ->
            Just Described

        "announcement" ->
            Just OnlyAdminsSend

        "not_announcement" ->
            Just EveryoneSends

        "locked" ->
            Just OnlyAdminsEdit

        "unlocked" ->
            Just EveryoneEdits

        _ ->
            Nothing


{-| The metadata after a change.
-}
apply : Change -> Group -> Group
apply which group =
    let
        named jids p =
            List.any (\jid -> sameUser jid p.jid || Maybe.withDefault False (Maybe.map (sameUser jid) p.lid)) jids

        withRole jids r =
            { group
                | participants =
                    List.map
                        (\p ->
                            if named jids p then
                                { p | role = r }

                            else
                                p
                        )
                        group.participants
            }

        without jids =
            { group | participants = List.filter (\p -> not (named jids p)) group.participants }
    in
    case which of
        Created created ->
            created

        Renamed subject ->
            { group | subject = subject }

        Added jids ->
            { group
                | participants =
                    group.participants
                        ++ List.filterMap
                            (\jid ->
                                if List.any (named [ jid ]) group.participants then
                                    Nothing

                                else
                                    Just { jid = jid, lid = Nothing, role = Member }
                            )
                            jids
            }

        Removed jids ->
            without jids

        Left jids ->
            without jids

        Promoted jids ->
            withRole jids Admin

        Demoted jids ->
            withRole jids Member

        _ ->
            group


{-| The line a change shows in the chat, naming people with `name`. A member
removing themselves left.
-}
describe : (String -> String) -> String -> Change -> String
describe name author which =
    let
        list jids =
            String.join ", " (List.map name jids)

        by =
            name author
    in
    case which of
        Created group ->
            by ++ " created the group “" ++ group.subject ++ "”"

        Renamed subject ->
            by ++ " changed the subject to “" ++ subject ++ "”"

        Added jids ->
            if List.all (sameUser author) jids then
                list jids ++ " joined"

            else
                by ++ " added " ++ list jids

        Removed jids ->
            if List.all (sameUser author) jids then
                list jids ++ " left"

            else
                by ++ " removed " ++ list jids

        Left jids ->
            list jids ++ " left"

        Promoted jids ->
            by ++ " made " ++ list jids ++ " an admin"

        Demoted jids ->
            by ++ " dismissed " ++ list jids ++ " as admin"

        Described ->
            by ++ " changed the group description"

        OnlyAdminsSend ->
            by ++ " allowed only admins to send messages"

        EveryoneSends ->
            by ++ " allowed everyone to send messages"

        OnlyAdminsEdit ->
            by ++ " allowed only admins to edit the group info"

        EveryoneEdits ->
            by ++ " allowed everyone to edit the group info"


sameUser : String -> String -> Bool
sameUser a b =
    case ( Jid.parse a, Jid.parse b ) of
        ( Just x, Just y ) ->
            x.user == y.user && x.server == y.server

        _ ->
            False



-- STORAGE


key : String -> String
key group =
    "group:" ++ group


encode : Group -> Encode.Value
encode group =
    Encode.object
        ([ ( "id", Encode.string group.id )
         , ( "subject", Encode.string group.subject )
         , ( "addressing", Encode.string (mode group.addressing) )
         , ( "participants"
           , Encode.list
                (\p ->
                    Encode.object
                        (( "jid", Encode.string p.jid )
                            :: ( "role"
                               , Encode.string
                                    (case p.role of
                                        Member ->
                                            "member"

                                        Admin ->
                                            "admin"

                                        SuperAdmin ->
                                            "superadmin"
                                    )
                               )
                            :: (p.lid |> Maybe.map (\l -> [ ( "lid", Encode.string l ) ]) |> Maybe.withDefault [])
                        )
                )
                group.participants
           )
         ]
            ++ (group.owner |> Maybe.map (\o -> [ ( "owner", Encode.string o ) ]) |> Maybe.withDefault [])
        )


decoder : Decode.Decoder Group
decoder =
    Decode.map5 Group
        (Decode.field "id" Decode.string)
        (Decode.field "subject" Decode.string)
        (Decode.maybe (Decode.field "owner" Decode.string))
        (Decode.field "addressing" Decode.string
            |> Decode.andThen
                (\m ->
                    case m of
                        "pn" ->
                            Decode.succeed Pn

                        "lid" ->
                            Decode.succeed Lid

                        _ ->
                            Decode.fail ("unknown addressing mode " ++ m)
                )
        )
        (Decode.field "participants"
            (Decode.list
                (Decode.map3 Participant
                    (Decode.field "jid" Decode.string)
                    (Decode.maybe (Decode.field "lid" Decode.string))
                    (Decode.field "role" Decode.string |> Decode.map (Just >> role))
                )
            )
        )
