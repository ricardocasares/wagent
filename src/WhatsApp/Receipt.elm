module WhatsApp.Receipt exposing
    ( Receipt, Kind(..), parse
    , Ack, ack
    , read
    )

{-| Receipts: what the people we write to (and our other devices) say about
messages, the server's acks of what we sent, and the read receipts we send.

@docs Receipt, Kind, parse
@docs Ack, ack
@docs read

-}

import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Jid as Jid


{-| What a `<receipt>` says: the chat the messages are in, whether they are
ours (otherwise somebody else wrote them and this is about our reading them
elsewhere), the device it came from (who asks for a retry), and the ids.
-}
type alias Receipt =
    { chat : String
    , fromMe : Bool
    , sender : String
    , ids : List String
    , kind : Kind
    }


{-| A receipt moves the messages to a status, or asks for them again (with
the `count` of its `<retry>`).
-}
type Kind
    = Advance Chat.Status
    | Retry Int


{-| Reads a `<receipt>` (Baileys' `handleReceipt`): no type or `delivery` is
delivered, `sender` sent, `read` and `read-self` read, `played` played. A
receipt from one of our other devices names the chat as `recipient`; one from
a group names the group. Other types are `Nothing`.
-}
parse : { jid : String, lid : Maybe String } -> BinaryNode.Node -> Maybe Receipt
parse me node =
    let
        attr name =
            BinaryNode.attr name node |> Maybe.andThen nonEmpty

        kind =
            case attr "type" of
                Nothing ->
                    Just (Advance Chat.Delivered)

                Just "delivery" ->
                    Just (Advance Chat.Delivered)

                Just "sender" ->
                    Just (Advance Chat.Sent)

                Just "played" ->
                    Just (Advance Chat.Played)

                Just "read" ->
                    Just (Advance Chat.Read)

                Just "read-self" ->
                    Just (Advance Chat.Read)

                Just "retry" ->
                    BinaryNode.child "retry" node
                        |> Maybe.andThen (BinaryNode.attr "count")
                        |> Maybe.andThen String.toInt
                        |> Maybe.withDefault 0
                        |> (\count -> Just (Retry (max 1 count)))

                Just _ ->
                    Nothing
    in
    Maybe.map3
        (\from id k ->
            let
                server =
                    Jid.parse from |> Maybe.map .server

                inGroup =
                    server == Just "g.us" || server == Just "broadcast"

                own =
                    if String.contains "lid" from then
                        me.lid

                    else
                        Just me.jid

                sender =
                    Maybe.withDefault from (attr "participant")

                ours =
                    Maybe.map (sameUser sender) own |> Maybe.withDefault False

                recipient =
                    attr "recipient"
            in
            { chat =
                if inGroup then
                    from

                else if ours then
                    normalize (Maybe.withDefault from recipient)

                else
                    normalize from
            , fromMe =
                case ( recipient, k ) of
                    ( Nothing, _ ) ->
                        True

                    ( Just _, Retry _ ) ->
                        ours

                    ( Just _, Advance Chat.Sent ) ->
                        ours

                    ( Just _, Advance _ ) ->
                        False
            , sender = sender
            , ids =
                id
                    :: (BinaryNode.child "list" node
                            |> Maybe.map (BinaryNode.children "item")
                            |> Maybe.withDefault []
                            |> List.filterMap (BinaryNode.attr "id")
                       )
            , kind = k
            }
        )
        (attr "from")
        (attr "id")
        kind


{-| The server took (or refused, with an `error`) a message we sent: an
`<ack class="message">`, with the server's time.
-}
type alias Ack =
    { chat : String, id : String, status : Chat.Status, timestamp : Maybe Int }


ack : BinaryNode.Node -> Maybe Ack
ack node =
    let
        attr name =
            BinaryNode.attr name node
    in
    if attr "class" == Just "message" then
        Maybe.map2
            (\chat id ->
                { chat =
                    if Maybe.map .server (Jid.parse chat) == Just "g.us" then
                        chat

                    else
                        normalize chat
                , id = id
                , status =
                    case attr "error" of
                        Just _ ->
                            Chat.Failed

                        Nothing ->
                            Chat.Sent
                , timestamp = attr "t" |> Maybe.andThen String.toInt
                }
            )
            (case attr "from" of
                Just from ->
                    Just from

                Nothing ->
                    attr "to"
            )
            (attr "id")

    else
        Nothing


{-| The `read` receipts for messages (Baileys' `readMessages`): only what
others wrote, one receipt per chat and author (the author named only in
groups), the first id as `id` and the rest in a `<list>`, stamped `t`.
-}
read : Int -> List Chat.Entry -> List BinaryNode.Node
read t entries =
    entries
        |> List.filter (not << .fromMe)
        |> List.foldl
            (\entry groups ->
                let
                    participant =
                        if Maybe.map .server (Jid.parse entry.chat) == Just "g.us" then
                            Just entry.sender

                        else
                            Nothing
                in
                if List.any (\g -> g.chat == entry.chat && g.participant == participant) groups then
                    List.map
                        (\g ->
                            if g.chat == entry.chat && g.participant == participant then
                                { g | ids = g.ids ++ [ entry.id ] }

                            else
                                g
                        )
                        groups

                else
                    groups ++ [ { chat = entry.chat, participant = participant, ids = [ entry.id ] } ]
            )
            []
        |> List.filterMap
            (\g ->
                case g.ids of
                    first :: rest ->
                        Just
                            { tag = "receipt"
                            , attrs =
                                [ ( "id", first ), ( "t", String.fromInt t ), ( "to", g.chat ) ]
                                    ++ (g.participant |> Maybe.map (\p -> [ ( "participant", p ) ]) |> Maybe.withDefault [])
                                    ++ [ ( "type", "read" ) ]
                            , content =
                                if List.isEmpty rest then
                                    BinaryNode.Empty

                                else
                                    BinaryNode.Nodes
                                        [ { tag = "list"
                                          , attrs = []
                                          , content = BinaryNode.Nodes (List.map (\i -> { tag = "item", attrs = [ ( "id", i ) ], content = BinaryNode.Empty }) rest)
                                          }
                                        ]
                            }

                    [] ->
                        Nothing
            )



-- HELPERS


{-| The account of a JID, without the device.
-}
normalize : String -> String
normalize jid =
    Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid


sameUser : String -> String -> Bool
sameUser a b =
    case ( Jid.parse a, Jid.parse b ) of
        ( Just x, Just y ) ->
            x.user == y.user && x.server == y.server

        _ ->
            False


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s
