module WhatsApp.Change exposing (Change, Action(..), apply)

{-| What a message does to an earlier one: reacts to it, gives it new text,
deletes it for everyone, or votes in it. The same for what arrives and for what we send.

@docs Change, Action, apply

-}

import Bytes
import Dict
import WhatsApp.Chat as Chat
import WhatsApp.Jid as Jid
import WhatsApp.Message as Message


{-| The message changed (its chat and id), who changed it (their user JID,
and whether that is us), and how.
-}
type alias Change =
    { chat : String, id : String, by : String, fromMe : Bool, action : Action }


{-| A reaction with an empty emoji takes the sender's reaction back. A vote
comes sealed, with the voter's push name and what the poll's creator and the
voter may be called in its key (`Message.openVote`).
-}
type Action
    = React String
    | Edit String
    | Revoke
    | Vote { name : Maybe String, creators : List String, voters : List String, payload : Bytes.Bytes, iv : Bytes.Bytes }


{-| The changed entry, to keep. Nothing changes a message we don't have, one
already deleted, or a notice; only its author edits or deletes a message. A
poll is looked for in every chat: who got it under their number may vote from
their LID, which is another chat, and the vote opens for no other poll.
-}
apply : Change -> Chat.Chats -> Maybe Chat.Entry
apply change chats =
    let
        authored entry =
            entry.fromMe == change.fromMe && (change.fromMe || not (String.endsWith "@g.us" entry.chat) || user entry.sender == change.by)
    in
    (case change.action of
        Vote _ ->
            Dict.values chats |> List.filterMap (Dict.get change.id) |> List.head

        _ ->
            Dict.get change.chat chats |> Maybe.andThen (Dict.get change.id)
    )
        |> Maybe.andThen
            (\entry ->
                case ( change.action, entry.revision, entry.timer ) of
                    ( _, Chat.Deleted, _ ) ->
                        Nothing

                    ( _, _, Just _ ) ->
                        Nothing

                    ( React "", _, _ ) ->
                        Just { entry | reactions = Dict.remove change.by entry.reactions }

                    ( React emoji, _, _ ) ->
                        Just { entry | reactions = Dict.insert change.by emoji entry.reactions }

                    ( Edit text, _, _ ) ->
                        if authored entry then
                            Just { entry | text = text, revision = Chat.Edited }

                        else
                            Nothing

                    ( Revoke, _, _ ) ->
                        if authored entry then
                            Just
                                { entry
                                    | text =
                                        if entry.fromMe then
                                            "You deleted this message"

                                        else
                                            "This message was deleted"
                                    , revision = Chat.Deleted
                                    , quote = Nothing
                                    , reactions = Dict.empty
                                }

                        else
                            Nothing

                    ( Vote vote, _, _ ) ->
                        case entry.kind of
                            Chat.Poll poll votes ->
                                Message.openVote { poll = entry.id, creators = vote.creators, voters = vote.voters } poll vote
                                    |> Maybe.map
                                        (\options ->
                                            { entry
                                                | kind =
                                                    Chat.Poll poll
                                                        (if List.isEmpty options then
                                                            Dict.remove change.by votes

                                                         else
                                                            Dict.insert change.by { name = vote.name, options = options } votes
                                                        )
                                            }
                                        )

                            _ ->
                                Nothing
            )


user : String -> String
user jid =
    Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid
