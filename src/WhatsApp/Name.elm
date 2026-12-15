module WhatsApp.Name exposing (address, author, chat, member, mentions, notice, person, push, user, voters)

{-| What chats and people are called, from app-state contacts, push names,
group subjects and, failing those, their addresses. People are called the same
by their LID and by their phone number.
-}

import Dict
import Regex
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
import WhatsApp.Group as Group
import WhatsApp.Jid as Jid
import WhatsApp.Sync as Sync


{-| What a chat is called: its group's subject, else the contact's name from
app-state sync, else what they call themselves (last of all in this chat,
`name`), else its number. A group whose subject we don't know goes by the name
the phone had for it, if any: its id says nothing to people.
-}
chat : Client.Client -> String -> Maybe String -> String
chat client jid name =
    Client.subject jid client
        |> orElse (Sync.called jid (Client.appState client))
        |> orElse name
        |> Maybe.withDefault
            (if Jid.isGroup jid then
                "Unnamed group"

             else
                address client jid
            )


{-| What the other side of a chat calls themselves. A group has no such name.
-}
push : String -> Chat.Chats -> Maybe String
push jid chats =
    if Jid.isGroup jid then
        Nothing

    else
        Chat.messages jid chats |> List.filter (not << .fromMe) |> List.filterMap .name |> List.reverse |> List.head


{-| Who wrote a message: you, or a contact by the name you gave them, else by
the one they gave themselves.
-}
author : Client.Client -> Chat.Entry -> String
author client entry =
    if entry.fromMe then
        "You"

    else
        known client entry.sender
            |> orElse entry.name
            |> Maybe.withDefault (address client entry.sender)


{-| Names somebody by their JID, as `author` does.
-}
person : Client.Client -> String -> String
person client jid =
    known client jid |> Maybe.withDefault (address client jid)


{-| A member may be known by their phone number's JID or by their LID.
-}
member : Client.Client -> Group.Participant -> String
member client { jid, lid } =
    known client jid
        |> orElse (Maybe.andThen (known client) lid)
        |> Maybe.withDefault (address client jid)


{-| Who picked an option of a poll, by name or, when we know none, as they
called themselves when they voted.
-}
voters : Client.Client -> Dict.Dict String Chat.Vote -> String -> List String
voters client votes option =
    Dict.toList votes
        |> List.filter (\( _, vote ) -> List.member option vote.options)
        |> List.map (\( jid, { name } ) -> known client jid |> orElse name |> Maybe.withDefault (address client jid))


{-| A message's text with names for the people it mentions, whom WhatsApp
writes as `@` and the user part of their JID.
-}
mentions : Client.Client -> String -> String
mentions client =
    Regex.replace mention (\{ match } -> "@" ++ identify client (String.dropLeft 1 match))


mention : Regex.Regex
mention =
    Regex.fromString "@\\d+" |> Maybe.withDefault Regex.never


{-| A line about a chat with names for the people who had none when it was
written.
-}
notice : Client.Client -> String -> String
notice client =
    Regex.replace number (\{ match } -> identify client match)


number : Regex.Regex
number =
    Regex.fromString "\\+?\\d+" |> Maybe.withDefault Regex.never


{-| Names the account with this user part, LID or phone number; unchanged when
it isn't anybody's we know.
-}
identify : Client.Client -> String -> String
identify client written =
    let
        digits =
            String.filter Char.isDigit written
    in
    known client (digits ++ "@lid")
        |> orElse (known client (digits ++ "@" ++ Jid.server))
        |> orElse (Sync.number (digits ++ "@lid") (Client.appState client) |> Maybe.map (address client))
        |> Maybe.withDefault written


{-| What we call somebody, when we know a name for them.
-}
known : Client.Client -> String -> Maybe String
known client jid =
    let
        own =
            case Client.linkedTo client of
                Just account ->
                    List.filterMap (Maybe.map user) [ Just account.jid, account.lid ]

                Nothing ->
                    []
    in
    if List.member (user jid) own then
        Just "You"

    else
        Sync.called jid (Client.appState client)


{-| The account a JID belongs to, whatever its device.
-}
user : String -> String
user jid =
    Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid


{-| A JID as people read it: a phone number as one, else its user part.
-}
address : Client.Client -> String -> String
address client jid =
    Sync.address jid (Client.appState client)


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback
