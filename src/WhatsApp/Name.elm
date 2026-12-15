module WhatsApp.Name exposing (address, author, chat, member, people, push, user)

{-| What chats and people are called, from app-state contacts, push names,
group subjects and, failing those, their addresses.
-}

import Dict
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
import WhatsApp.Group as Group
import WhatsApp.Jid as Jid
import WhatsApp.Sync as Sync


{-| What a chat is called: its group's subject, else the contact's name from
app-state sync, else the other side's push name (`name`), else its number.
-}
chat : Client.Client -> String -> Maybe String -> String
chat client jid name =
    Client.subject jid client
        |> orElse (Sync.contact jid (Client.appState client))
        |> orElse name
        |> Maybe.withDefault (address jid)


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
        Sync.contact (user entry.sender) (Client.appState client)
            |> orElse entry.name
            |> Maybe.withDefault (address entry.sender)


{-| Names the people of a chat by their JID, as `author` does. Give it the
chat once and keep the function: it looks their push names up in the messages.
-}
people : Client.Client -> String -> (String -> String)
people client jidOfChat =
    let
        names =
            Chat.messages jidOfChat (Client.chats client)
                |> List.filterMap (\entry -> entry.name |> Maybe.map (Tuple.pair (user entry.sender)))
                |> Dict.fromList

        own =
            case Client.linkedTo client of
                Just account ->
                    List.filterMap (Maybe.map user) [ Just account.jid, account.lid ]

                Nothing ->
                    []
    in
    \jid ->
        if List.member (user jid) own then
            "You"

        else
            Sync.contact (user jid) (Client.appState client)
                |> orElse (Dict.get (user jid) names)
                |> Maybe.withDefault (address jid)


{-| A member may be known by their phone number's JID or by their LID.
-}
member : (String -> String) -> Group.Participant -> String
member nameOf { jid, lid } =
    (jid :: List.filterMap identity [ lid ])
        |> List.filterMap
            (\known ->
                if nameOf known == address known then
                    Nothing

                else
                    Just (nameOf known)
            )
        |> List.head
        |> Maybe.withDefault (address jid)


{-| The account a JID belongs to, whatever its device.
-}
user : String -> String
user jid =
    Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid


{-| A JID as people read it: a phone number as one, else its user part.
-}
address : String -> String
address jid =
    case Jid.parse jid of
        Just parsed ->
            if parsed.user == "" then
                jid

            else if parsed.server == Jid.server then
                "+" ++ parsed.user

            else
                parsed.user

        Nothing ->
            jid


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback
