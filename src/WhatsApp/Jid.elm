module WhatsApp.Jid exposing (Jid, isGroup, parse, server, toString, user)

{-| WhatsApp addresses: `user[:device]@server`, e.g. `491701234567:3@s.whatsapp.net`
or `123456789@lid`.
-}


type alias Jid =
    { user : String, device : Int, server : String }


parse : String -> Maybe Jid
parse jid =
    case String.split "@" jid of
        [ address, host ] ->
            case String.split ":" address of
                [ name ] ->
                    Just { user = name, device = 0, server = host }

                [ name, device ] ->
                    String.toInt device |> Maybe.map (\d -> { user = name, device = d, server = host })

                _ ->
                    Nothing

        [ host ] ->
            Just { user = "", device = 0, server = host }

        _ ->
            Nothing


toString : Jid -> String
toString jid =
    (if jid.user == "" then
        ""

     else if jid.device == 0 then
        jid.user ++ "@"

     else
        jid.user ++ ":" ++ String.fromInt jid.device ++ "@"
    )
        ++ jid.server


{-| The account part, without the device: `user@server`.
-}
user : Jid -> String
user jid =
    toString { jid | device = 0 }


server : String
server =
    "s.whatsapp.net"


{-| Whether the JID is a group's (`…@g.us`).
-}
isGroup : String -> Bool
isGroup jid =
    Maybe.map .server (parse jid) == Just "g.us"
