module JidTest exposing (suite)

import Expect
import Test
import WhatsApp.Jid as Jid


suite : Test.Test
suite =
    Test.describe "WhatsApp.Jid"
        [ Test.test "parses a device JID" <|
            \() ->
                Jid.parse "491701234567:3@s.whatsapp.net"
                    |> Expect.equal (Just { user = "491701234567", device = 3, server = "s.whatsapp.net" })
        , Test.test "parses a user JID" <|
            \() ->
                Jid.parse "123456789@lid"
                    |> Expect.equal (Just { user = "123456789", device = 0, server = "lid" })
        , Test.test "parses a server JID" <|
            \() ->
                Jid.parse "s.whatsapp.net"
                    |> Expect.equal (Just { user = "", device = 0, server = "s.whatsapp.net" })
        , Test.test "rejects a bad device" <|
            \() ->
                Jid.parse "4917:x@s.whatsapp.net" |> Expect.equal Nothing
        , Test.test "round-trips through toString" <|
            \() ->
                [ "491701234567:3@s.whatsapp.net", "123456789@lid", "s.whatsapp.net" ]
                    |> List.map (\s -> Jid.parse s |> Maybe.map Jid.toString)
                    |> Expect.equal [ Just "491701234567:3@s.whatsapp.net", Just "123456789@lid", Just "s.whatsapp.net" ]
        , Test.test "user drops the device" <|
            \() ->
                Jid.parse "491701234567:3@s.whatsapp.net"
                    |> Maybe.map Jid.user
                    |> Expect.equal (Just "491701234567@s.whatsapp.net")
        ]
