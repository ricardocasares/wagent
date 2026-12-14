module MessageTest exposing (suite)

{-| Messages encoded by robotina's TypeScript protobufs, and our own encoders.
-}

import Base64
import Expect
import Hex
import Test
import WhatsApp.Message as Message


suite : Test.Test
suite =
    Test.describe "WhatsApp.Message"
        [ Test.test "decodes robotina's conversation message" <|
            \() ->
                Base64.toBytes "CgpoZWxsbyDwn5GL" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Text "hello 👋"))
        , Test.test "decodes robotina's extended message" <|
            \() ->
                Base64.toBytes "MgoKCGhpIHRoZXJl" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Text "hi there"))
        , Test.test "decodes robotina's image message" <|
            \() ->
                Base64.toBytes "GhMSCmltYWdlL2pwZWcaBWEgY2F0" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Media { kind = "image", caption = Just "a cat" }))
        , Test.test "decodes robotina's ephemeral message" <|
            \() ->
                Base64.toBytes "wgISChAyDgoMZGlzYXBwZWFyaW5n" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Text "disappearing"))
        , Test.test "decodes robotina's deviceSent message" <|
            \() ->
                Base64.toBytes "+gEuChs0OTE3MDEyMzQ1NjdAcy53aGF0c2FwcC5uZXQSDwoNZnJvbSBteSBwaG9uZQ==" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Text "from my phone"))
        , Test.test "decodes robotina's distribution message" <|
            \() ->
                Base64.toBytes "CgNncnASEAoJMTIwM0BnLnVzEgMBAgM=" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Text "grp"))
        , Test.test "decodes robotina's reaction message" <|
            \() ->
                Base64.toBytes "8gIjChkKEHhAcy53aGF0c2FwcC5uZXQQARoDQUJDEgbinaTvuI8=" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Reaction "❤️"))
        , Test.test "decodes robotina's protocol message" <|
            \() ->
                Base64.toBytes "YgIQAA==" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just Message.Unsupported)
        , Test.test "a copy of our own message says where it went" <|
            \() ->
                Base64.toBytes "+gEuChs0OTE3MDEyMzQ1NjdAcy53aGF0c2FwcC5uZXQSDwoNZnJvbSBteSBwaG9uZQ==" |> Maybe.andThen Message.decode |> Maybe.andThen .destination |> Expect.equal (Just "491701234567@s.whatsapp.net")
        , Test.test "a group sender key travels with the message" <|
            \() ->
                Base64.toBytes "CgNncnASEAoJMTIwM0BnLnVzEgMBAgM=" |> Maybe.andThen Message.decode |> Maybe.andThen .distribution |> Maybe.map .groupId |> Expect.equal (Just "1203@g.us")
        , Test.test "text encodes and decodes" <|
            \() ->
                Message.text "olá" |> Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Text "olá"))
        , Test.test "deviceSent wraps a message for our other devices" <|
            \() ->
                Message.deviceSent "1@s.whatsapp.net" (Message.text "x") |> Message.decode |> Maybe.map (\m -> ( m.body, m.destination )) |> Expect.equal (Just ( Message.Text "x", Just "1@s.whatsapp.net" ))
        , Test.test "padding round-trips for every pad length" <|
            \() ->
                List.range 0 15
                    |> List.map (\r -> Message.pad r (Hex.toBytes "0a0b0c") |> Message.unpad |> Maybe.map Hex.fromBytes)
                    |> Expect.equal (List.repeat 16 (Just "0a0b0c"))
        , Test.test "unpad rejects a pad longer than the message" <|
            \() ->
                Message.unpad (Hex.toBytes "0109") |> Maybe.map Hex.fromBytes |> Expect.equal Nothing
        , Test.test "ids look like WhatsApp Web's" <|
            \() ->
                Message.id (Hex.toBytes "00112233445566778899aabbccddeeff") |> (\i -> ( String.left 4 i, String.length i )) |> Expect.equal ( "3EB0", 22 )
        ]
