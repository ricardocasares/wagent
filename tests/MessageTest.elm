module MessageTest exposing (suite)

{-| Messages encoded by robotina's TypeScript protobufs, and our own encoders.
-}

import Base64
import Expect
import Hex
import Protobuf.Encode as Encode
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
                Base64.toBytes "8gIjChkKEHhAcy53aGF0c2FwcC5uZXQQARoDQUJDEgbinaTvuI8=" |> Maybe.andThen Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Reaction { key = { chat = "x@s.whatsapp.net", fromMe = True, id = "ABC", participant = Nothing }, text = "❤️", timestamp = 0 }))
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
        , content
        ]


{-| robotina's `fixtures/proto.ts` vectors, and what robotina's
`Messages.test.ts` says of quotes, reactions and unwrapping.
-}
content : Test.Test
content =
    Test.describe "content"
        [ Test.test "decodes robotina's extended text with its context" <|
            \() ->
                Hex.toBytes extendedText
                    |> Message.decode
                    |> Maybe.map (\m -> ( m.body, m.context ))
                    |> Expect.equal
                        (Just
                            ( Message.Text "hey @alice @bob, see https://example.com"
                            , { quote = Just { id = "3EB0C767D0A1F2E8B1C4", participant = Just "5511999998888@s.whatsapp.net", message = Just (Message.Text "original text") }
                              , mentions = [ "5511999990001@s.whatsapp.net", "5511999990002@s.whatsapp.net", "123456789@lid" ]
                              , expiration = 604800
                              }
                            )
                        )
        , Test.test "decodes robotina's quoted reply inside a deviceSent message" <|
            \() ->
                Hex.toBytes deviceSentReply
                    |> Message.decode
                    |> Maybe.map (\m -> ( m.body, m.destination, m.context.quote ))
                    |> Expect.equal (Just ( Message.Text "quoted reply", Just "5511999990001@s.whatsapp.net", Just { id = "ABCDEF", participant = Nothing, message = Just (Message.Text "innermost") } ))
        , Test.test "decodes robotina's view-once message inside an ephemeral one" <|
            \() ->
                Hex.toBytes "c2021d0a1baa02180a160a1476696577206f6e63652c20657068656d6572616c"
                    |> Message.decode
                    |> Maybe.map .body
                    |> Expect.equal (Just (Message.Text "view once, ephemeral"))
        , Test.test "decodes robotina's edit" <|
            \() ->
                Hex.toBytes edited |> Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Edit { key = ownKey, text = "edited text" }))
        , Test.test "encodes an edit as robotina's fixture" <|
            \() ->
                (Message.edit { key = ownKey, text = "edited text", timestamp = 1700000000123 }).bytes |> Hex.fromBytes |> Expect.equal edited
        , Test.test "decodes robotina's group reaction" <|
            \() ->
                Hex.toBytes reacted |> Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Reaction { key = groupKey, text = "👍", timestamp = 1700000000456 }))
        , Test.test "encodes a reaction as robotina's fixture" <|
            \() ->
                (Message.reaction { key = groupKey, text = "👍", timestamp = 1700000000456 }).bytes |> Hex.fromBytes |> Expect.equal reacted
        , Test.test "decodes robotina's revoke" <|
            \() ->
                Hex.toBytes revoked |> Message.decode |> Maybe.map .body |> Expect.equal (Just (Message.Revoke { ownKey | id = "3EB0CCCC" }))
        , Test.test "encodes a revoke as robotina's fixture" <|
            \() ->
                (Message.revoke { ownKey | id = "3EB0CCCC" }).bytes |> Hex.fromBytes |> Expect.equal revoked
        , Test.test "a disappearing-messages setting is a protocol message" <|
            \() ->
                Encode.message [ ( 12, Encode.message [ ( 2, Encode.int32 3 ), ( 4, Encode.uint32 604800 ) ] ) ]
                    |> Encode.encode
                    |> Message.decode
                    |> Maybe.map .body
                    |> Expect.equal (Just (Message.Disappearing 604800))
        , Test.test "other protocol messages, and edits without text, say nothing" <|
            \() ->
                [ Encode.message [ ( 12, Encode.message [ ( 2, Encode.int32 5 ) ] ) ]
                , Encode.message [ ( 12, Encode.message [ ( 1, Encode.message [ ( 3, Encode.string "X" ) ] ), ( 2, Encode.int32 14 ) ] ) ]
                ]
                    |> List.map (Encode.encode >> Message.decode >> Maybe.map .body)
                    |> Expect.equal [ Just Message.Unsupported, Just Message.Unsupported ]
        , Test.test "a reply quotes the message and disappears with the chat" <|
            \() ->
                (Message.words { text = "noon", quote = Just { id = "Q1", participant = Just "2@s.whatsapp.net", message = Just (Message.Text "when?") }, expiration = 86400 }).bytes
                    |> Message.decode
                    |> Maybe.map (\m -> ( m.body, m.context ))
                    |> Expect.equal (Just ( Message.Text "noon", { quote = Just { id = "Q1", participant = Just "2@s.whatsapp.net", message = Just (Message.Text "when?") }, mentions = [], expiration = 86400 } ))
        , Test.test "a plain text has no context" <|
            \() ->
                Message.text "hi" |> Hex.fromBytes |> Expect.equal "32040a026869"
        , Test.test "a quote embeds only text, as robotina's quotedContent" <|
            \() ->
                (Message.words { text = "nice", quote = Just { id = "Q2", participant = Nothing, message = Just Message.Unsupported }, expiration = 0 }).bytes
                    |> Message.decode
                    |> Maybe.andThen (.context >> .quote)
                    |> Expect.equal (Just { id = "Q2", participant = Nothing, message = Nothing })
        , Test.test "stanzas say what they carry, as whatsmeow marks them" <|
            \() ->
                [ Message.words { text = "x", quote = Nothing, expiration = 0 }
                , Message.reaction { key = groupKey, text = "👍", timestamp = 1 }
                , Message.reaction { key = groupKey, text = "", timestamp = 1 }
                , Message.edit { key = ownKey, text = "y", timestamp = 1 }
                , Message.revoke ownKey
                , Message.revoke groupKey
                ]
                    |> List.map (\m -> ( m.attrs, m.enc ))
                    |> Expect.equal
                        [ ( [ ( "type", "text" ) ], [] )
                        , ( [ ( "type", "reaction" ) ], [ ( "decrypt-fail", "hide" ) ] )
                        , ( [ ( "type", "reaction" ), ( "edit", "7" ) ], [ ( "decrypt-fail", "hide" ) ] )
                        , ( [ ( "type", "text" ), ( "edit", "1" ) ], [ ( "decrypt-fail", "hide" ) ] )
                        , ( [ ( "type", "text" ), ( "edit", "7" ) ], [ ( "decrypt-fail", "hide" ) ] )
                        , ( [ ( "type", "text" ), ( "edit", "8" ) ], [ ( "decrypt-fail", "hide" ) ] )
                        ]
        , Test.test "millisecond timestamps survive past 32 bits" <|
            \() ->
                [ 0, 4294967295, 4294967296, 1765700000123 ]
                    |> List.map
                        (\t ->
                            case (Message.reaction { key = ownKey, text = "x", timestamp = t }).bytes |> Message.decode |> Maybe.map .body of
                                Just (Message.Reaction r) ->
                                    r.timestamp

                                _ ->
                                    -1
                        )
                    |> Expect.equal [ 0, 4294967295, 4294967296, 1765700000123 ]
        , Test.test "peels every kind of wrapper" <|
            \() ->
                [ 31, 37, 40, 53, 55, 58, 59, 91 ]
                    |> List.map
                        (\field ->
                            Encode.encode
                                (Encode.message
                                    [ ( field
                                      , Encode.message
                                            [ ( if field == 31 then
                                                    2

                                                else
                                                    1
                                              , plain
                                              )
                                            ]
                                      )
                                    ]
                                )
                                |> Message.decode
                                |> Maybe.map .body
                        )
                    |> Expect.equal (List.repeat 8 (Just (Message.Text "inner")))
        , Test.test "peels nested wrappers up to a depth of 5" <|
            \() ->
                [ 5, 6 ]
                    |> List.map (\depth -> Encode.encode (nest depth) |> Message.decode |> Maybe.map .body)
                    |> Expect.equal [ Just (Message.Text "inner"), Just Message.Unsupported ]
        , Test.test "another version of a message says nothing of its own" <|
            \() ->
                [ 10, 5, 1 ]
                    |> List.map
                        (\kind ->
                            Encode.message [ ( 91, Encode.message [ ( 1, Encode.message [ ( 3, Encode.message [ ( 3, Encode.string "foto" ) ] ), ( 35, Encode.message [ ( 10, Encode.message [ ( 1, Encode.int32 kind ) ] ) ] ) ] ) ] ) ]
                                |> Encode.encode
                                |> Message.decode
                                |> Maybe.map .body
                        )
                    |> Expect.equal [ Just Message.Unsupported, Just Message.Unsupported, Just (Message.Media { kind = "image", caption = Just "foto" }) ]
        ]


plain : Encode.Encoder
plain =
    Encode.message [ ( 1, Encode.string "inner" ) ]


nest : Int -> Encode.Encoder
nest depth =
    if depth == 0 then
        plain

    else
        Encode.message [ ( 40, Encode.message [ ( 1, nest (depth - 1) ) ] ) ]


ownKey : Message.Key
ownKey =
    { chat = "5511999990001@s.whatsapp.net", fromMe = True, id = "3EB0AAAA", participant = Nothing }


groupKey : Message.Key
groupKey =
    { chat = "120363025246125486@g.us", fromMe = False, id = "3EB0BBBB", participant = Just "5511999990001@s.whatsapp.net" }


extendedText : String
extendedText =
    "32ea020a286865792040616c6963652040626f622c207365652068747470733a2f2f6578616d706c652e636f6d121368747470733a2f2f6578616d706c652e636f6d2a0a416e206578616d706c65320e4578616d706c6520446f6d61696e3d000000ff45ffffffff480650058201141433527190afceed0c2b4a6988a7c6e5042342618a01e3010a143345423043373637443041314632453842314334121c3535313139393939393838383840732e77686174736170702e6e65741a0f0a0d6f726967696e616c2074657874221731323033363330323532343631323534383640672e75737a1c3535313139393939393030303140732e77686174736170702e6e65747a1c3535313139393939393030303240732e77686174736170702e6e65747a0d313233343536373839406c6964a80102b00101c80180f524d001809eb0d5f9ffffffff01da01201534537291b0cfee0d2c4b6a89a8c7e60524436281a0bfdefd1c3b5a7998b7d69001009a02570a310a0a1635547392b1d0ef0e2d1081e2cfaa061a040102ac0220002801420a1736557493b2d1f00f2e4882e2cfaa0652010410021a201837567594b3d2f1102f4e6d8cabcae90827466584a3c2e1001f3e5d7c9bbad9"


deviceSentReply : String
deviceSentReply =
    "fa017b0a1c3535313139393939393030303140732e77686174736170702e6e6574124f32260a0c71756f746564207265706c798a01150a064142434445461a0b0a09696e6e65726d6f73749a022410021a201938577695b4d3f211304f6e8daccbea0928476685a4c3e201203f5e7d9cbbda1a0a323a41624364456647689a02021002"


edited : String
edited =
    "d203480a4662440a2a0a1c3535313139393939393030303140732e77686174736170702e6e657410011a083345423041414141100e720d0a0b656469746564207465787478fbd095ffbc31"


reacted : String
reacted =
    "f202520a430a1731323033363330323532343631323534383640672e757310001a083345423042424242221c3535313139393939393030303140732e77686174736170702e6e65741204f09f918d20c8d395ffbc31"


revoked : String
revoked =
    "622e0a2a0a1c3535313139393939393030303140732e77686174736170702e6e657410011a0833454230434343431000"
