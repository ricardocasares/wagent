module MessageTest exposing (suite)

{-| Messages encoded by robotina's TypeScript protobufs, and our own encoders.
-}

import Base64
import Bytes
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
                Base64.toBytes "GhMSCmltYWdlL2pwZWcaBWEgY2F0" |> Maybe.andThen Message.decode |> Maybe.map (.body >> summary) |> Expect.equal (Just (Just ( "image", Just "a cat", Just "image/jpeg" )))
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
        , Test.test "decodes robotina's image in a message, with where its file is" <|
            \() ->
                Hex.toBytes "1af6010a3368747470733a2f2f6d6d672e77686174736170702e6e65742f762f7436322e373131382d32342f3130303f6363623d31312d34120a696d6167652f6a7065671a056c6f6f6b2122206483a2c1e0ff1e3d5c7b9ab9d8f71635547392b1d0ef0e2d4c6b8aa9c8e7062528848e0630d80438a00642206584a3c2e1001f3e5d7c9bbad9f81736557493b2d1f00f2e4d6c8baac9e807264a206685a4c3e201203f5e7d9cbbdaf91837567594b3d2f1102f4e6d8cabcae908275a1b2f762f7436322e373131382d32342f3130303f6363623d31312d346080e2cfaa068201186584a3c2e1001f3e5d7c9bbad9f81736557493b2d1f00f2e9a022410021a205a7998b7d6f51433527190afceed0c2b4a6988a7c6e504234261809fbeddfc1b"
                    |> Message.decode
                    |> Maybe.map (.body >> located)
                    |> Expect.equal
                        (Just
                            (Just
                                { kind = "image"
                                , caption = Just "look!"
                                , thumbnail = Just "6584a3c2e1001f3e5d7c9bbad9f81736557493b2d1f00f2e"
                                , key = "6584a3c2e1001f3e5d7c9bbad9f81736557493b2d1f00f2e4d6c8baac9e80726"
                                , sha256 = Just "6483a2c1e0ff1e3d5c7b9ab9d8f71635547392b1d0ef0e2d4c6b8aa9c8e70625"
                                , path = Just "/v/t62.7118-24/100?ccb=11-4"
                                , url = Just "https://mmg.whatsapp.net/v/t62.7118-24/100?ccb=11-4"
                                , length = Just 100100
                                , timestamp = Just 1700000000
                                , name = Nothing
                                , size = Just { width = 800, height = 600 }
                                }
                            )
                        )
        , Test.test "decodes robotina's document, sticker and audio messages" <|
            \() ->
                [ "3ae9010a3368747470733a2f2f6d6d672e77686174736170702e6e65742f762f7436322e373131382d32342f3133303f6363623d31312d34120f6170706c69636174696f6e2f7064661a067265706f7274222082a1c0dffe1d3c5b7a99b8d7f61534537291b0cfee0d2c4b6a89a8c7e605244328a28e06300c3a2083a2c1e0ff1e3d5c7b9ab9d8f71635547392b1d0ef0e2d4c6b8aa9c8e7062544420a7265706f72742e7064664a2084a3c2e1001f3e5d7c9bbad9f81736557493b2d1f00f2e4d6c8baac9e8072645521b2f762f7436322e373131382d32342f3133303f6363623d31312d345880e2cfaa069a022410021a205a7998b7d6f51433527190afceed0c2b4a6988a7c6e504234261809fbeddfc1b"
                , "d201d6010a3368747470733a2f2f6d6d672e77686174736170702e6e65742f762f7436322e373131382d32342f3134303f6363623d31312d3412208cabcae90827466584a3c2e1001f3e5d7c9bbad9f81736557493b2d1f00f2e4d1a208eadcceb0a29486786a5c4e30221405f7e9dbcdbfa1938577695b4d3f211304f22208daccbea0928476685a4c3e201203f5e7d9cbbdaf91837567594b3d2f1102f4e2a0a696d6167652f77656270308004388004421b2f762f7436322e373131382d32342f3134303f6363623d31312d3448ac8e065080e2cfaa0668019a022410021a205a7998b7d6f51433527190afceed0c2b4a6988a7c6e504234261809fbeddfc1b"
                , "42de010a3368747470733a2f2f6d6d672e77686174736170702e6e65742f762f7436322e373131382d32342f3132303f6363623d31312d341216617564696f2f6f67673b20636f646563733d6f7075731a207897b6d5f4133251708faecdec0b2a496887a6c5e4032241607f9ebddcfb1a3920988e06280430013a207998b7d6f51433527190afceed0c2b4a6988a7c6e504234261809fbeddfc1b3a42207a99b8d7f61534537291b0cfee0d2c4b6a89a8c7e60524436281a0bfdefd1c3b4a1b2f762f7436322e373131382d32342f3132303f6363623d31312d345080e2cfaa069a022410021a205a7998b7d6f51433527190afceed0c2b4a6988a7c6e504234261809fbeddfc1b"
                ]
                    |> List.map (Hex.toBytes >> Message.decode >> Maybe.map (.body >> located) >> Maybe.andThen identity >> Maybe.map (\m -> ( m.kind, m.name, ( m.path, m.length ) )))
                    |> Expect.equal
                        [ Just ( "document", Just "report.pdf", ( Just "/v/t62.7118-24/130?ccb=11-4", Just 100130 ) )
                        , Just ( "sticker", Nothing, ( Just "/v/t62.7118-24/140?ccb=11-4", Just 100140 ) )
                        , Just ( "audio", Nothing, ( Just "/v/t62.7118-24/120?ccb=11-4", Just 100120 ) )
                        ]
        , Test.test "a media message encodes and decodes" <|
            \() ->
                Message.media
                    { kind = Message.Document
                    , caption = Just "for you"
                    , mimetype = Just "text/plain"
                    , name = Just "notes.txt"
                    , thumbnail = Nothing
                    , reference = Just { key = Hex.toBytes "0102", path = Just "/v/x?y=1", url = Just "https://mmg.whatsapp.net/v/x?y=1", sha256 = Just (Hex.toBytes "03"), encSha256 = Just (Hex.toBytes "04"), length = Just 5000000000 }
                    , timestamp = Just 1765700000
                    , voice = Nothing
                    , size = Nothing
                    }
                    |> .bytes
                    |> Message.decode
                    |> Maybe.map (.body >> located)
                    |> Expect.equal
                        (Just
                            (Just
                                { kind = "document"
                                , caption = Just "for you"
                                , thumbnail = Nothing
                                , key = "0102"
                                , sha256 = Just "03"
                                , path = Just "/v/x?y=1"
                                , url = Just "https://mmg.whatsapp.net/v/x?y=1"
                                , length = Just 5000000000
                                , timestamp = Just 1765700000
                                , name = Just "notes.txt"
                                , size = Nothing
                                }
                            )
                        )
        , Test.test "decodes robotina's history sync notification with a blob" <|
            \() ->
                Hex.toBytes "62c601100532c1010a20b4d3f211304f6e8daccbea0928476685a4c3e201203f5e7d9cbbdaf918375675108080401a20b5d4f31231506f8eadcceb0a29486786a5c4e30221405f7e9dbcdbfa193857762220b6d5f4133251708faecdec0b2a496887a6c5e4032241607f9ebddcfb1a3958772a212f762f7436322e373131382d32342f686973746f72792d313f6363623d31312d34300638024214334542304131423243334434453546364137423948645080b5eda506621033454230434146454241424530303031"
                    |> Message.decode
                    |> Maybe.andThen .history
                    |> Maybe.map (\h -> ( ( h.sync, h.chunk, h.progress ), h.blob |> Maybe.map (\b -> ( Hex.fromBytes b.key, b.path, b.length )), h.inline |> Maybe.map Bytes.width ))
                    |> Expect.equal (Just ( ( 6, Just 2, Just 100 ), Just ( "b5d4f31231506f8eadcceb0a29486786a5c4e30221405f7e9dbcdbfa19385776", Just "/v/t62.7118-24/history-1?ccb=11-4", Just 1048576 ), Nothing ))
        , Test.test "only a history sync protocol message is one" <|
            \() ->
                Base64.toBytes "YgIQAA==" |> Maybe.andThen Message.decode |> Maybe.map .history |> Expect.equal (Just Nothing)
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
                                |> Maybe.map (.body >> summary)
                        )
                    |> Expect.equal [ Just Nothing, Just Nothing, Just (Just ( "image", Just "foto", Nothing )) ]
        , Test.test "a media caption carries its context too" <|
            \() ->
                Encode.message [ ( 3, Encode.message [ ( 3, Encode.string "look" ), ( 17, Encode.message [ ( 1, Encode.string "3EB0Q" ), ( 2, Encode.string "1@s.whatsapp.net" ), ( 3, Encode.message [ ( 1, Encode.string "quoted" ) ] ) ] ) ] ) ]
                    |> Encode.encode
                    |> Message.decode
                    |> Maybe.andThen (.context >> .quote)
                    |> Expect.equal (Just { id = "3EB0Q", participant = Just "1@s.whatsapp.net", message = Just (Message.Text "quoted") })
        , Test.test "a media message goes in a media stanza naming its mediatype" <|
            \() ->
                Message.media { kind = Message.Sticker, caption = Nothing, mimetype = Just "image/webp", name = Nothing, thumbnail = Nothing, reference = Nothing, timestamp = Nothing, voice = Nothing, size = Nothing }
                    |> (\e -> ( e.attrs, e.enc ))
                    |> Expect.equal ( [ ( "type", "media" ) ], [ ( "mediatype", "sticker" ) ] )
        , Test.test "a poll encodes as Baileys', with one answer to pick or several" <|
            \() ->
                [ Message.poll { text = "Dinner?", poll = { dinner | multiple = False }, expiration = 0 }
                , Message.poll { text = "Dinner?", poll = { dinner | multiple = True }, expiration = 86400 }
                ]
                    |> List.map (\e -> ( Hex.fromBytes e.bytes, e.attrs, e.meta ))
                    |> Expect.equal
                        [ ( singlePoll, [ ( "type", "poll" ) ], [ ( "polltype", "creation" ) ] )
                        , ( "9a02221a20000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f8a0329120744696e6e65723f1a070a0550697a7a611a0c0a0a537573686920f09f8da320002a05c80180a305", [ ( "type", "poll" ) ], [ ( "polltype", "creation" ) ] )
                        ]
        , Test.test "a vote Baileys can read opens for its poll, creator and voter, by whichever name fits" <|
            \() ->
                case Hex.toBytes "9203750a280a1a313535353132333435363740732e77686174736170702e6e657410001a0833454230504f4c4c12420a32545459c75e2c0b48acec7ca1a3a7d0d81a3d612b4ae3e981320ee06f072c986c1ac995bece39c35e7c0af0623936d898a48e120c0102030405060708090a0b0c20fbb2afdfb133" |> Message.decode |> Maybe.map .body of
                    Just (Message.Vote vote) ->
                        [ { poll = vote.key.id, creators = [ "15551234567@s.whatsapp.net" ], voters = [ "4915550001@s.whatsapp.net" ] }
                        , { poll = vote.key.id, creators = [ "98765@lid", "15551234567@s.whatsapp.net" ], voters = [ "111@lid", "4915550001@s.whatsapp.net" ] }
                        , { poll = vote.key.id, creators = [ "15551234567@s.whatsapp.net" ], voters = [ "4915550002@s.whatsapp.net" ] }
                        , { poll = "3EB0OTHER", creators = [ "15551234567@s.whatsapp.net" ], voters = [ "4915550001@s.whatsapp.net" ] }
                        ]
                            |> List.map (\names -> Message.openVote names dinner vote)
                            |> Expect.equal [ Just [ "Sushi 🍣" ], Just [ "Sushi 🍣" ], Nothing, Nothing ]

                    other ->
                        Expect.fail (Debug.toString other)
        , Test.test "our other devices get a poll's secret next to their copy too, as from Baileys" <|
            \() ->
                Message.deviceSent "1@s.whatsapp.net" (Hex.toBytes singlePoll)
                    |> Hex.fromBytes
                    |> Expect.equal ("fa015e0a103140732e77686174736170702e6e6574124a" ++ singlePoll ++ "9a02221a20000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f")
        , Test.test "a voice message says how long and how loud it is, and that it is one" <|
            \() ->
                let
                    encoded =
                        Message.media { kind = Message.Audio, caption = Nothing, mimetype = Just "audio/ogg; codecs=opus", name = Nothing, thumbnail = Nothing, reference = Nothing, timestamp = Nothing, voice = Just { seconds = 9, waveform = Hex.toBytes "00326400" }, size = Nothing }
                in
                ( encoded.enc, Hex.fromBytes encoded.bytes )
                    |> Expect.equal
                        ( [ ( "mediatype", "ptt" ) ]
                        , Encode.message [ ( 8, Encode.message [ ( 2, Encode.string "audio/ogg; codecs=opus" ), ( 5, Encode.uint32 9 ), ( 6, Encode.bool True ), ( 19, Encode.bytes (Hex.toBytes "00326400") ) ] ) ]
                            |> Encode.encode
                            |> Hex.fromBytes
                        )
        , Test.test "an audio file isn't a voice message, whatever its length" <|
            \() ->
                [ [ ( 5, Encode.uint32 9 ) ], [ ( 5, Encode.uint32 9 ), ( 6, Encode.bool True ) ] ]
                    |> List.map
                        (\fields ->
                            case Encode.message [ ( 8, Encode.message fields ) ] |> Encode.encode |> Message.decode |> Maybe.map .body of
                                Just (Message.Media m) ->
                                    Maybe.map .seconds m.voice

                                _ ->
                                    Nothing
                        )
                    |> Expect.equal [ Nothing, Just 9 ]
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


dinner : Message.Poll
dinner =
    { options = [ "Pizza", "Sushi 🍣" ], multiple = False, secret = Hex.toBytes "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f" }


singlePoll : String
singlePoll =
    "9a02221a20000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f820422120744696e6e65723f1a070a0550697a7a611a0c0a0a537573686920f09f8da32001"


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


summary : Message.Body -> Maybe ( String, Maybe String, Maybe String )
summary body =
    case body of
        Message.Media m ->
            Just ( Message.kindToString m.kind, m.caption, m.mimetype )

        _ ->
            Nothing


{-| A media body with its bytes as hex, to compare.
-}
located : Message.Body -> Maybe { kind : String, caption : Maybe String, thumbnail : Maybe String, key : String, sha256 : Maybe String, path : Maybe String, url : Maybe String, length : Maybe Int, timestamp : Maybe Int, name : Maybe String, size : Maybe { width : Int, height : Int } }
located body =
    case body of
        Message.Media m ->
            m.reference
                |> Maybe.map
                    (\r ->
                        { kind = Message.kindToString m.kind
                        , caption = m.caption
                        , thumbnail = Maybe.map Hex.fromBytes m.thumbnail
                        , key = Hex.fromBytes r.key
                        , sha256 = Maybe.map Hex.fromBytes r.sha256
                        , path = r.path
                        , url = r.url
                        , length = r.length
                        , timestamp = m.timestamp
                        , name = m.name
                        , size = m.size
                        }
                    )

        _ ->
            Nothing
