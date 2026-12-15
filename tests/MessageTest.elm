module MessageTest exposing (suite)

{-| Messages encoded by robotina's TypeScript protobufs, and our own encoders.
-}

import Base64
import Bytes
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
                    }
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
        ]


summary : Message.Body -> Maybe ( String, Maybe String, Maybe String )
summary body =
    case body of
        Message.Media m ->
            Just ( Message.kindToString m.kind, m.caption, m.mimetype )

        _ ->
            Nothing


{-| A media body with its bytes as hex, to compare.
-}
located : Message.Body -> Maybe { kind : String, caption : Maybe String, thumbnail : Maybe String, key : String, sha256 : Maybe String, path : Maybe String, url : Maybe String, length : Maybe Int, timestamp : Maybe Int, name : Maybe String }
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
                        }
                    )

        _ ->
            Nothing
