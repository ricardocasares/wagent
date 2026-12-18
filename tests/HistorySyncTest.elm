module HistorySyncTest exposing (suite)

{-| History chunks as robotina's fixtures have them (`fixtures/historySync.ts`:
protobufjs encodings, compressed with Node's zlib).
-}

import Bytes
import Bytes.Encode
import Dict
import Expect
import Hex
import Test
import WhatsApp.Chat as Chat
import WhatsApp.HistorySync as HistorySync


{-| A whole chunk at once: every step the client takes, one after the other.
-}
read : String -> Bytes.Bytes -> Result String { items : List HistorySync.Item, numbers : List ( String, String ), names : List ( String, String ) }
read me compressed =
    HistorySync.inflate compressed
        |> Result.andThen HistorySync.open
        |> Result.map
            (\chunk ->
                let
                    conversations =
                        List.filterMap (HistorySync.conversation me) chunk.conversations
                in
                { items = List.concatMap .items conversations
                , numbers = chunk.numbers ++ List.concatMap .numbers conversations
                , names = chunk.names ++ List.concatMap .names conversations
                }
            )


suite : Test.Test
suite =
    Test.describe "WhatsApp.HistorySync"
        [ Test.test "reads robotina's bootstrap chunk: Bob's chat and his message" <|
            \() ->
                read "15551234567:7@s.whatsapp.net" (Hex.toBytes bootstrapChunkZlib)
                    |> Result.map (.items >> List.map (\item -> ( item.entry, item.media )))
                    |> Expect.equal
                        (Ok
                            [ ( { chat = "5511999998888@s.whatsapp.net"
                                , id = "3EB0B033"
                                , sender = "5511999998888@s.whatsapp.net"
                                , name = Just "Bob"
                                , fromMe = False
                                , timestamp = 1700000051
                                , text = "history message 51"
                                , kind = Chat.Said
                                , status = Chat.Read
                                , quote = Nothing
                                , reactions = Dict.empty
                                , revision = Chat.Original
                                , timer = Nothing
                                }
                              , Nothing
                              )
                            ]
                        )
        , Test.test "reads the phone number of a chat's LID" <|
            \() ->
                read "15551234567:7@s.whatsapp.net" (Hex.toBytes bootstrapChunkZlib)
                    |> Result.map .numbers
                    |> Expect.equal (Ok [ ( "98765432109876@lid", "5511999998888@s.whatsapp.net" ) ])
        , Test.test "reads what people call themselves from a PUSH_NAME chunk" <|
            \() ->
                read "15551234567:7@s.whatsapp.net" (Hex.toBytes pushNameChunkZlib)
                    |> Result.map (.names >> List.sort)
                    |> Expect.equal (Ok [ ( "5511999998888@s.whatsapp.net", "Bob" ), ( "98765432109876@lid", "R2D2" ) ])
        , Test.test "an empty chunk has nothing to import" <|
            \() ->
                read "me@s.whatsapp.net" (Hex.toBytes "789c030000000001")
                    |> Expect.equal (Ok { items = [], numbers = [], names = [] })
        , Test.test "a chunk that inflates to something else fails" <|
            \() ->
                read "me@s.whatsapp.net" (Hex.toBytes "789c63070000080008")
                    |> Expect.equal (Err "the history chunk is not a HistorySync")
        , Test.test "a chunk that doesn't inflate fails" <|
            \() ->
                read "me@s.whatsapp.net" (Hex.toBytes "0102030405")
                    |> Expect.equal (Err "the history chunk does not inflate")
        , Test.test "a chunk opens without reading its conversations" <|
            \() ->
                HistorySync.inflate (Hex.toBytes bootstrapChunkZlib)
                    |> Result.andThen HistorySync.open
                    |> Result.map (\chunk -> ( List.length chunk.conversations, chunk.names ))
                    |> Expect.equal (Ok ( 1, [] ))
        , Test.test "a conversation that isn't one is skipped" <|
            \() ->
                HistorySync.conversation "me@s.whatsapp.net" (Hex.toBytes "0a05")
                    |> Expect.equal Nothing
        , Test.test "conversations are read about 250 kB at a time, and at least one" <|
            \() ->
                let
                    sized n =
                        Bytes.Encode.encode (Bytes.Encode.sequence (List.repeat n (Bytes.Encode.unsignedInt8 0)))

                    widths =
                        Tuple.mapBoth (List.map Bytes.width) (List.map Bytes.width)
                in
                [ [ 100000, 100000, 100000, 100000 ], [ 600000, 10 ], [] ]
                    |> List.map (List.map sized >> HistorySync.slice >> widths)
                    |> Expect.equal [ ( [ 100000, 100000, 100000 ], [ 100000 ] ), ( [ 600000 ], [ 10 ] ), ( [], [] ) ]
        , Test.test "chunks import 500 messages at a time" <|
            \() ->
                List.repeat 1201 ()
                    |> List.indexedMap (\i _ -> { entry = { chat = "c", id = String.fromInt i, sender = "s", name = Nothing, fromMe = True, timestamp = i, text = "", kind = Chat.Said, status = Chat.Sent, quote = Nothing, reactions = Dict.empty, revision = Chat.Original, timer = Nothing }, media = Nothing })
                    |> HistorySync.batch
                    |> Tuple.mapBoth List.length (HistorySync.batch >> Tuple.mapBoth List.length List.length)
                    |> Expect.equal ( 500, ( 500, 201 ) )
        ]


{-| An `INITIAL_BOOTSTRAP` chunk (no `syncType` on the wire), `chunkOrder` 1,
`progress` 12: Bob's chat (`name` "Bob", a `lidJid`) with one incoming
message, "history message 51" at 1700000051.
-}
bootstrapChunkZlib : String
bootstrapChunkZlib =
    "789c139acbc825636a6a68680902161616160ec57ae5198925c58905057a79a92542d15ce15c5af8d50830487118bb3a193819181b0b89700965641697e417552ae4a6161727a6a72a981a4a6c7e747e159b02f32c462ee7fcbc92c4e41205534301460db0b0016316b3537ed22526214b0b733353136323430310cb2127334583d180070081192dd3"


{-| A `PUSH_NAME` chunk (`syncType` 4) with two `pushnames`, encoded by hand
and compressed with Python's zlib.
-}
pushNameChunkZlib : String
pushNameChunkZlib =
    "789ce360b152e69231353534b404010b207028d62bcf482c294e2c28d0cb4b2d116276ca4fb292e212b2b4303733353136323400b11c7232538458828c5c8c0018691023"
