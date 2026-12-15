module ReceiptTest exposing (suite)

{-| Receipts, acks and retries, with robotina's vectors (`Messages.test.ts`,
`WhatsAppClient.test.ts`).
-}

import Bytes
import Bytes.Encode
import Dict
import Expect
import Hex
import Test
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Receipt as Receipt
import WhatsApp.Retry as Retry


suite : Test.Test
suite =
    Test.describe "Receipts and retries"
        [ parsing
        , acks
        , reading
        , statuses
        , asking
        , resending
        ]


bob : String
bob =
    "15551230002@s.whatsapp.net"


group : String
group =
    "120363000000000000@g.us"


me : { jid : String, lid : Maybe String }
me =
    { jid = "15551230001:3@s.whatsapp.net", lid = Just "98765:3@lid" }


parsing : Test.Test
parsing =
    Test.describe "Receipt.parse"
        [ Test.test "a plain receipt from a device is a delivery of our messages in its user's chat" <|
            \() ->
                node "receipt" [ ( "from", "15551230002:4@s.whatsapp.net" ), ( "id", "A" ), ( "t", "5" ) ] []
                    |> Receipt.parse me
                    |> Expect.equal (Just { chat = bob, fromMe = True, sender = "15551230002:4@s.whatsapp.net", ids = [ "A" ], kind = Receipt.Advance Chat.Delivered })
        , Test.test "read, read-self, played, sender and delivery map to statuses; other types are dropped" <|
            \() ->
                [ Just "delivery", Just "read", Just "read-self", Just "played", Just "sender", Just "inactive", Just "peer_msg" ]
                    |> List.map
                        (\kind ->
                            node "receipt" ([ ( "from", bob ), ( "id", "A" ) ] ++ (kind |> Maybe.map (\k -> [ ( "type", k ) ]) |> Maybe.withDefault [])) []
                                |> Receipt.parse me
                                |> Maybe.map .kind
                        )
                    |> Expect.equal
                        [ Just (Receipt.Advance Chat.Delivered)
                        , Just (Receipt.Advance Chat.Read)
                        , Just (Receipt.Advance Chat.Read)
                        , Just (Receipt.Advance Chat.Played)
                        , Just (Receipt.Advance Chat.Sent)
                        , Nothing
                        , Nothing
                        ]
        , Test.test "the ids in its list come after its own" <|
            \() ->
                node "receipt" [ ( "from", bob ), ( "id", "A" ), ( "type", "read" ) ] [ node "list" [] [ node "item" [ ( "id", "B" ) ] [], node "item" [ ( "id", "C" ) ] [] ] ]
                    |> Receipt.parse me
                    |> Maybe.map .ids
                    |> Expect.equal (Just [ "A", "B", "C" ])
        , Test.test "a group receipt names the group and the member who read" <|
            \() ->
                node "receipt" [ ( "from", group ), ( "participant", bob ), ( "id", "G" ), ( "type", "read" ) ] []
                    |> Receipt.parse me
                    |> Expect.equal (Just { chat = group, fromMe = True, sender = bob, ids = [ "G" ], kind = Receipt.Advance Chat.Read })
        , Test.test "read-self from our phone names the chat as recipient: their message, read by us" <|
            \() ->
                node "receipt" [ ( "from", "15551230001@s.whatsapp.net" ), ( "recipient", bob ), ( "id", "T" ), ( "type", "read-self" ) ] []
                    |> Receipt.parse me
                    |> Maybe.map (\r -> ( r.chat, r.fromMe ))
                    |> Expect.equal (Just ( bob, False ))
        , Test.test "sender and retry receipts from our own devices are about our messages" <|
            \() ->
                [ "sender", "retry" ]
                    |> List.map
                        (\kind ->
                            node "receipt" [ ( "from", "15551230001:5@s.whatsapp.net" ), ( "recipient", bob ), ( "id", "M" ), ( "type", kind ) ] []
                                |> Receipt.parse me
                                |> Maybe.map (\r -> ( r.chat, r.fromMe, r.sender ))
                        )
                    |> Expect.equal [ Just ( bob, True, "15551230001:5@s.whatsapp.net" ), Just ( bob, True, "15551230001:5@s.whatsapp.net" ) ]
        , Test.test "our own LID devices are recognised by our LID" <|
            \() ->
                node "receipt" [ ( "from", "98765:5@lid" ), ( "recipient", "4444@lid" ), ( "id", "M" ), ( "type", "sender" ) ] []
                    |> Receipt.parse me
                    |> Maybe.map (\r -> ( r.chat, r.fromMe ))
                    |> Expect.equal (Just ( "4444@lid", True ))
        , Test.test "a retry receipt carries its count, at least 1" <|
            \() ->
                [ [ node "retry" [ ( "count", "3" ) ] [] ], [] ]
                    |> List.map (\kids -> node "receipt" [ ( "from", bob ), ( "id", "A" ), ( "type", "retry" ) ] kids |> Receipt.parse me |> Maybe.map .kind)
                    |> Expect.equal [ Just (Receipt.Retry 3), Just (Receipt.Retry 1) ]
        , Test.test "without an id or a sender there is nothing to go on" <|
            \() ->
                [ node "receipt" [ ( "from", bob ) ] [], node "receipt" [ ( "id", "A" ) ] [] ]
                    |> List.map (Receipt.parse me)
                    |> Expect.equal [ Nothing, Nothing ]
        ]


acks : Test.Test
acks =
    Test.describe "Receipt.ack"
        [ Test.test "a message ack is sent, at the server's time, in the user's chat" <|
            \() ->
                node "ack" [ ( "class", "message" ), ( "id", "A" ), ( "t", "1700000000" ), ( "from", "15551230002:1@s.whatsapp.net" ) ] []
                    |> Receipt.ack
                    |> Expect.equal (Just { chat = bob, id = "A", status = Chat.Sent, timestamp = Just 1700000000 })
        , Test.test "an ack with an error is a failure; a group keeps its JID" <|
            \() ->
                node "ack" [ ( "class", "message" ), ( "id", "G" ), ( "from", group ), ( "error", "479" ) ] []
                    |> Receipt.ack
                    |> Expect.equal (Just { chat = group, id = "G", status = Chat.Failed, timestamp = Nothing })
        , Test.test "acks of other stanzas are not about messages" <|
            \() ->
                node "ack" [ ( "class", "receipt" ), ( "id", "A" ), ( "from", bob ) ] []
                    |> Receipt.ack
                    |> Expect.equal Nothing
        ]


reading : Test.Test
reading =
    Test.describe "Receipt.read"
        [ Test.test "one read receipt per chat and author, stamped, ours left out" <|
            \() ->
                Receipt.read 1700000000
                    [ incoming bob bob "A1"
                    , incoming bob bob "A2"
                    , incoming group bob "G1"
                    , incoming group "15551230003@s.whatsapp.net" "G2"
                    , { entry | chat = bob, id = "MINE", fromMe = True }
                    ]
                    |> List.map shape
                    |> Expect.equal
                        [ Shape "receipt" [ ( "id", "A1" ), ( "t", "1700000000" ), ( "to", bob ), ( "type", "read" ) ] [ Shape "list" [] [ Shape "item" [ ( "id", "A2" ) ] [] Nothing ] Nothing ] Nothing
                        , Shape "receipt" [ ( "id", "G1" ), ( "t", "1700000000" ), ( "to", group ), ( "participant", bob ), ( "type", "read" ) ] [] Nothing
                        , Shape "receipt" [ ( "id", "G2" ), ( "t", "1700000000" ), ( "to", group ), ( "participant", "15551230003@s.whatsapp.net" ), ( "type", "read" ) ] [] Nothing
                        ]
        , Test.test "nothing to read, nothing to send" <|
            \() ->
                Receipt.read 1 [ { entry | fromMe = True } ] |> Expect.equal []
        ]


statuses : Test.Test
statuses =
    Test.describe "Chat statuses"
        [ Test.test "a status only moves forward" <|
            \() ->
                [ Chat.Pending, Chat.Sent, Chat.Delivered, Chat.Read ]
                    |> List.map (\s -> Chat.advance s { entry | status = Chat.Delivered } |> Maybe.map .status)
                    |> Expect.equal [ Nothing, Nothing, Nothing, Just Chat.Read ]
        , Test.test "a failure always applies, and anything after it" <|
            \() ->
                ( Chat.advance Chat.Failed { entry | status = Chat.Read } |> Maybe.map .status
                , Chat.advance Chat.Sent { entry | status = Chat.Failed } |> Maybe.map .status
                )
                    |> Expect.equal ( Just Chat.Failed, Just Chat.Sent )
        , Test.test "unread are their messages not yet read" <|
            \() ->
                Chat.empty
                    |> Chat.insert (incoming bob bob "A")
                    |> Chat.insert { entry | id = "B", timestamp = 2, status = Chat.Read }
                    |> Chat.insert { entry | id = "C", timestamp = 3, fromMe = True, status = Chat.Sent }
                    |> Chat.insert { entry | id = "D", timestamp = 4 }
                    |> (\chats -> ( Chat.unread bob chats |> List.map .id, Chat.summaries chats |> List.map .unread ))
                    |> Expect.equal ( [ "A", "D" ], [ 2 ] )
        ]


asking : Test.Test
asking =
    Test.describe "Retry.receipt"
        [ Test.test "asks for a re-send with our registration id" <|
            \() ->
                node "message" [ ( "from", bob ), ( "id", "ID1" ), ( "t", "1700000000" ) ] []
                    |> Retry.receipt { count = 1, registrationId = 0x01020304, keys = Nothing }
                    |> Maybe.map shape
                    |> Expect.equal
                        (Just
                            (Shape "receipt"
                                [ ( "id", "ID1" ), ( "type", "retry" ), ( "to", bob ) ]
                                [ Shape "retry" [ ( "count", "1" ), ( "id", "ID1" ), ( "t", "1700000000" ), ( "v", "1" ), ( "error", "0" ) ] [] Nothing
                                , Shape "registration" [] [] (Just "01020304")
                                ]
                                Nothing
                            )
                        )
        , Test.test "names the participant and recipient and attaches our keys" <|
            \() ->
                node "message" [ ( "from", group ), ( "participant", bob ), ( "id", "ID2" ), ( "t", "1700000001" ) ] []
                    |> Retry.receipt { count = 2, registrationId = 258, keys = Just retryKeys }
                    |> Maybe.map shape
                    |> Expect.equal
                        (Just
                            (Shape "receipt"
                                [ ( "id", "ID2" ), ( "type", "retry" ), ( "to", group ), ( "participant", bob ) ]
                                [ Shape "retry" [ ( "count", "2" ), ( "id", "ID2" ), ( "t", "1700000001" ), ( "v", "1" ), ( "error", "0" ) ] [] Nothing
                                , Shape "registration" [] [] (Just "00000102")
                                , Shape "keys"
                                    []
                                    [ Shape "type" [] [] (Just "05")
                                    , Shape "identity" [] [] (Just (filled 32 0))
                                    , Shape "key" [] [ Shape "id" [] [] (Just "000007"), Shape "value" [] [] (Just (filled 32 120)) ] Nothing
                                    , Shape "skey" [] [ Shape "id" [] [] (Just "010203"), Shape "value" [] [] (Just (filled 32 40)), Shape "signature" [] [] (Just (filled 64 80)) ] Nothing
                                    , Shape "device-identity" [] [] (Just (filled 5 200))
                                    ]
                                    Nothing
                                ]
                                Nothing
                            )
                        )
        , Test.test "with no one-time pre-key left the keys skip it, and a recipient is named" <|
            \() ->
                node "message" [ ( "from", "15551230001:2@s.whatsapp.net" ), ( "recipient", bob ), ( "id", "ID3" ), ( "t", "1" ) ] []
                    |> Retry.receipt { count = 1, registrationId = 1, keys = Just { retryKeys | preKey = Nothing } }
                    |> Maybe.map (\r -> ( BinaryNode.attr "recipient" r, BinaryNode.child "keys" r |> Maybe.map (shape >> tags) ))
                    |> Expect.equal (Just ( Just bob, Just [ "type", "identity", "skey", "device-identity" ] ))
        , Test.test "the keys in a retry receipt read back as the sender's bundle" <|
            \() ->
                node "message" [ ( "from", bob ), ( "id", "ID1" ), ( "t", "1" ) ] []
                    |> Retry.receipt { count = 2, registrationId = 258, keys = Just retryKeys }
                    |> Maybe.andThen (Retry.bundle bob)
                    |> Maybe.map
                        (\( jid, b ) ->
                            ( ( jid, b.registrationId, Hex.fromBytes b.identity )
                            , ( b.signedPreKey.id, Hex.fromBytes b.signedPreKey.public, Hex.fromBytes b.signedPreKey.signature )
                            , b.preKey |> Maybe.map (\p -> ( p.id, Hex.fromBytes p.public ))
                            )
                        )
                    |> Expect.equal (Just ( ( bob, 258, filled 32 0 ), ( 0x00010203, filled 32 40, filled 64 80 ), Just ( 7, filled 32 120 ) ))
        , Test.test "a retry receipt without keys has no bundle" <|
            \() ->
                node "message" [ ( "from", bob ), ( "id", "ID1" ), ( "t", "1" ) ] []
                    |> Retry.receipt { count = 1, registrationId = 258, keys = Nothing }
                    |> Maybe.andThen (Retry.bundle bob)
                    |> Expect.equal Nothing
        , Test.test "attempts are counted per key" <|
            \() ->
                Dict.empty
                    |> Retry.bump "A:"
                    |> Tuple.second
                    |> Retry.bump "A:"
                    |> Tuple.mapSecond (Retry.bump "B:" >> Tuple.first)
                    |> Expect.equal ( 2, 1 )
        , Test.test "robotina's MAX_RETRIES" <|
            \() ->
                Retry.max |> Expect.equal 5
        ]


resending : Test.Test
resending =
    Test.describe "Retry.resend"
        [ Test.test "sends the one device's enc again, bare, with the count and our identity" <|
            \() ->
                encrypted
                    |> Retry.resend { count = 2, deviceIdentity = bytes [ 1, 2 ], recipient = Nothing } bob
                    |> Maybe.map shape
                    |> Expect.equal
                        (Just
                            (Shape "message"
                                [ ( "id", "M1" ), ( "to", bob ), ( "type", "text" ) ]
                                [ Shape "enc" [ ( "v", "2" ), ( "type", "pkmsg" ), ( "count", "2" ) ] [] (Just "aabb")
                                , Shape "device-identity" [] [] (Just "0102")
                                ]
                                Nothing
                            )
                        )
        , Test.test "a resend to one of our devices names the chat as recipient" <|
            \() ->
                encrypted
                    |> Retry.resend { count = 1, deviceIdentity = bytes [], recipient = Just bob } "15551230001@s.whatsapp.net"
                    |> Maybe.map .attrs
                    |> Expect.equal (Just [ ( "recipient", bob ), ( "id", "M1" ), ( "to", "15551230001@s.whatsapp.net" ), ( "type", "text" ) ])
        , Test.test "nothing encrypted, nothing to send" <|
            \() ->
                { encrypted | content = BinaryNode.Nodes [ node "participants" [] [] ] }
                    |> Retry.resend { count = 1, deviceIdentity = bytes [], recipient = Nothing } bob
                    |> Expect.equal Nothing
        , Test.test "the key query insists on fresh keys" <|
            \() ->
                Retry.bundleQuery bob "q1"
                    |> shape
                    |> Expect.equal
                        (Shape "iq"
                            [ ( "id", "q1" ), ( "to", "s.whatsapp.net" ), ( "type", "get" ), ( "xmlns", "encrypt" ) ]
                            [ Shape "key" [] [ Shape "user" [ ( "jid", bob ), ( "reason", "identity" ) ] [] Nothing ] Nothing ]
                            Nothing
                        )
        ]



-- FIXTURES


entry : Chat.Entry
entry =
    { chat = bob, id = "A", sender = bob, name = Nothing, fromMe = False, timestamp = 1, text = "hi", kind = Chat.Said, status = Chat.Delivered, quote = Nothing, reactions = Dict.empty, revision = Chat.Original, timer = Nothing }


incoming : String -> String -> String -> Chat.Entry
incoming chat sender id =
    { entry | chat = chat, sender = sender, id = id }


retryKeys : Retry.Keys
retryKeys =
    { identity = Hex.toBytes (filled 32 0)
    , signedPreKey = { id = 0x00010203, public = Hex.toBytes (filled 32 40), signature = Hex.toBytes (filled 64 80) }
    , preKey = Just { id = 7, public = Hex.toBytes (filled 32 120) }
    , deviceIdentity = Hex.toBytes (filled 5 200)
    }


{-| What `Messages.encrypt` makes for a single device.
-}
encrypted : BinaryNode.Node
encrypted =
    node "message"
        [ ( "id", "M1" ), ( "to", bob ), ( "type", "text" ) ]
        [ node "participants" [] [ node "to" [ ( "jid", bob ) ] [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", "pkmsg" ) ], content = BinaryNode.Data (bytes [ 0xAA, 0xBB ]) } ] ] ]


{-| robotina's `bytes(n, start)`: `n` bytes counting up from `start`, as hex.
-}
filled : Int -> Int -> String
filled n start =
    Hex.fromBytes (bytes (List.map (\i -> modBy 256 (start + i)) (List.range 0 (n - 1))))


bytes : List Int -> Bytes.Bytes
bytes list =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 list))


node : String -> List ( String, String ) -> List BinaryNode.Node -> BinaryNode.Node
node tag attrs kids =
    { tag = tag
    , attrs = attrs
    , content =
        if List.isEmpty kids then
            BinaryNode.Empty

        else
            BinaryNode.Nodes kids
    }


{-| A node with its bytes as hex, so it can be compared.
-}
type Shape
    = Shape String (List ( String, String )) (List Shape) (Maybe String)


shape : BinaryNode.Node -> Shape
shape n =
    case n.content of
        BinaryNode.Nodes kids ->
            Shape n.tag n.attrs (List.map shape kids) Nothing

        BinaryNode.Data data ->
            Shape n.tag n.attrs [] (Just (Hex.fromBytes data))

        BinaryNode.Text text ->
            Shape n.tag n.attrs [] (Just text)

        BinaryNode.Empty ->
            Shape n.tag n.attrs [] Nothing


tags : Shape -> List String
tags (Shape _ _ kids _) =
    List.map (\(Shape tag _ _ _) -> tag) kids
