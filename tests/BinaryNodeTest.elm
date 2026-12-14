module BinaryNodeTest exposing (suite)

import Bytes.Encode
import Expect
import Hex
import Test
import WhatsApp.BinaryNode as BinaryNode


suite : Test.Test
suite =
    Test.describe "WhatsApp.BinaryNode"
        [ Test.test "encodes a ping exactly like robotina" <|
            \() ->
                BinaryNode.encode ping
                    |> Hex.fromBytes
                    |> Expect.equal pingHex
        , Test.test "decodes robotina's ping" <|
            \() ->
                BinaryNode.decode (Hex.toBytes pingHex)
                    |> Result.map (\node -> ( node.tag, node.attrs, BinaryNode.child "ping" node |> Maybe.map .tag ))
                    |> Expect.equal (Ok ( "iq", ping.attrs, Just "ping" ))
        , Test.test "an empty child list is not empty content" <|
            \() ->
                BinaryNode.encode { tag = "list", attrs = [], content = BinaryNode.Nodes [] }
                    |> Hex.fromBytes
                    |> Expect.equal "00f8027100"
        , Test.test "binary content and JIDs round-trip" <|
            \() ->
                let
                    node =
                        { tag = "message"
                        , attrs = [ ( "to", "491701234567:3@s.whatsapp.net" ), ( "id", "3EB0ABCDEF" ), ( "type", "text" ) ]
                        , content =
                            BinaryNode.Nodes
                                [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", "pkmsg" ) ], content = BinaryNode.Data (Hex.toBytes "deadbeef00ff") } ]
                        }
                in
                BinaryNode.encode node
                    |> BinaryNode.decode
                    |> Result.map (BinaryNode.encode >> Hex.fromBytes)
                    |> Expect.equal (Ok (Hex.fromBytes (BinaryNode.encode node)))
        , Test.test "attr, child and children" <|
            \() ->
                let
                    node =
                        { tag = "pair-device"
                        , attrs = [ ( "id", "1" ) ]
                        , content =
                            BinaryNode.Nodes
                                [ { tag = "ref", attrs = [], content = BinaryNode.Data (Bytes.Encode.encode (Bytes.Encode.string "a")) }
                                , { tag = "ref", attrs = [], content = BinaryNode.Data (Bytes.Encode.encode (Bytes.Encode.string "b")) }
                                ]
                        }
                in
                ( BinaryNode.attr "id" node, BinaryNode.child "ref" node |> Maybe.map .tag, List.length (BinaryNode.children "ref" node) )
                    |> Expect.equal ( Just "1", Just "ref", 2 )
        , Test.test "rejects garbage" <|
            \() ->
                BinaryNode.decode (Hex.toBytes "00ff")
                    |> Result.map .tag
                    |> Expect.err
        ]


ping : BinaryNode.Node
ping =
    { tag = "iq"
    , attrs = [ ( "to", "s.whatsapp.net" ), ( "type", "get" ), ( "xmlns", "w:p" ), ( "id", "1234.56-7" ) ]
    , content = BinaryNode.Nodes [ { tag = "ping", attrs = [], content = BinaryNode.Empty } ]
    }


pingHex : String
pingHex =
    "00f80a1911030429165708ff851234b56a7ff801f80156"
