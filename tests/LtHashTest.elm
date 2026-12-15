module LtHashTest exposing (suite)

{-| robotina's `LtHash.test.ts`, with its reference vectors (from the
`whatsapp-rust-bridge` Baileys uses).
-}

import Expect
import Hex
import Test
import WhatsApp.LtHash as LtHash


a : String
a =
    "a0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebf"


b : String
b =
    "b0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecf"


c : String
c =
    "c0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedf"


hex : LtHash.LtHash -> String
hex =
    LtHash.toBytes >> Hex.fromBytes


add : List String -> LtHash.LtHash -> LtHash.LtHash
add values hash =
    LtHash.subtractThenAdd hash [] (List.map Hex.toBytes values)


suite : Test.Test
suite =
    Test.describe "WhatsApp.LtHash"
        [ Test.test "matches the reference for additions and a replacement" <|
            \() ->
                let
                    h1 =
                        add [ a ] LtHash.empty

                    h2 =
                        add [ b ] h1

                    h3 =
                        LtHash.subtractThenAdd h2 [ Hex.toBytes a ] [ Hex.toBytes c ]
                in
                [ hex h1, hex h2, hex h3 ]
                    |> Expect.equal
                        [ "b95ef84478853fbad2289cd27a2ed1a574798a36ee9cbbcd45dca88611ace4313c28e66a316a67955926c208f72cb28937545f829f317836c83e298f4e84ce272c939714033f23dbb07815d7f4ad9e0530cd2b655474e3cc04d062bf27d034a43699884a8d980a11ac54559d9123bd4a6395463fdd987f334edbdaa21847c293"
                        , "d8b7554da98fd7b177739c4ba680b2940a8f43d787b6b022040adb4e61ddfeb4c2815e6dccfd1b5b91f22561f169cda5f5a79f328bac0515cc9d69d621d63aae0b17c019e2ced87ac30e7751766677a5128a8b4aabcd4fa7b011c3485284103067baaa7e49af6c64248be7532ace7ddb70f781f1eca4bb3722c0563f0c747aa0"
                        , "a1e0fda3a227dc9fb901bb00002070b2c1a1507786e3126daff4231a8a873f6a3fe0d9fbb36fda56a49b8a8323f3214b8d44c48c7a3ccff34e97f645ce6e10281b07bcfc0f4804e73d99cebc6c5d74c9b840a63f7f97952877bdeca19b5299dc2ed4d181754dc13d2b5ec6245e4cfd80563e8fe166fcbe9971f31155b55a0d44"
                        ]
        , Test.test "does not depend on the order of the values" <|
            \() ->
                [ hex (add [ c, b, a ] LtHash.empty), hex (add [ c ] (add [ a, b ] LtHash.empty)) ]
                    |> Expect.equal [ hex (add [ a, b, c ] LtHash.empty), hex (add [ a, b, c ] LtHash.empty) ]
        , Test.test "removing every value gives the empty hash back" <|
            \() ->
                LtHash.subtractThenAdd (add [ a, b, c ] LtHash.empty) (List.map Hex.toBytes [ a, b, c ] |> List.reverse) []
                    |> hex
                    |> Expect.equal (String.repeat 256 "0")
        , Test.test "reads back only a 128-byte hash" <|
            \() ->
                [ LtHash.fromBytes (LtHash.toBytes (add [ a ] LtHash.empty)) |> Maybe.map hex
                , LtHash.fromBytes (Hex.toBytes a) |> Maybe.map hex
                ]
                    |> Expect.equal [ Just (hex (add [ a ] LtHash.empty)), Nothing ]
        ]
