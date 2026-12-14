module Hex exposing (fromBytes, toBytes)

{-| Test helpers: compare `Bytes` as hex strings, because `==` on `Bytes` is
always `True` in Elm.
-}

import Bytes
import Bytes.Decode
import Bytes.Encode


toBytes : String -> Bytes.Bytes
toBytes hex =
    let
        digit c =
            String.indexes (String.fromChar c) "0123456789abcdef" |> List.head |> Maybe.withDefault 0

        go chars acc =
            case chars of
                a :: b :: rest ->
                    go rest (Bytes.Encode.unsignedInt8 (digit a * 16 + digit b) :: acc)

                _ ->
                    List.reverse acc
    in
    Bytes.Encode.encode (Bytes.Encode.sequence (go (String.toList (String.toLower hex)) []))


fromBytes : Bytes.Bytes -> String
fromBytes bytes =
    let
        digit n =
            String.slice n (n + 1) "0123456789abcdef"

        step ( n, acc ) =
            if n == 0 then
                Bytes.Decode.succeed (Bytes.Decode.Done (String.concat (List.reverse acc)))

            else
                Bytes.Decode.map (\b -> Bytes.Decode.Loop ( n - 1, (digit (b // 16) ++ digit (modBy 16 b)) :: acc )) Bytes.Decode.unsignedInt8
    in
    Bytes.Decode.decode (Bytes.Decode.loop ( Bytes.width bytes, [] ) step) bytes
        |> Maybe.withDefault ""
