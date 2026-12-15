module WhatsApp.LtHash exposing
    ( LtHash, empty, subtractThenAdd
    , toBytes, fromBytes
    )

{-| LT-hash ("lattice hash"): a homomorphic hash over a set of values, which
app-state sync uses to authenticate a whole collection without hashing it
from scratch after every change. The hash is 64 little-endian `uint16` words
(128 bytes). Adding a value expands it with HKDF (info `"WhatsApp Patch
Integrity"`, no salt) to 128 bytes and adds the words with wrap-around;
removing it subtracts them. The order does not matter, so a collection's hash
can be kept current one mutation at a time.

A port of robotina's `LtHash.ts`.

@docs LtHash, empty, subtractThenAdd
@docs toBytes, fromBytes

-}

import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto


type LtHash
    = LtHash (List Int)


{-| The hash of no values: all zeros.
-}
empty : LtHash
empty =
    LtHash (List.repeat 64 0)


{-| `hash` with `removed` taken out and `added` put in.
-}
subtractThenAdd : LtHash -> List Bytes.Bytes -> List Bytes.Bytes -> LtHash
subtractThenAdd (LtHash hash) removed added =
    let
        step op value acc =
            List.map2 (\a b -> modBy 65536 (op a b)) acc (expand value)
    in
    LtHash (List.foldl (step (+)) (List.foldl (step (-)) hash removed) added)


expand : Bytes.Bytes -> List Int
expand value =
    Crypto.hkdf { salt = Bytes.Encode.encode (Bytes.Encode.sequence []), info = Bytes.Encode.encode (Bytes.Encode.string "WhatsApp Patch Integrity"), length = 128 } value
        |> words
        |> Maybe.withDefault []


toBytes : LtHash -> Bytes.Bytes
toBytes (LtHash hash) =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map (Bytes.Encode.unsignedInt16 Bytes.LE) hash))


{-| A stored hash; `Nothing` unless it is 128 bytes.
-}
fromBytes : Bytes.Bytes -> Maybe LtHash
fromBytes bytes =
    if Bytes.width bytes == 128 then
        Maybe.map LtHash (words bytes)

    else
        Nothing


words : Bytes.Bytes -> Maybe (List Int)
words bytes =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( 64, [] )
            (\( n, acc ) ->
                if n == 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done (List.reverse acc))

                else
                    Bytes.Decode.map (\w -> Bytes.Decode.Loop ( n - 1, w :: acc )) (Bytes.Decode.unsignedInt16 Bytes.LE)
            )
        )
        bytes
