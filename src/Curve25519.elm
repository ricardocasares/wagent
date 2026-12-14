module Curve25519 exposing (publicKey, sharedSecret, sign, verify)

{-| Curve25519 as Signal and WhatsApp use it: X25519 key agreement and XEdDSA
signatures over the same key pairs, in pure Elm.

A port of TweetNaCl's field and point arithmetic. Not constant time: branches
and allocation depend on secret bits.

Private keys are 32 bytes. Public keys are 32 bytes, or 33 with Signal's
`0x05` type prefix.

-}

import Array
import Bitwise
import Bytes
import Bytes.Decode as Decode
import Bytes.Encode as Encode
import SHA512



-- X25519


{-| The public key of a private key.
-}
publicKey : Bytes.Bytes -> Maybe Bytes.Bytes
publicKey private =
    Maybe.map (\scalar -> fromList (x25519 scalar basePoint)) (privateBytes private)


{-| The X25519 shared secret. `Nothing` for malformed keys and for low-order
public keys (an all-zero secret).
-}
sharedSecret : Bytes.Bytes -> Bytes.Bytes -> Maybe Bytes.Bytes
sharedSecret private public =
    case ( privateBytes private, publicBytes public ) of
        ( Just scalar, Just u ) ->
            let
                secret =
                    x25519 scalar u
            in
            if List.all ((==) 0) secret then
                Nothing

            else
                Just (fromList secret)

        _ ->
            Nothing


basePoint : List Int
basePoint =
    9 :: List.repeat 31 0


x25519 : List Int -> List Int -> List Int
x25519 scalar u =
    let
        x =
            unpack u

        end =
            List.foldl (ladderStep x)
                { a = one, b = x, c = zero, d = one }
                (List.drop 1 (bits (clamp scalar)))
    in
    pack (mul end.a (invert end.c))


type alias Ladder =
    { a : Fe, b : Fe, c : Fe, d : Fe }


ladderStep : Fe -> Int -> Ladder -> Ladder
ladderStep x bit l =
    let
        swap =
            bit == 1

        ( a0, b0 ) =
            if swap then
                ( l.b, l.a )

            else
                ( l.a, l.b )

        ( c0, d0 ) =
            if swap then
                ( l.d, l.c )

            else
                ( l.c, l.d )

        e0 =
            add a0 c0

        a1 =
            sub a0 c0

        c1 =
            add b0 d0

        b1 =
            sub b0 d0

        d1 =
            square e0

        f =
            square a1

        a2 =
            mul c1 a1

        c2 =
            mul b1 e0

        e1 =
            add a2 c2

        a3 =
            sub a2 c2

        b2 =
            square a3

        c3 =
            sub d1 f

        c4 =
            mul c3 (add (mul c3 a24) d1)

        a4 =
            mul d1 f

        d2 =
            mul b2 x

        b3 =
            square e1
    in
    if swap then
        { a = b3, b = a4, c = d2, d = c4 }

    else
        { a = a4, b = b3, c = c4, d = d2 }



-- XEdDSA


{-| An XEdDSA signature (64 bytes), as libsignal and `curve25519-js` make it:

    a = clamp(privateKey);  A = a·B
    r = SHA-512(0xFE || 0xFF*31 || a || message || random) mod L;  R = r·B
    h = SHA-512(R || A || message) mod L;  s = (r + h·a) mod L
    signature = R || s, with the sign bit of A in the top bit of s.

`random` must be 64 fresh random bytes.

-}
sign : { private : Bytes.Bytes, message : Bytes.Bytes, random : Bytes.Bytes } -> Maybe Bytes.Bytes
sign { private, message, random } =
    if Bytes.width random /= 64 then
        Nothing

    else
        privateBytes private
            |> Maybe.map
                (\scalar ->
                    let
                        a =
                            clamp scalar

                        public =
                            packPoint (scalarMult (bits a) edBase)

                        r =
                            reduce (sha512 [ Encode.bytes nonceDomain, bytesOf a, Encode.bytes message, Encode.bytes random ])

                        commitment =
                            packPoint (scalarMult (bits r) edBase)

                        h =
                            reduce (sha512 [ bytesOf commitment, bytesOf public, Encode.bytes message ])

                        s =
                            modL (multiplyAdd h a r)

                        signBit =
                            Bitwise.and (Maybe.withDefault 0 (List.head (List.reverse public))) 0x80
                    in
                    fromList (commitment ++ setLast (Bitwise.or signBit) s)
                )


{-| Whether `signature` is a valid XEdDSA signature of `message` by the owner
of `public`. Anything malformed is invalid.
-}
verify : { public : Bytes.Bytes, message : Bytes.Bytes, signature : Bytes.Bytes } -> Bool
verify { public, message, signature } =
    case publicBytes public of
        Just u ->
            let
                sig =
                    toList signature

                commitment =
                    List.take 32 sig

                sBytes =
                    setLast (Bitwise.and 0x7F) (List.drop 32 sig)

                signBit =
                    Bitwise.and (Maybe.withDefault 0 (List.head (List.reverse sig))) 0x80

                denominator =
                    add (unpack u) one
            in
            if List.length sig /= 64 || not (lessThanL sBytes) || isZero denominator then
                False

            else
                let
                    edwardsKey =
                        setLast (Bitwise.or signBit) (pack (mul (sub (unpack u) one) (invert denominator)))
                in
                case unpackNegated edwardsKey of
                    Just negatedKey ->
                        let
                            h =
                                reduce (sha512 [ bytesOf commitment, bytesOf edwardsKey, Encode.bytes message ])
                        in
                        packPoint (pointAdd (scalarMult (bits h) negatedKey) (scalarMult (bits sBytes) edBase))
                            == commitment

                    Nothing ->
                        False

        Nothing ->
            False


{-| `0xFE` followed by 31 `0xFF`, XEdDSA's nonce hash domain separator.
-}
nonceDomain : Bytes.Bytes
nonceDomain =
    fromList (0xFE :: List.repeat 31 0xFF)


sha512 : List Encode.Encoder -> List Int
sha512 parts =
    SHA512.toByteValues (SHA512.fromBytes (Encode.encode (Encode.sequence parts)))



-- EDWARDS POINTS


{-| A point in extended coordinates: x = X/Z, y = Y/Z, xy = T/Z.
-}
type alias Point =
    { x : Fe, y : Fe, z : Fe, t : Fe }


neutral : Point
neutral =
    { x = zero, y = one, z = one, t = zero }


edBase : Point
edBase =
    { x = baseX, y = baseY, z = one, t = mul baseX baseY }


pointAdd : Point -> Point -> Point
pointAdd p q =
    let
        a =
            mul (sub p.y p.x) (sub q.y q.x)

        b =
            mul (add p.x p.y) (add q.x q.y)

        c =
            mul (mul p.t q.t) edD2

        d0 =
            mul p.z q.z

        d =
            add d0 d0

        e =
            sub b a

        f =
            sub d c

        g =
            add d c

        h =
            add b a
    in
    { x = mul e f, y = mul h g, z = mul g f, t = mul e h }


{-| `scalar·q` for a scalar given as bits, most significant first.
-}
scalarMult : List Int -> Point -> Point
scalarMult scalarBits q0 =
    List.foldl
        (\bit ( p, q ) ->
            if bit == 0 then
                ( pointAdd p p, pointAdd p q )

            else
                ( pointAdd p q, pointAdd q q )
        )
        ( neutral, q0 )
        scalarBits
        |> Tuple.first


packPoint : Point -> List Int
packPoint p =
    let
        zi =
            invert p.z
    in
    setLast (Bitwise.xor (Bitwise.shiftLeftBy 7 (parity (mul p.x zi)))) (pack (mul p.y zi))


{-| Decodes an Edwards point and negates it, for verification.
-}
unpackNegated : List Int -> Maybe Point
unpackNegated encoded =
    let
        y =
            unpack encoded

        num0 =
            square y

        den0 =
            mul num0 edD

        num =
            sub num0 one

        den =
            add one den0

        den2 =
            square den

        den4 =
            square den2

        den6 =
            mul den4 den2

        t =
            mul (mul (pow2523 (mul (mul den6 num) den)) num) den

        x0 =
            mul (mul t den) den

        x1 =
            if equal (mul (square x0) den) num then
                x0

            else
                mul x0 sqrtM1

        signBit =
            Bitwise.shiftRightBy 7 (Maybe.withDefault 0 (List.head (List.reverse encoded)))
    in
    if not (equal (mul (square x1) den) num) then
        Nothing

    else
        let
            x =
                if parity x1 == signBit then
                    sub zero x1

                else
                    x1
        in
        Just { x = x, y = y, z = one, t = mul x y }



-- SCALARS MOD L


{-| The group order L, little endian.
-}
groupOrder : List Int
groupOrder =
    [ 0xED, 0xD3, 0xF5, 0x5C, 0x1A, 0x63, 0x12, 0x58, 0xD6, 0x9C, 0xF7, 0xA2, 0xDE, 0xF9, 0xDE, 0x14 ]
        ++ List.repeat 15 0
        ++ [ 0x10 ]


groupOrderArray : Array.Array Int
groupOrderArray =
    Array.fromList groupOrder


orderAt : Int -> Int
orderAt i =
    Maybe.withDefault 0 (Array.get i groupOrderArray)


lessThanL : List Int -> Bool
lessThanL scalar =
    compare (List.reverse scalar) (List.reverse groupOrder) == LT


{-| A 64-byte hash reduced mod L.
-}
reduce : List Int -> List Int
reduce hash =
    modL (Array.fromList hash)


{-| `h·a + r` as 64 unreduced little-endian digits.
-}
multiplyAdd : List Int -> List Int -> List Int -> Array.Array Int
multiplyAdd h a r =
    List.foldl
        (\( i, hi ) acc ->
            List.foldl
                (\( j, aj ) inner -> Array.set (i + j) (at (i + j) inner + hi * aj) inner)
                acc
                (List.indexedMap Tuple.pair a)
        )
        (Array.fromList (r ++ List.repeat 32 0))
        (List.indexedMap Tuple.pair h)


at : Int -> Array.Array Int -> Int
at i xs =
    Maybe.withDefault 0 (Array.get i xs)


{-| TweetNaCl's `modL`: 64 little-endian digits (each may exceed a byte)
reduced to 32 bytes mod L.
-}
modL : Array.Array Int -> List Int
modL digits =
    let
        fold i x =
            if i < 32 then
                x

            else
                let
                    xi =
                        at i x

                    inner j c xs =
                        if j < i - 12 then
                            let
                                v =
                                    at j xs + c - 16 * xi * orderAt (j - (i - 32))

                                next =
                                    floor (toFloat (v + 128) / 256)
                            in
                            inner (j + 1) next (Array.set j (v - next * 256) xs)

                        else
                            Array.set i 0 (Array.set j (at j xs + c) xs)
                in
                fold (i - 1) (inner (i - 32) 0 x)

        folded =
            fold 63 digits

        top =
            Bitwise.shiftRightBy 4 (at 31 folded)

        subtractTop j c xs =
            if j > 31 then
                ( c, xs )

            else
                let
                    v =
                        at j xs + c - top * orderAt j
                in
                subtractTop (j + 1) (Bitwise.shiftRightBy 8 v) (Array.set j (Bitwise.and v 255) xs)

        ( borrow, subtracted ) =
            subtractTop 0 0 folded

        corrected =
            Array.indexedMap
                (\j v ->
                    if j < 32 then
                        v - borrow * orderAt j

                    else
                        v
                )
                subtracted

        normalize i c xs acc =
            if i > 31 then
                List.reverse acc

            else
                let
                    v =
                        at i xs + c
                in
                normalize (i + 1) (Bitwise.shiftRightBy 8 v) xs (Bitwise.and v 255 :: acc)
    in
    normalize 0 0 corrected []



-- FIELD HELPERS


{-| `z^(p - 2) = 1/z`.
-}
invert : Fe -> Fe
invert z =
    List.foldl
        (\k c ->
            if k /= 2 && k /= 4 then
                mul (square c) z

            else
                square c
        )
        z
        invertSteps


invertSteps : List Int
invertSteps =
    List.reverse (List.range 0 253)


{-| `z^((p - 5) / 8)`.
-}
pow2523 : Fe -> Fe
pow2523 z =
    List.foldl
        (\k c ->
            if k /= 1 then
                mul (square c) z

            else
                square c
        )
        z
        pow2523Steps


pow2523Steps : List Int
pow2523Steps =
    List.reverse (List.range 0 250)


equal : Fe -> Fe -> Bool
equal a b =
    pack a == pack b


isZero : Fe -> Bool
isZero a =
    List.all ((==) 0) (pack a)


parity : Fe -> Int
parity a =
    Bitwise.and (Maybe.withDefault 0 (List.head (pack a))) 1


{-| 32 little-endian bytes to a field element; the top bit is ignored.
-}
unpack : List Int -> Fe
unpack bytes =
    let
        arr =
            Array.fromList bytes

        limb i =
            at (2 * i) arr + 256 * at (2 * i + 1) arr
    in
    { a0 = limb 0, a1 = limb 1, a2 = limb 2, a3 = limb 3, a4 = limb 4, a5 = limb 5, a6 = limb 6, a7 = limb 7, a8 = limb 8, a9 = limb 9, a10 = limb 10, a11 = limb 11, a12 = limb 12, a13 = limb 13, a14 = limb 14, a15 = Bitwise.and (limb 15) 0x7FFF }


{-| The canonical 32-byte little-endian encoding (fully reduced mod p).
-}
pack : Fe -> List Int
pack n =
    let
        t =
            carry (carry (carry n))
    in
    [ t.a0, t.a1, t.a2, t.a3, t.a4, t.a5, t.a6, t.a7, t.a8, t.a9, t.a10, t.a11, t.a12, t.a13, t.a14, t.a15 ]
        |> subtractPrime
        |> subtractPrime
        |> List.concatMap (\l -> [ Bitwise.and l 0xFF, Bitwise.shiftRightBy 8 l ])


{-| Subtracts p from carried limbs unless that goes negative.
-}
subtractPrime : List Int -> List Int
subtractPrime limbs =
    let
        borrowOf m =
            Bitwise.and (Bitwise.shiftRightBy 16 m) 1

        go prev rest acc =
            case rest of
                [ last ] ->
                    let
                        m15 =
                            last - 0x7FFF - borrowOf prev
                    in
                    if borrowOf m15 == 0 then
                        List.reverse (m15 :: Bitwise.and prev 0xFFFF :: acc)

                    else
                        limbs

                next :: more ->
                    go (next - 0xFFFF - borrowOf prev) more (Bitwise.and prev 0xFFFF :: acc)

                [] ->
                    limbs
    in
    case limbs of
        first :: rest ->
            go (first - 0xFFED) rest []

        [] ->
            limbs



-- BYTES


privateBytes : Bytes.Bytes -> Maybe (List Int)
privateBytes bytes =
    if Bytes.width bytes == 32 then
        Just (toList bytes)

    else
        Nothing


{-| A 32-byte public key, or the 33-byte `0x05`-prefixed Signal form.
-}
publicBytes : Bytes.Bytes -> Maybe (List Int)
publicBytes bytes =
    case ( Bytes.width bytes, toList bytes ) of
        ( 32, list ) ->
            Just list

        ( 33, 5 :: list ) ->
            Just list

        _ ->
            Nothing


{-| Clears the low 3 bits and bit 255, sets bit 254.
-}
clamp : List Int -> List Int
clamp scalar =
    case scalar of
        first :: rest ->
            Bitwise.and first 248 :: setLast (\b -> Bitwise.or (Bitwise.and b 127) 64) rest

        [] ->
            scalar


{-| The 256 bits of a little-endian scalar, most significant first.
-}
bits : List Int -> List Int
bits scalar =
    List.concatMap
        (\byte -> List.map (\k -> Bitwise.and (Bitwise.shiftRightBy k byte) 1) [ 7, 6, 5, 4, 3, 2, 1, 0 ])
        (List.reverse scalar)


setLast : (Int -> Int) -> List Int -> List Int
setLast f list =
    case List.reverse list of
        last :: rest ->
            List.reverse (f last :: rest)

        [] ->
            list


toList : Bytes.Bytes -> List Int
toList bytes =
    let
        step ( n, acc ) =
            if n == 0 then
                Decode.succeed (Decode.Done (List.reverse acc))

            else
                Decode.map (\b -> Decode.Loop ( n - 1, b :: acc )) Decode.unsignedInt8
    in
    Decode.decode (Decode.loop ( Bytes.width bytes, [] ) step) bytes
        |> Maybe.withDefault []


bytesOf : List Int -> Encode.Encoder
bytesOf list =
    Encode.sequence (List.map Encode.unsignedInt8 list)


fromList : List Int -> Bytes.Bytes
fromList list =
    Encode.encode (bytesOf list)



-- FIELD ARITHMETIC (unrolled)


{-| A field element mod 2^255 - 19: 16 signed limbs of 16 bits, little endian
(TweetNaCl's `gf`). Limbs are plain `Int`s (JS doubles), so every product
and sum in `mul` stays exact below 2^53.
-}
type alias Fe =
    { a0 : Int
    , a1 : Int
    , a2 : Int
    , a3 : Int
    , a4 : Int
    , a5 : Int
    , a6 : Int
    , a7 : Int
    , a8 : Int
    , a9 : Int
    , a10 : Int
    , a11 : Int
    , a12 : Int
    , a13 : Int
    , a14 : Int
    , a15 : Int
    }


{-| Zero.
-}
zero : Fe
zero =
    { a0 = 0x00, a1 = 0x00, a2 = 0x00, a3 = 0x00, a4 = 0x00, a5 = 0x00, a6 = 0x00, a7 = 0x00, a8 = 0x00, a9 = 0x00, a10 = 0x00, a11 = 0x00, a12 = 0x00, a13 = 0x00, a14 = 0x00, a15 = 0x00 }


{-| One.
-}
one : Fe
one =
    { a0 = 0x01, a1 = 0x00, a2 = 0x00, a3 = 0x00, a4 = 0x00, a5 = 0x00, a6 = 0x00, a7 = 0x00, a8 = 0x00, a9 = 0x00, a10 = 0x00, a11 = 0x00, a12 = 0x00, a13 = 0x00, a14 = 0x00, a15 = 0x00 }


{-| (486662 - 2) / 4, the Montgomery ladder constant.
-}
a24 : Fe
a24 =
    { a0 = 0xDB41, a1 = 0x01, a2 = 0x00, a3 = 0x00, a4 = 0x00, a5 = 0x00, a6 = 0x00, a7 = 0x00, a8 = 0x00, a9 = 0x00, a10 = 0x00, a11 = 0x00, a12 = 0x00, a13 = 0x00, a14 = 0x00, a15 = 0x00 }


{-| The Edwards curve constant d = -121665 / 121666.
-}
edD : Fe
edD =
    { a0 = 0x78A3, a1 = 0x1359, a2 = 0x4DCA, a3 = 0x75EB, a4 = 0xD8AB, a5 = 0x4141, a6 = 0x0A4D, a7 = 0x70, a8 = 0xE898, a9 = 0x7779, a10 = 0x4079, a11 = 0x8CC7, a12 = 0xFE73, a13 = 0x2B6F, a14 = 0x6CEE, a15 = 0x5203 }


{-| 2d.
-}
edD2 : Fe
edD2 =
    { a0 = 0xF159, a1 = 0x26B2, a2 = 0x9B94, a3 = 0xEBD6, a4 = 0xB156, a5 = 0x8283, a6 = 0x149A, a7 = 0xE0, a8 = 0xD130, a9 = 0xEEF3, a10 = 0x80F2, a11 = 0x198E, a12 = 0xFCE7, a13 = 0x56DF, a14 = 0xD9DC, a15 = 0x2406 }


{-| A square root of -1.
-}
sqrtM1 : Fe
sqrtM1 =
    { a0 = 0xA0B0, a1 = 0x4A0E, a2 = 0x1B27, a3 = 0xC4EE, a4 = 0xE478, a5 = 0xAD2F, a6 = 0x1806, a7 = 0x2F43, a8 = 0xD7A7, a9 = 0x3DFB, a10 = 0x99, a11 = 0x2B4D, a12 = 0xDF0B, a13 = 0x4FC1, a14 = 0x2480, a15 = 0x2B83 }


{-| x of the Ed25519 base point.
-}
baseX : Fe
baseX =
    { a0 = 0xD51A, a1 = 0x8F25, a2 = 0x2D60, a3 = 0xC956, a4 = 0xA7B2, a5 = 0x9525, a6 = 0xC760, a7 = 0x692C, a8 = 0xDC5C, a9 = 0xFDD6, a10 = 0xE231, a11 = 0xC0A4, a12 = 0x53FE, a13 = 0xCD6E, a14 = 0x36D3, a15 = 0x2169 }


{-| y of the Ed25519 base point (4/5).
-}
baseY : Fe
baseY =
    { a0 = 0x6658, a1 = 0x6666, a2 = 0x6666, a3 = 0x6666, a4 = 0x6666, a5 = 0x6666, a6 = 0x6666, a7 = 0x6666, a8 = 0x6666, a9 = 0x6666, a10 = 0x6666, a11 = 0x6666, a12 = 0x6666, a13 = 0x6666, a14 = 0x6666, a15 = 0x6666 }


add : Fe -> Fe -> Fe
add a b =
    { a0 = a.a0 + b.a0, a1 = a.a1 + b.a1, a2 = a.a2 + b.a2, a3 = a.a3 + b.a3, a4 = a.a4 + b.a4, a5 = a.a5 + b.a5, a6 = a.a6 + b.a6, a7 = a.a7 + b.a7, a8 = a.a8 + b.a8, a9 = a.a9 + b.a9, a10 = a.a10 + b.a10, a11 = a.a11 + b.a11, a12 = a.a12 + b.a12, a13 = a.a13 + b.a13, a14 = a.a14 + b.a14, a15 = a.a15 + b.a15 }


sub : Fe -> Fe -> Fe
sub a b =
    { a0 = a.a0 - b.a0, a1 = a.a1 - b.a1, a2 = a.a2 - b.a2, a3 = a.a3 - b.a3, a4 = a.a4 - b.a4, a5 = a.a5 - b.a5, a6 = a.a6 - b.a6, a7 = a.a7 - b.a7, a8 = a.a8 - b.a8, a9 = a.a9 - b.a9, a10 = a.a10 - b.a10, a11 = a.a11 - b.a11, a12 = a.a12 - b.a12, a13 = a.a13 - b.a13, a14 = a.a14 - b.a14, a15 = a.a15 - b.a15 }


{-| Propagates carries so every limb is back in [0, 65536), folding the top
carry into limb 0 (2^256 = 38).
-}
carry : Fe -> Fe
carry o =
    let
        v0 =
            o.a0 + 65536

        c0 =
            floor (toFloat v0 / 65536)

        v1 =
            o.a1 + c0 + 65535

        c1 =
            floor (toFloat v1 / 65536)

        v2 =
            o.a2 + c1 + 65535

        c2 =
            floor (toFloat v2 / 65536)

        v3 =
            o.a3 + c2 + 65535

        c3 =
            floor (toFloat v3 / 65536)

        v4 =
            o.a4 + c3 + 65535

        c4 =
            floor (toFloat v4 / 65536)

        v5 =
            o.a5 + c4 + 65535

        c5 =
            floor (toFloat v5 / 65536)

        v6 =
            o.a6 + c5 + 65535

        c6 =
            floor (toFloat v6 / 65536)

        v7 =
            o.a7 + c6 + 65535

        c7 =
            floor (toFloat v7 / 65536)

        v8 =
            o.a8 + c7 + 65535

        c8 =
            floor (toFloat v8 / 65536)

        v9 =
            o.a9 + c8 + 65535

        c9 =
            floor (toFloat v9 / 65536)

        v10 =
            o.a10 + c9 + 65535

        c10 =
            floor (toFloat v10 / 65536)

        v11 =
            o.a11 + c10 + 65535

        c11 =
            floor (toFloat v11 / 65536)

        v12 =
            o.a12 + c11 + 65535

        c12 =
            floor (toFloat v12 / 65536)

        v13 =
            o.a13 + c12 + 65535

        c13 =
            floor (toFloat v13 / 65536)

        v14 =
            o.a14 + c13 + 65535

        c14 =
            floor (toFloat v14 / 65536)

        v15 =
            o.a15 + c14 + 65535

        c15 =
            floor (toFloat v15 / 65536)
    in
    { a0 = v0 - c0 * 65536 + 38 * (c15 - 1), a1 = v1 - c1 * 65536, a2 = v2 - c2 * 65536, a3 = v3 - c3 * 65536, a4 = v4 - c4 * 65536, a5 = v5 - c5 * 65536, a6 = v6 - c6 * 65536, a7 = v7 - c7 * 65536, a8 = v8 - c8 * 65536, a9 = v9 - c9 * 65536, a10 = v10 - c10 * 65536, a11 = v11 - c11 * 65536, a12 = v12 - c12 * 65536, a13 = v13 - c13 * 65536, a14 = v14 - c14 * 65536, a15 = v15 - c15 * 65536 }


mul : Fe -> Fe -> Fe
mul a b =
    let
        t0 =
            a.a0 * b.a0

        t1 =
            a.a0
                * b.a1
                + a.a1
                * b.a0

        t2 =
            a.a0
                * b.a2
                + a.a1
                * b.a1
                + a.a2
                * b.a0

        t3 =
            a.a0
                * b.a3
                + a.a1
                * b.a2
                + a.a2
                * b.a1
                + a.a3
                * b.a0

        t4 =
            a.a0
                * b.a4
                + a.a1
                * b.a3
                + a.a2
                * b.a2
                + a.a3
                * b.a1
                + a.a4
                * b.a0

        t5 =
            a.a0
                * b.a5
                + a.a1
                * b.a4
                + a.a2
                * b.a3
                + a.a3
                * b.a2
                + a.a4
                * b.a1
                + a.a5
                * b.a0

        t6 =
            a.a0
                * b.a6
                + a.a1
                * b.a5
                + a.a2
                * b.a4
                + a.a3
                * b.a3
                + a.a4
                * b.a2
                + a.a5
                * b.a1
                + a.a6
                * b.a0

        t7 =
            a.a0
                * b.a7
                + a.a1
                * b.a6
                + a.a2
                * b.a5
                + a.a3
                * b.a4
                + a.a4
                * b.a3
                + a.a5
                * b.a2
                + a.a6
                * b.a1
                + a.a7
                * b.a0

        t8 =
            a.a0
                * b.a8
                + a.a1
                * b.a7
                + a.a2
                * b.a6
                + a.a3
                * b.a5
                + a.a4
                * b.a4
                + a.a5
                * b.a3
                + a.a6
                * b.a2
                + a.a7
                * b.a1
                + a.a8
                * b.a0

        t9 =
            a.a0
                * b.a9
                + a.a1
                * b.a8
                + a.a2
                * b.a7
                + a.a3
                * b.a6
                + a.a4
                * b.a5
                + a.a5
                * b.a4
                + a.a6
                * b.a3
                + a.a7
                * b.a2
                + a.a8
                * b.a1
                + a.a9
                * b.a0

        t10 =
            a.a0
                * b.a10
                + a.a1
                * b.a9
                + a.a2
                * b.a8
                + a.a3
                * b.a7
                + a.a4
                * b.a6
                + a.a5
                * b.a5
                + a.a6
                * b.a4
                + a.a7
                * b.a3
                + a.a8
                * b.a2
                + a.a9
                * b.a1
                + a.a10
                * b.a0

        t11 =
            a.a0
                * b.a11
                + a.a1
                * b.a10
                + a.a2
                * b.a9
                + a.a3
                * b.a8
                + a.a4
                * b.a7
                + a.a5
                * b.a6
                + a.a6
                * b.a5
                + a.a7
                * b.a4
                + a.a8
                * b.a3
                + a.a9
                * b.a2
                + a.a10
                * b.a1
                + a.a11
                * b.a0

        t12 =
            a.a0
                * b.a12
                + a.a1
                * b.a11
                + a.a2
                * b.a10
                + a.a3
                * b.a9
                + a.a4
                * b.a8
                + a.a5
                * b.a7
                + a.a6
                * b.a6
                + a.a7
                * b.a5
                + a.a8
                * b.a4
                + a.a9
                * b.a3
                + a.a10
                * b.a2
                + a.a11
                * b.a1
                + a.a12
                * b.a0

        t13 =
            a.a0
                * b.a13
                + a.a1
                * b.a12
                + a.a2
                * b.a11
                + a.a3
                * b.a10
                + a.a4
                * b.a9
                + a.a5
                * b.a8
                + a.a6
                * b.a7
                + a.a7
                * b.a6
                + a.a8
                * b.a5
                + a.a9
                * b.a4
                + a.a10
                * b.a3
                + a.a11
                * b.a2
                + a.a12
                * b.a1
                + a.a13
                * b.a0

        t14 =
            a.a0
                * b.a14
                + a.a1
                * b.a13
                + a.a2
                * b.a12
                + a.a3
                * b.a11
                + a.a4
                * b.a10
                + a.a5
                * b.a9
                + a.a6
                * b.a8
                + a.a7
                * b.a7
                + a.a8
                * b.a6
                + a.a9
                * b.a5
                + a.a10
                * b.a4
                + a.a11
                * b.a3
                + a.a12
                * b.a2
                + a.a13
                * b.a1
                + a.a14
                * b.a0

        t15 =
            a.a0
                * b.a15
                + a.a1
                * b.a14
                + a.a2
                * b.a13
                + a.a3
                * b.a12
                + a.a4
                * b.a11
                + a.a5
                * b.a10
                + a.a6
                * b.a9
                + a.a7
                * b.a8
                + a.a8
                * b.a7
                + a.a9
                * b.a6
                + a.a10
                * b.a5
                + a.a11
                * b.a4
                + a.a12
                * b.a3
                + a.a13
                * b.a2
                + a.a14
                * b.a1
                + a.a15
                * b.a0

        t16 =
            a.a1
                * b.a15
                + a.a2
                * b.a14
                + a.a3
                * b.a13
                + a.a4
                * b.a12
                + a.a5
                * b.a11
                + a.a6
                * b.a10
                + a.a7
                * b.a9
                + a.a8
                * b.a8
                + a.a9
                * b.a7
                + a.a10
                * b.a6
                + a.a11
                * b.a5
                + a.a12
                * b.a4
                + a.a13
                * b.a3
                + a.a14
                * b.a2
                + a.a15
                * b.a1

        t17 =
            a.a2
                * b.a15
                + a.a3
                * b.a14
                + a.a4
                * b.a13
                + a.a5
                * b.a12
                + a.a6
                * b.a11
                + a.a7
                * b.a10
                + a.a8
                * b.a9
                + a.a9
                * b.a8
                + a.a10
                * b.a7
                + a.a11
                * b.a6
                + a.a12
                * b.a5
                + a.a13
                * b.a4
                + a.a14
                * b.a3
                + a.a15
                * b.a2

        t18 =
            a.a3
                * b.a15
                + a.a4
                * b.a14
                + a.a5
                * b.a13
                + a.a6
                * b.a12
                + a.a7
                * b.a11
                + a.a8
                * b.a10
                + a.a9
                * b.a9
                + a.a10
                * b.a8
                + a.a11
                * b.a7
                + a.a12
                * b.a6
                + a.a13
                * b.a5
                + a.a14
                * b.a4
                + a.a15
                * b.a3

        t19 =
            a.a4
                * b.a15
                + a.a5
                * b.a14
                + a.a6
                * b.a13
                + a.a7
                * b.a12
                + a.a8
                * b.a11
                + a.a9
                * b.a10
                + a.a10
                * b.a9
                + a.a11
                * b.a8
                + a.a12
                * b.a7
                + a.a13
                * b.a6
                + a.a14
                * b.a5
                + a.a15
                * b.a4

        t20 =
            a.a5
                * b.a15
                + a.a6
                * b.a14
                + a.a7
                * b.a13
                + a.a8
                * b.a12
                + a.a9
                * b.a11
                + a.a10
                * b.a10
                + a.a11
                * b.a9
                + a.a12
                * b.a8
                + a.a13
                * b.a7
                + a.a14
                * b.a6
                + a.a15
                * b.a5

        t21 =
            a.a6
                * b.a15
                + a.a7
                * b.a14
                + a.a8
                * b.a13
                + a.a9
                * b.a12
                + a.a10
                * b.a11
                + a.a11
                * b.a10
                + a.a12
                * b.a9
                + a.a13
                * b.a8
                + a.a14
                * b.a7
                + a.a15
                * b.a6

        t22 =
            a.a7
                * b.a15
                + a.a8
                * b.a14
                + a.a9
                * b.a13
                + a.a10
                * b.a12
                + a.a11
                * b.a11
                + a.a12
                * b.a10
                + a.a13
                * b.a9
                + a.a14
                * b.a8
                + a.a15
                * b.a7

        t23 =
            a.a8
                * b.a15
                + a.a9
                * b.a14
                + a.a10
                * b.a13
                + a.a11
                * b.a12
                + a.a12
                * b.a11
                + a.a13
                * b.a10
                + a.a14
                * b.a9
                + a.a15
                * b.a8

        t24 =
            a.a9
                * b.a15
                + a.a10
                * b.a14
                + a.a11
                * b.a13
                + a.a12
                * b.a12
                + a.a13
                * b.a11
                + a.a14
                * b.a10
                + a.a15
                * b.a9

        t25 =
            a.a10
                * b.a15
                + a.a11
                * b.a14
                + a.a12
                * b.a13
                + a.a13
                * b.a12
                + a.a14
                * b.a11
                + a.a15
                * b.a10

        t26 =
            a.a11
                * b.a15
                + a.a12
                * b.a14
                + a.a13
                * b.a13
                + a.a14
                * b.a12
                + a.a15
                * b.a11

        t27 =
            a.a12
                * b.a15
                + a.a13
                * b.a14
                + a.a14
                * b.a13
                + a.a15
                * b.a12

        t28 =
            a.a13
                * b.a15
                + a.a14
                * b.a14
                + a.a15
                * b.a13

        t29 =
            a.a14
                * b.a15
                + a.a15
                * b.a14

        t30 =
            a.a15 * b.a15
    in
    carry (carry { a0 = t0 + 38 * t16, a1 = t1 + 38 * t17, a2 = t2 + 38 * t18, a3 = t3 + 38 * t19, a4 = t4 + 38 * t20, a5 = t5 + 38 * t21, a6 = t6 + 38 * t22, a7 = t7 + 38 * t23, a8 = t8 + 38 * t24, a9 = t9 + 38 * t25, a10 = t10 + 38 * t26, a11 = t11 + 38 * t27, a12 = t12 + 38 * t28, a13 = t13 + 38 * t29, a14 = t14 + 38 * t30, a15 = t15 })


square : Fe -> Fe
square a =
    let
        t0 =
            a.a0 * a.a0

        t1 =
            2 * a.a0 * a.a1

        t2 =
            2
                * a.a0
                * a.a2
                + a.a1
                * a.a1

        t3 =
            2
                * a.a0
                * a.a3
                + 2
                * a.a1
                * a.a2

        t4 =
            2
                * a.a0
                * a.a4
                + 2
                * a.a1
                * a.a3
                + a.a2
                * a.a2

        t5 =
            2
                * a.a0
                * a.a5
                + 2
                * a.a1
                * a.a4
                + 2
                * a.a2
                * a.a3

        t6 =
            2
                * a.a0
                * a.a6
                + 2
                * a.a1
                * a.a5
                + 2
                * a.a2
                * a.a4
                + a.a3
                * a.a3

        t7 =
            2
                * a.a0
                * a.a7
                + 2
                * a.a1
                * a.a6
                + 2
                * a.a2
                * a.a5
                + 2
                * a.a3
                * a.a4

        t8 =
            2
                * a.a0
                * a.a8
                + 2
                * a.a1
                * a.a7
                + 2
                * a.a2
                * a.a6
                + 2
                * a.a3
                * a.a5
                + a.a4
                * a.a4

        t9 =
            2
                * a.a0
                * a.a9
                + 2
                * a.a1
                * a.a8
                + 2
                * a.a2
                * a.a7
                + 2
                * a.a3
                * a.a6
                + 2
                * a.a4
                * a.a5

        t10 =
            2
                * a.a0
                * a.a10
                + 2
                * a.a1
                * a.a9
                + 2
                * a.a2
                * a.a8
                + 2
                * a.a3
                * a.a7
                + 2
                * a.a4
                * a.a6
                + a.a5
                * a.a5

        t11 =
            2
                * a.a0
                * a.a11
                + 2
                * a.a1
                * a.a10
                + 2
                * a.a2
                * a.a9
                + 2
                * a.a3
                * a.a8
                + 2
                * a.a4
                * a.a7
                + 2
                * a.a5
                * a.a6

        t12 =
            2
                * a.a0
                * a.a12
                + 2
                * a.a1
                * a.a11
                + 2
                * a.a2
                * a.a10
                + 2
                * a.a3
                * a.a9
                + 2
                * a.a4
                * a.a8
                + 2
                * a.a5
                * a.a7
                + a.a6
                * a.a6

        t13 =
            2
                * a.a0
                * a.a13
                + 2
                * a.a1
                * a.a12
                + 2
                * a.a2
                * a.a11
                + 2
                * a.a3
                * a.a10
                + 2
                * a.a4
                * a.a9
                + 2
                * a.a5
                * a.a8
                + 2
                * a.a6
                * a.a7

        t14 =
            2
                * a.a0
                * a.a14
                + 2
                * a.a1
                * a.a13
                + 2
                * a.a2
                * a.a12
                + 2
                * a.a3
                * a.a11
                + 2
                * a.a4
                * a.a10
                + 2
                * a.a5
                * a.a9
                + 2
                * a.a6
                * a.a8
                + a.a7
                * a.a7

        t15 =
            2
                * a.a0
                * a.a15
                + 2
                * a.a1
                * a.a14
                + 2
                * a.a2
                * a.a13
                + 2
                * a.a3
                * a.a12
                + 2
                * a.a4
                * a.a11
                + 2
                * a.a5
                * a.a10
                + 2
                * a.a6
                * a.a9
                + 2
                * a.a7
                * a.a8

        t16 =
            2
                * a.a1
                * a.a15
                + 2
                * a.a2
                * a.a14
                + 2
                * a.a3
                * a.a13
                + 2
                * a.a4
                * a.a12
                + 2
                * a.a5
                * a.a11
                + 2
                * a.a6
                * a.a10
                + 2
                * a.a7
                * a.a9
                + a.a8
                * a.a8

        t17 =
            2
                * a.a2
                * a.a15
                + 2
                * a.a3
                * a.a14
                + 2
                * a.a4
                * a.a13
                + 2
                * a.a5
                * a.a12
                + 2
                * a.a6
                * a.a11
                + 2
                * a.a7
                * a.a10
                + 2
                * a.a8
                * a.a9

        t18 =
            2
                * a.a3
                * a.a15
                + 2
                * a.a4
                * a.a14
                + 2
                * a.a5
                * a.a13
                + 2
                * a.a6
                * a.a12
                + 2
                * a.a7
                * a.a11
                + 2
                * a.a8
                * a.a10
                + a.a9
                * a.a9

        t19 =
            2
                * a.a4
                * a.a15
                + 2
                * a.a5
                * a.a14
                + 2
                * a.a6
                * a.a13
                + 2
                * a.a7
                * a.a12
                + 2
                * a.a8
                * a.a11
                + 2
                * a.a9
                * a.a10

        t20 =
            2
                * a.a5
                * a.a15
                + 2
                * a.a6
                * a.a14
                + 2
                * a.a7
                * a.a13
                + 2
                * a.a8
                * a.a12
                + 2
                * a.a9
                * a.a11
                + a.a10
                * a.a10

        t21 =
            2
                * a.a6
                * a.a15
                + 2
                * a.a7
                * a.a14
                + 2
                * a.a8
                * a.a13
                + 2
                * a.a9
                * a.a12
                + 2
                * a.a10
                * a.a11

        t22 =
            2
                * a.a7
                * a.a15
                + 2
                * a.a8
                * a.a14
                + 2
                * a.a9
                * a.a13
                + 2
                * a.a10
                * a.a12
                + a.a11
                * a.a11

        t23 =
            2
                * a.a8
                * a.a15
                + 2
                * a.a9
                * a.a14
                + 2
                * a.a10
                * a.a13
                + 2
                * a.a11
                * a.a12

        t24 =
            2
                * a.a9
                * a.a15
                + 2
                * a.a10
                * a.a14
                + 2
                * a.a11
                * a.a13
                + a.a12
                * a.a12

        t25 =
            2
                * a.a10
                * a.a15
                + 2
                * a.a11
                * a.a14
                + 2
                * a.a12
                * a.a13

        t26 =
            2
                * a.a11
                * a.a15
                + 2
                * a.a12
                * a.a14
                + a.a13
                * a.a13

        t27 =
            2
                * a.a12
                * a.a15
                + 2
                * a.a13
                * a.a14

        t28 =
            2
                * a.a13
                * a.a15
                + a.a14
                * a.a14

        t29 =
            2 * a.a14 * a.a15

        t30 =
            a.a15 * a.a15
    in
    carry (carry { a0 = t0 + 38 * t16, a1 = t1 + 38 * t17, a2 = t2 + 38 * t18, a3 = t3 + 38 * t19, a4 = t4 + 38 * t20, a5 = t5 + 38 * t21, a6 = t6 + 38 * t22, a7 = t7 + 38 * t23, a8 = t8 + 38 * t24, a9 = t9 + 38 * t25, a10 = t10 + 38 * t26, a11 = t11 + 38 * t27, a12 = t12 + 38 * t28, a13 = t13 + 38 * t29, a14 = t14 + 38 * t30, a15 = t15 })
