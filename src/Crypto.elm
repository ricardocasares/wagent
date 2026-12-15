module Crypto exposing (aesCbcDecrypt, aesCbcEncrypt, aesCtr, aesGcmDecrypt, aesGcmEncrypt, hkdf, hmacSha256, hmacSha512, pbkdf2Sha256, sha256)

{-| The symmetric primitives of the WhatsApp protocol, in pure Elm: SHA-256,
HMAC-SHA256, HMAC-SHA512, HKDF-SHA256, PBKDF2-HMAC-SHA256 and AES (128, 192 or
256-bit keys) in GCM, CBC and
CTR modes.

AES is bitsliced like BearSSL's `aes_ct`: two blocks at a time, with bitwise
operations only. Table lookups are slow in Elm, and this also avoids indexing
memory with secret bytes. GHASH multiplies with masks. Nothing guarantees
constant time in JavaScript, though.

-}

import Bitwise
import Bytes
import Bytes.Decode as Decode
import Bytes.Encode as Encode
import SHA256
import SHA512



-- HASHES


sha256 : Bytes.Bytes -> Bytes.Bytes
sha256 data =
    SHA256.toBytes (SHA256.fromBytes data)


{-| HMAC-SHA256 of some data (the second argument) under a key.
-}
hmacSha256 : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
hmacSha256 key data =
    let
        short =
            if Bytes.width key > 64 then
                sha256 key

            else
                key

        keyWords =
            concat [ Encode.bytes short, zeros (64 - Bytes.width short) ]
                |> decodeOr [] (words Bytes.BE 16)

        padded mask =
            Encode.sequence (List.map (\w -> Encode.unsignedInt32 Bytes.BE (Bitwise.xor mask w)) keyWords)
    in
    sha256 (concat [ padded 0x5C5C5C5C, Encode.bytes (sha256 (concat [ padded 0x36363636, Encode.bytes data ])) ])


{-| HMAC-SHA512 of some data (the second argument) under a key.
-}
hmacSha512 : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
hmacSha512 key data =
    let
        hash bytes =
            SHA512.toBytes (SHA512.fromBytes bytes)

        short =
            if Bytes.width key > 128 then
                hash key

            else
                key

        keyWords =
            concat [ Encode.bytes short, zeros (128 - Bytes.width short) ]
                |> decodeOr [] (words Bytes.BE 32)

        padded mask =
            Encode.sequence (List.map (\w -> Encode.unsignedInt32 Bytes.BE (Bitwise.xor mask w)) keyWords)
    in
    hash (concat [ padded 0x5C5C5C5C, Encode.bytes (hash (concat [ padded 0x36363636, Encode.bytes data ])) ])


{-| HKDF-SHA256 (RFC 5869) of some input key material. An empty salt is the
RFC's default salt. `length` is clamped to the 0 to 8160 bytes HKDF allows.
-}
hkdf : { salt : Bytes.Bytes, info : Bytes.Bytes, length : Int } -> Bytes.Bytes -> Bytes.Bytes
hkdf { salt, info, length } ikm =
    let
        prk =
            hmacSha256 salt ikm

        n =
            clamp 0 (255 * 32) length

        okm i previous acc =
            if (i - 1) * 32 >= n then
                acc

            else
                let
                    t =
                        hmacSha256 prk (concat [ Encode.bytes previous, Encode.bytes info, Encode.unsignedInt8 i ])
                in
                okm (i + 1) t (Encode.bytes t :: acc)
    in
    take n (concat (List.reverse (okm 1 (concat []) [])))


{-| PBKDF2-HMAC-SHA256 (RFC 8018) of a password. The HMAC key schedule is
worked out once, so each iteration costs two SHA-256 compressions on words.
-}
pbkdf2Sha256 : { salt : Bytes.Bytes, iterations : Int, length : Int } -> Bytes.Bytes -> Bytes.Bytes
pbkdf2Sha256 { salt, iterations, length } password =
    let
        short =
            if Bytes.width password > 64 then
                sha256 password

            else
                password

        keyWords =
            concat [ Encode.bytes short, zeros (64 - Bytes.width short) ]
                |> decodeOr [] (words Bytes.BE 16)

        inner =
            compress sha256Initial (List.map (Bitwise.xor 0x36363636) keyWords)

        outer =
            compress sha256Initial (List.map (Bitwise.xor 0x5C5C5C5C) keyWords)

        -- HMAC of a 32-byte message: one block after each pad block.
        mac u =
            digest (compress outer (digest (compress inner (u ++ shortPadding)) ++ shortPadding))

        iterate n u t =
            if n <= 0 then
                t

            else
                let
                    next =
                        mac u
                in
                iterate (n - 1) next (List.map2 Bitwise.xor t next)

        derived i =
            let
                first =
                    hmacSha256 password (concat [ Encode.bytes salt, Encode.unsignedInt32 Bytes.BE i ])
                        |> decodeOr [] (words Bytes.BE 8)
            in
            Encode.sequence (List.map (Encode.unsignedInt32 Bytes.BE) (iterate (iterations - 1) first first))
    in
    take length (concat (List.map derived (List.range 1 ((max 0 length + 31) // 32))))


type alias Sha256 =
    { a : Int, b : Int, c : Int, d : Int, e : Int, f : Int, g : Int, h : Int }


sha256Initial : Sha256
sha256Initial =
    Sha256 0x6A09E667 0xBB67AE85 0x3C6EF372 0xA54FF53A 0x510E527F 0x9B05688C 0x1F83D9AB 0x5BE0CD19


{-| The padding after 32 bytes of message that follow one 64-byte block.
-}
shortPadding : List Int
shortPadding =
    [ 0x80000000, 0, 0, 0, 0, 0, 0, 768 ]


digest : Sha256 -> List Int
digest s =
    [ s.a, s.b, s.c, s.d, s.e, s.f, s.g, s.h ]


{-| The SHA-256 compression function on a block of 16 big-endian words.
-}
compress : Sha256 -> List Int -> Sha256
compress state message =
    let
        s =
            shaRounds sha256Constants (schedule 48 (List.reverse message)) state
    in
    { a = Bitwise.shiftRightZfBy 0 (state.a + s.a)
    , b = Bitwise.shiftRightZfBy 0 (state.b + s.b)
    , c = Bitwise.shiftRightZfBy 0 (state.c + s.c)
    , d = Bitwise.shiftRightZfBy 0 (state.d + s.d)
    , e = Bitwise.shiftRightZfBy 0 (state.e + s.e)
    , f = Bitwise.shiftRightZfBy 0 (state.f + s.f)
    , g = Bitwise.shiftRightZfBy 0 (state.g + s.g)
    , h = Bitwise.shiftRightZfBy 0 (state.h + s.h)
    }


{-| Extends the message schedule, kept newest first, by `n` words, and returns
it oldest first.
-}
schedule : Int -> List Int -> List Int
schedule n w =
    case w of
        _ :: w2 :: _ :: _ :: _ :: _ :: w7 :: _ :: _ :: _ :: _ :: _ :: _ :: _ :: w15 :: w16 :: _ ->
            if n <= 0 then
                List.reverse w

            else
                schedule (n - 1) (Bitwise.shiftRightZfBy 0 (smallSigma1 w2 + w7 + smallSigma0 w15 + w16) :: w)

        _ ->
            List.reverse w


shaRounds : List Int -> List Int -> Sha256 -> Sha256
shaRounds ks ws s =
    case ks of
        k :: moreK ->
            case ws of
                w :: moreW ->
                    let
                        t1 =
                            s.h + bigSigma1 s.e + Bitwise.xor s.g (Bitwise.and s.e (Bitwise.xor s.f s.g)) + k + w

                        t2 =
                            bigSigma0 s.a + Bitwise.or (Bitwise.and s.a s.b) (Bitwise.and s.c (Bitwise.or s.a s.b))
                    in
                    shaRounds moreK moreW { a = Bitwise.shiftRightZfBy 0 (t1 + t2), b = s.a, c = s.b, d = s.c, e = Bitwise.shiftRightZfBy 0 (s.d + t1), f = s.e, g = s.f, h = s.g }

                [] ->
                    s

        [] ->
            s


rotr : Int -> Int -> Int
rotr n x =
    Bitwise.or (Bitwise.shiftRightZfBy n x) (Bitwise.shiftLeftBy (32 - n) x)


bigSigma0 : Int -> Int
bigSigma0 x =
    Bitwise.xor (Bitwise.xor (rotr 2 x) (rotr 13 x)) (rotr 22 x)


bigSigma1 : Int -> Int
bigSigma1 x =
    Bitwise.xor (Bitwise.xor (rotr 6 x) (rotr 11 x)) (rotr 25 x)


smallSigma0 : Int -> Int
smallSigma0 x =
    Bitwise.xor (Bitwise.xor (rotr 7 x) (rotr 18 x)) (Bitwise.shiftRightZfBy 3 x)


smallSigma1 : Int -> Int
smallSigma1 x =
    Bitwise.xor (Bitwise.xor (rotr 17 x) (rotr 19 x)) (Bitwise.shiftRightZfBy 10 x)


sha256Constants : List Int
sha256Constants =
    [ 0x428A2F98
    , 0x71374491
    , 0xB5C0FBCF
    , 0xE9B5DBA5
    , 0x3956C25B
    , 0x59F111F1
    , 0x923F82A4
    , 0xAB1C5ED5
    , 0xD807AA98
    , 0x12835B01
    , 0x243185BE
    , 0x550C7DC3
    , 0x72BE5D74
    , 0x80DEB1FE
    , 0x9BDC06A7
    , 0xC19BF174
    , 0xE49B69C1
    , 0xEFBE4786
    , 0x0FC19DC6
    , 0x240CA1CC
    , 0x2DE92C6F
    , 0x4A7484AA
    , 0x5CB0A9DC
    , 0x76F988DA
    , 0x983E5152
    , 0xA831C66D
    , 0xB00327C8
    , 0xBF597FC7
    , 0xC6E00BF3
    , 0xD5A79147
    , 0x06CA6351
    , 0x14292967
    , 0x27B70A85
    , 0x2E1B2138
    , 0x4D2C6DFC
    , 0x53380D13
    , 0x650A7354
    , 0x766A0ABB
    , 0x81C2C92E
    , 0x92722C85
    , 0xA2BFE8A1
    , 0xA81A664B
    , 0xC24B8B70
    , 0xC76C51A3
    , 0xD192E819
    , 0xD6990624
    , 0xF40E3585
    , 0x106AA070
    , 0x19A4C116
    , 0x1E376C08
    , 0x2748774C
    , 0x34B0BCB5
    , 0x391C0CB3
    , 0x4ED8AA4A
    , 0x5B9CCA4F
    , 0x682E6FF3
    , 0x748F82EE
    , 0x78A5636F
    , 0x84C87814
    , 0x8CC70208
    , 0x90BEFFFA
    , 0xA4506CEB
    , 0xBEF9A3F7
    , 0xC67178F2
    ]



-- AES MODES
--
-- AES works on blocks of little-endian words. GCM counters and GHASH use
-- big-endian words.


{-| AES-GCM with a 12-byte IV. Returns the ciphertext followed by the 16-byte
tag.
-}
aesGcmEncrypt : { key : Bytes.Bytes, iv : Bytes.Bytes, aad : Bytes.Bytes } -> Bytes.Bytes -> Maybe Bytes.Bytes
aesGcmEncrypt { key, iv, aad } plaintext =
    Maybe.map2
        (\rounds j0 ->
            let
                ciphertext =
                    ctr increment32 rounds (increment32 j0) plaintext
            in
            concat [ Encode.bytes ciphertext, encodeBlock Bytes.BE (tag rounds j0 aad ciphertext) ]
        )
        (expand key)
        (nonce iv)


{-| AES-GCM decryption of a ciphertext followed by its 16-byte tag. `Nothing`
when the tag doesn't match.
-}
aesGcmDecrypt : { key : Bytes.Bytes, iv : Bytes.Bytes, aad : Bytes.Bytes } -> Bytes.Bytes -> Maybe Bytes.Bytes
aesGcmDecrypt { key, iv, aad } data =
    let
        n =
            Bytes.width data - 16
    in
    case ( expand key, nonce iv, Decode.decode (Decode.map2 Tuple.pair (Decode.bytes (max 0 n)) (blockDecoder Bytes.BE)) data ) of
        ( Just rounds, Just j0, Just ( ciphertext, received ) ) ->
            if n >= 0 && same (tag rounds j0 aad ciphertext) received then
                Just (ctr increment32 rounds (increment32 j0) ciphertext)

            else
                Nothing

        _ ->
            Nothing


{-| AES-CBC with PKCS#7 padding and a 16-byte IV.
-}
aesCbcEncrypt : { key : Bytes.Bytes, iv : Bytes.Bytes } -> Bytes.Bytes -> Maybe Bytes.Bytes
aesCbcEncrypt { key, iv } plaintext =
    Maybe.map2
        (\rounds start ->
            plaintext
                |> blocks Bytes.LE
                    pkcs7
                    (\b s ->
                        let
                            ( c, _ ) =
                                encrypt rounds (xorBlock b s.previous) zero
                        in
                        { previous = c, out = push c s.out }
                    )
                    { previous = start, out = empty }
                |> .out
                |> finish
        )
        (expand key)
        (block Bytes.LE iv)


{-| AES-CBC decryption. `Nothing` when the ciphertext isn't a positive multiple
of 16 bytes or its PKCS#7 padding is invalid.
-}
aesCbcDecrypt : { key : Bytes.Bytes, iv : Bytes.Bytes } -> Bytes.Bytes -> Maybe Bytes.Bytes
aesCbcDecrypt { key, iv } ciphertext =
    let
        width =
            Bytes.width ciphertext
    in
    case ( expand key, block Bytes.LE iv ) of
        ( Just rounds, Just start ) ->
            if width == 0 || modBy 16 width /= 0 then
                Nothing

            else
                let
                    -- Blocks are decrypted in pairs: the first of a pair waits in `held`.
                    pairs =
                        ciphertext
                            |> blocks Bytes.LE
                                zeroPad
                                (\c s ->
                                    case s.held of
                                        Nothing ->
                                            { s | held = Just c }

                                        Just h ->
                                            let
                                                ( p1, p2 ) =
                                                    decrypt rounds h c

                                                p =
                                                    xorBlock p2 h
                                            in
                                            { previous = c, held = Nothing, last = p, out = push p (push (xorBlock p1 s.previous) s.out) }
                                )
                                { previous = start, held = Nothing, last = zero, out = empty }

                    result =
                        case pairs.held of
                            Just h ->
                                let
                                    p =
                                        xorBlock (Tuple.first (decrypt rounds h zero)) pairs.previous
                                in
                                { last = p, out = push p pairs.out }

                            Nothing ->
                                { last = pairs.last, out = pairs.out }

                    pad =
                        Bitwise.shiftRightZfBy 24 result.last.d
                in
                if pad >= 1 && pad <= 16 && List.all ((==) pad) (List.drop (16 - pad) (blockBytes result.last)) then
                    Just (take (width - pad) (finish result.out))

                else
                    Nothing

        _ ->
            Nothing


{-| AES-CTR with a 16-byte initial counter block, incremented as a big-endian
128-bit integer. Encryption and decryption are the same.
-}
aesCtr : { key : Bytes.Bytes, iv : Bytes.Bytes } -> Bytes.Bytes -> Maybe Bytes.Bytes
aesCtr { key, iv } data =
    Maybe.map2 (\rounds counter -> ctr increment128 rounds counter data) (expand key) (block Bytes.BE iv)


{-| CTR mode from a big-endian counter. Keystream blocks are made in pairs: the
second of a pair waits in `pending`.
-}
ctr : (Block -> Block) -> Rounds -> Block -> Bytes.Bytes -> Bytes.Bytes
ctr next rounds counter data =
    data
        |> blocks Bytes.LE
            zeroPad
            (\b s ->
                case s.pending of
                    Just k ->
                        { counter = s.counter, pending = Nothing, out = push (xorBlock b k) s.out }

                    Nothing ->
                        let
                            second =
                                next s.counter

                            ( k1, k2 ) =
                                encrypt rounds (swapBlock s.counter) (swapBlock second)
                        in
                        { counter = next second, pending = Just k2, out = push (xorBlock b k1) s.out }
            )
            { counter = counter, pending = Nothing, out = empty }
        |> .out
        |> finish
        |> take (Bytes.width data)


nonce : Bytes.Bytes -> Maybe Block
nonce iv =
    if Bytes.width iv == 12 then
        Decode.decode (Decode.map3 (\a b c -> Block a b c 1) u32 u32 u32) iv

    else
        Nothing


increment32 : Block -> Block
increment32 c =
    { c | d = Bitwise.shiftRightZfBy 0 (c.d + 1) }


increment128 : Block -> Block
increment128 c =
    let
        d =
            Bitwise.shiftRightZfBy 0 (c.d + 1)

        cc =
            Bitwise.shiftRightZfBy 0 (c.c + 1)

        b =
            Bitwise.shiftRightZfBy 0 (c.b + 1)
    in
    if d /= 0 then
        { c | d = d }

    else if cc /= 0 then
        { c | c = cc, d = 0 }

    else if b /= 0 then
        { c | b = b, c = 0, d = 0 }

    else
        Block (Bitwise.shiftRightZfBy 0 (c.a + 1)) 0 0 0



-- GHASH


tag : Rounds -> Block -> Bytes.Bytes -> Bytes.Bytes -> Block
tag rounds j0 aad ciphertext =
    let
        ( h, mask ) =
            encrypt rounds zero (swapBlock j0)

        key =
            powers (swapBlock h)

        absorb =
            blocks Bytes.BE zeroPad (\b y -> multiply key (xorBlock b y))

        lengths =
            { a = Bytes.width aad // 0x20000000
            , b = modBy 0x0000000100000000 (Bytes.width aad * 8)
            , c = Bytes.width ciphertext // 0x20000000
            , d = modBy 0x0000000100000000 (Bytes.width ciphertext * 8)
            }
    in
    xorBlock (swapBlock mask) (multiply key (xorBlock lengths (absorb (absorb zero aad) ciphertext)))


{-| H times x^i for i from 0 to 127, grouped by the word of the other factor
whose bits select them.
-}
type alias Powers =
    { a : List Block, b : List Block, c : List Block, d : List Block }


powers : Block -> Powers
powers h =
    let
        go n v acc =
            if n == 0 then
                ( List.reverse acc, v )

            else
                go (n - 1) (half v) (v :: acc)

        ( a, ha ) =
            go 32 h []

        ( b, hb ) =
            go 32 ha []

        ( c, hc ) =
            go 32 hb []

        ( d, _ ) =
            go 32 hc []
    in
    { a = a, b = b, c = c, d = d }


{-| Multiplication by x in GCM's bit-reflected GF(2^128).
-}
half : Block -> Block
half v =
    { a = Bitwise.xor (Bitwise.shiftRightZfBy 1 v.a) (Bitwise.and 0xE1000000 (negate (Bitwise.and 1 v.d)))
    , b = Bitwise.or (Bitwise.shiftLeftBy 31 v.a) (Bitwise.shiftRightZfBy 1 v.b)
    , c = Bitwise.or (Bitwise.shiftLeftBy 31 v.b) (Bitwise.shiftRightZfBy 1 v.c)
    , d = Bitwise.or (Bitwise.shiftLeftBy 31 v.c) (Bitwise.shiftRightZfBy 1 v.d)
    }


multiply : Powers -> Block -> Block
multiply key x =
    zero |> accumulate key.a x.a |> accumulate key.b x.b |> accumulate key.c x.c |> accumulate key.d x.d


accumulate : List Block -> Int -> Block -> Block
accumulate ps w z =
    accumulateHelp ps w z.a z.b z.c z.d


{-| Adds the powers selected by the bits of `w`, from its top bit down.
-}
accumulateHelp : List Block -> Int -> Int -> Int -> Int -> Int -> Block
accumulateHelp ps w a b c d =
    case ps of
        p :: rest ->
            let
                m =
                    Bitwise.shiftRightBy 31 w
            in
            accumulateHelp rest
                (Bitwise.shiftLeftBy 1 w)
                (Bitwise.xor a (Bitwise.and m p.a))
                (Bitwise.xor b (Bitwise.and m p.b))
                (Bitwise.xor c (Bitwise.and m p.c))
                (Bitwise.xor d (Bitwise.and m p.d))

        [] ->
            { a = a, b = b, c = c, d = d }



-- AES


{-| 128 bits as four 32-bit words.
-}
type alias Block =
    { a : Int, b : Int, c : Int, d : Int }


{-| Two blocks in bitsliced form: `qi` holds bit i of every byte.
-}
type alias State =
    { q0 : Int, q1 : Int, q2 : Int, q3 : Int, q4 : Int, q5 : Int, q6 : Int, q7 : Int }


{-| Round keys, bitsliced.
-}
type alias Rounds =
    { first : State, middle : List State, last : State }


expand : Bytes.Bytes -> Maybe Rounds
expand key =
    let
        nk =
            Bytes.width key // 4

        -- Key schedule words, most recent first.
        grow i rcon ws =
            case ( ws, List.head (List.drop (nk - 1) ws) ) of
                ( temp :: _, Just old ) ->
                    if i >= 4 * (nk + 7) then
                        ws

                    else if modBy nk i == 0 then
                        grow (i + 1) (xtime rcon) (Bitwise.xor old (Bitwise.xor rcon (subWord (rotate8 temp))) :: ws)

                    else if nk > 6 && modBy nk i == 4 then
                        grow (i + 1) rcon (Bitwise.xor old (subWord temp) :: ws)

                    else
                        grow (i + 1) rcon (Bitwise.xor old temp :: ws)

                _ ->
                    ws

        group ws acc =
            case ws of
                w3 :: w2 :: w1 :: w0 :: rest ->
                    group rest (ortho (State w0 w0 w1 w1 w2 w2 w3 w3) :: acc)

                _ ->
                    acc
    in
    if nk == 4 || nk == 6 || nk == 8 then
        case Maybe.map (\ws -> group (grow nk 1 (List.reverse ws)) []) (Decode.decode (words Bytes.LE nk) key) of
            Just (first :: rest) ->
                case List.reverse rest of
                    last :: middle ->
                        Just { first = first, middle = List.reverse middle, last = last }

                    [] ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


subWord : Int -> Int
subWord w =
    (ortho (sbox (ortho (State w w w w w w w w)))).q0


xtime : Int -> Int
xtime x =
    if x >= 0x80 then
        Bitwise.xor (Bitwise.shiftLeftBy 1 x) 0x011B

    else
        Bitwise.shiftLeftBy 1 x


encrypt : Rounds -> Block -> Block -> ( Block, Block )
encrypt rounds x y =
    let
        q =
            List.foldl forward (addRoundKey rounds.first (load x y)) rounds.middle

        s =
            sbox q

        k =
            rounds.last
    in
    unload
        { q0 = Bitwise.xor k.q0 (shiftRows s.q0)
        , q1 = Bitwise.xor k.q1 (shiftRows s.q1)
        , q2 = Bitwise.xor k.q2 (shiftRows s.q2)
        , q3 = Bitwise.xor k.q3 (shiftRows s.q3)
        , q4 = Bitwise.xor k.q4 (shiftRows s.q4)
        , q5 = Bitwise.xor k.q5 (shiftRows s.q5)
        , q6 = Bitwise.xor k.q6 (shiftRows s.q6)
        , q7 = Bitwise.xor k.q7 (shiftRows s.q7)
        }


{-| SubBytes, ShiftRows, MixColumns and AddRoundKey.
-}
forward : State -> State -> State
forward k state =
    let
        s =
            sbox state

        q0 =
            shiftRows s.q0

        q1 =
            shiftRows s.q1

        q2 =
            shiftRows s.q2

        q3 =
            shiftRows s.q3

        q4 =
            shiftRows s.q4

        q5 =
            shiftRows s.q5

        q6 =
            shiftRows s.q6

        q7 =
            shiftRows s.q7

        r0 =
            rotate8 q0

        r1 =
            rotate8 q1

        r2 =
            rotate8 q2

        r3 =
            rotate8 q3

        r4 =
            rotate8 q4

        r5 =
            rotate8 q5

        r6 =
            rotate8 q6

        r7 =
            rotate8 q7
    in
    { q0 = Bitwise.xor k.q0 (Bitwise.xor (Bitwise.xor (Bitwise.xor q7 r7) r0) (rotate16 (Bitwise.xor q0 r0)))
    , q1 = Bitwise.xor k.q1 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 r0) q7) r7) r1) (rotate16 (Bitwise.xor q1 r1)))
    , q2 = Bitwise.xor k.q2 (Bitwise.xor (Bitwise.xor (Bitwise.xor q1 r1) r2) (rotate16 (Bitwise.xor q2 r2)))
    , q3 = Bitwise.xor k.q3 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q2 r2) q7) r7) r3) (rotate16 (Bitwise.xor q3 r3)))
    , q4 = Bitwise.xor k.q4 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q3 r3) q7) r7) r4) (rotate16 (Bitwise.xor q4 r4)))
    , q5 = Bitwise.xor k.q5 (Bitwise.xor (Bitwise.xor (Bitwise.xor q4 r4) r5) (rotate16 (Bitwise.xor q5 r5)))
    , q6 = Bitwise.xor k.q6 (Bitwise.xor (Bitwise.xor (Bitwise.xor q5 r5) r6) (rotate16 (Bitwise.xor q6 r6)))
    , q7 = Bitwise.xor k.q7 (Bitwise.xor (Bitwise.xor (Bitwise.xor q6 r6) r7) (rotate16 (Bitwise.xor q7 r7)))
    }


decrypt : Rounds -> Block -> Block -> ( Block, Block )
decrypt rounds x y =
    let
        q =
            List.foldr backward (addRoundKey rounds.last (load x y)) rounds.middle
    in
    unload (addRoundKey rounds.first (invSbox (invShiftRowsState q)))


{-| InvShiftRows, InvSubBytes, AddRoundKey and InvMixColumns.
-}
backward : State -> State -> State
backward k state =
    let
        s =
            addRoundKey k (invSbox (invShiftRowsState state))

        q0 =
            s.q0

        q1 =
            s.q1

        q2 =
            s.q2

        q3 =
            s.q3

        q4 =
            s.q4

        q5 =
            s.q5

        q6 =
            s.q6

        q7 =
            s.q7

        r0 =
            rotate8 q0

        r1 =
            rotate8 q1

        r2 =
            rotate8 q2

        r3 =
            rotate8 q3

        r4 =
            rotate8 q4

        r5 =
            rotate8 q5

        r6 =
            rotate8 q6

        r7 =
            rotate8 q7
    in
    { q0 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q5 q6) q7) r0) r5) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 q5) q6) r0) r5))
    , q1 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 q5) r0) r1) r5) r6) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q1 q5) q7) r1) r5) r6))
    , q2 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 q1) q6) r1) r2) r6) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 q2) q6) r2) r6) r7))
    , q3 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 q1) q2) q5) q6) r0) r2) r3) r5) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q0 q1) q3) q5) q6) q7) r0) r3) r5) r7))
    , q4 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q1 q2) q3) q5) r1) r3) r4) r5) r6) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q1 q2) q4) q5) q7) r1) r4) r5) r6))
    , q5 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q2 q3) q4) q6) r2) r4) r5) r6) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q2 q3) q5) q6) r2) r5) r6) r7))
    , q6 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q3 q4) q5) q7) r3) r5) r6) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q3 q4) q6) q7) r3) r6) r7))
    , q7 = Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q4 q5) q6) r4) r6) r7) (rotate16 (Bitwise.xor (Bitwise.xor (Bitwise.xor (Bitwise.xor q4 q5) q7) r4) r7))
    }


addRoundKey : State -> State -> State
addRoundKey k q =
    { q0 = Bitwise.xor k.q0 q.q0
    , q1 = Bitwise.xor k.q1 q.q1
    , q2 = Bitwise.xor k.q2 q.q2
    , q3 = Bitwise.xor k.q3 q.q3
    , q4 = Bitwise.xor k.q4 q.q4
    , q5 = Bitwise.xor k.q5 q.q5
    , q6 = Bitwise.xor k.q6 q.q6
    , q7 = Bitwise.xor k.q7 q.q7
    }


shiftRows : Int -> Int
shiftRows x =
    Bitwise.or
        (Bitwise.or
            (Bitwise.or (Bitwise.and 0xFF x) (Bitwise.shiftRightZfBy 2 (Bitwise.and 0xFC00 x)))
            (Bitwise.or (Bitwise.shiftLeftBy 6 (Bitwise.and 0x0300 x)) (Bitwise.shiftRightZfBy 4 (Bitwise.and 0x00F00000 x)))
        )
        (Bitwise.or
            (Bitwise.shiftLeftBy 4 (Bitwise.and 0x000F0000 x))
            (Bitwise.or (Bitwise.shiftRightZfBy 6 (Bitwise.and 0xC0000000 x)) (Bitwise.shiftLeftBy 2 (Bitwise.and 0x3F000000 x)))
        )


invShiftRowsState : State -> State
invShiftRowsState q =
    { q0 = invShiftRows q.q0, q1 = invShiftRows q.q1, q2 = invShiftRows q.q2, q3 = invShiftRows q.q3, q4 = invShiftRows q.q4, q5 = invShiftRows q.q5, q6 = invShiftRows q.q6, q7 = invShiftRows q.q7 }


invShiftRows : Int -> Int
invShiftRows x =
    Bitwise.or
        (Bitwise.or
            (Bitwise.or (Bitwise.and 0xFF x) (Bitwise.shiftLeftBy 2 (Bitwise.and 0x3F00 x)))
            (Bitwise.or (Bitwise.shiftRightZfBy 6 (Bitwise.and 0xC000 x)) (Bitwise.shiftLeftBy 4 (Bitwise.and 0x000F0000 x)))
        )
        (Bitwise.or
            (Bitwise.shiftRightZfBy 4 (Bitwise.and 0x00F00000 x))
            (Bitwise.or (Bitwise.shiftLeftBy 6 (Bitwise.and 0x03000000 x)) (Bitwise.shiftRightZfBy 2 (Bitwise.and 0xFC000000 x)))
        )


rotate8 : Int -> Int
rotate8 x =
    Bitwise.or (Bitwise.shiftRightZfBy 8 x) (Bitwise.shiftLeftBy 24 x)


rotate16 : Int -> Int
rotate16 x =
    Bitwise.or (Bitwise.shiftLeftBy 16 x) (Bitwise.shiftRightZfBy 16 x)


{-| The inverse S-box through the S-box: InvS(x) = B(S(B(x ^ 0x63)) ^ 0x63),
where B inverts the S-box's affine map.
-}
invSbox : State -> State
invSbox q =
    affine (sbox (affine q))


affine : State -> State
affine q =
    let
        q0 =
            Bitwise.complement q.q0

        q1 =
            Bitwise.complement q.q1

        q5 =
            Bitwise.complement q.q5

        q6 =
            Bitwise.complement q.q6
    in
    { q0 = Bitwise.xor q.q2 (Bitwise.xor q5 q.q7)
    , q1 = Bitwise.xor q.q3 (Bitwise.xor q6 q0)
    , q2 = Bitwise.xor q.q4 (Bitwise.xor q.q7 q1)
    , q3 = Bitwise.xor q5 (Bitwise.xor q0 q.q2)
    , q4 = Bitwise.xor q6 (Bitwise.xor q1 q.q3)
    , q5 = Bitwise.xor q.q7 (Bitwise.xor q.q2 q.q4)
    , q6 = Bitwise.xor q0 (Bitwise.xor q.q3 q5)
    , q7 = Bitwise.xor q1 (Bitwise.xor q.q4 q6)
    }


{-| The S-box circuit of Boyar and Peralta, as in BearSSL.
-}
sbox : State -> State
sbox q =
    let
        x0 =
            q.q7

        x1 =
            q.q6

        x2 =
            q.q5

        x3 =
            q.q4

        x4 =
            q.q3

        x5 =
            q.q2

        x6 =
            q.q1

        x7 =
            q.q0

        y14 =
            Bitwise.xor x3 x5

        y13 =
            Bitwise.xor x0 x6

        y9 =
            Bitwise.xor x0 x3

        y8 =
            Bitwise.xor x0 x5

        t0 =
            Bitwise.xor x1 x2

        y1 =
            Bitwise.xor t0 x7

        y4 =
            Bitwise.xor y1 x3

        y12 =
            Bitwise.xor y13 y14

        y2 =
            Bitwise.xor y1 x0

        y5 =
            Bitwise.xor y1 x6

        y3 =
            Bitwise.xor y5 y8

        t1 =
            Bitwise.xor x4 y12

        y15 =
            Bitwise.xor t1 x5

        y20 =
            Bitwise.xor t1 x1

        y6 =
            Bitwise.xor y15 x7

        y10 =
            Bitwise.xor y15 t0

        y11 =
            Bitwise.xor y20 y9

        y7 =
            Bitwise.xor x7 y11

        y17 =
            Bitwise.xor y10 y11

        y19 =
            Bitwise.xor y10 y8

        y16 =
            Bitwise.xor t0 y11

        y21 =
            Bitwise.xor y13 y16

        y18 =
            Bitwise.xor x0 y16

        t2 =
            Bitwise.and y12 y15

        t3 =
            Bitwise.and y3 y6

        t4 =
            Bitwise.xor t3 t2

        t5 =
            Bitwise.and y4 x7

        t6 =
            Bitwise.xor t5 t2

        t7 =
            Bitwise.and y13 y16

        t8 =
            Bitwise.and y5 y1

        t9 =
            Bitwise.xor t8 t7

        t10 =
            Bitwise.and y2 y7

        t11 =
            Bitwise.xor t10 t7

        t12 =
            Bitwise.and y9 y11

        t13 =
            Bitwise.and y14 y17

        t14 =
            Bitwise.xor t13 t12

        t15 =
            Bitwise.and y8 y10

        t16 =
            Bitwise.xor t15 t12

        t17 =
            Bitwise.xor t4 t14

        t18 =
            Bitwise.xor t6 t16

        t19 =
            Bitwise.xor t9 t14

        t20 =
            Bitwise.xor t11 t16

        t21 =
            Bitwise.xor t17 y20

        t22 =
            Bitwise.xor t18 y19

        t23 =
            Bitwise.xor t19 y21

        t24 =
            Bitwise.xor t20 y18

        t25 =
            Bitwise.xor t21 t22

        t26 =
            Bitwise.and t21 t23

        t27 =
            Bitwise.xor t24 t26

        t28 =
            Bitwise.and t25 t27

        t29 =
            Bitwise.xor t28 t22

        t30 =
            Bitwise.xor t23 t24

        t31 =
            Bitwise.xor t22 t26

        t32 =
            Bitwise.and t31 t30

        t33 =
            Bitwise.xor t32 t24

        t34 =
            Bitwise.xor t23 t33

        t35 =
            Bitwise.xor t27 t33

        t36 =
            Bitwise.and t24 t35

        t37 =
            Bitwise.xor t36 t34

        t38 =
            Bitwise.xor t27 t36

        t39 =
            Bitwise.and t29 t38

        t40 =
            Bitwise.xor t25 t39

        t41 =
            Bitwise.xor t40 t37

        t42 =
            Bitwise.xor t29 t33

        t43 =
            Bitwise.xor t29 t40

        t44 =
            Bitwise.xor t33 t37

        t45 =
            Bitwise.xor t42 t41

        z0 =
            Bitwise.and t44 y15

        z1 =
            Bitwise.and t37 y6

        z2 =
            Bitwise.and t33 x7

        z3 =
            Bitwise.and t43 y16

        z4 =
            Bitwise.and t40 y1

        z5 =
            Bitwise.and t29 y7

        z6 =
            Bitwise.and t42 y11

        z7 =
            Bitwise.and t45 y17

        z8 =
            Bitwise.and t41 y10

        z9 =
            Bitwise.and t44 y12

        z10 =
            Bitwise.and t37 y3

        z11 =
            Bitwise.and t33 y4

        z12 =
            Bitwise.and t43 y13

        z13 =
            Bitwise.and t40 y5

        z14 =
            Bitwise.and t29 y2

        z15 =
            Bitwise.and t42 y9

        z16 =
            Bitwise.and t45 y14

        z17 =
            Bitwise.and t41 y8

        t46 =
            Bitwise.xor z15 z16

        t47 =
            Bitwise.xor z10 z11

        t48 =
            Bitwise.xor z5 z13

        t49 =
            Bitwise.xor z9 z10

        t50 =
            Bitwise.xor z2 z12

        t51 =
            Bitwise.xor z2 z5

        t52 =
            Bitwise.xor z7 z8

        t53 =
            Bitwise.xor z0 z3

        t54 =
            Bitwise.xor z6 z7

        t55 =
            Bitwise.xor z16 z17

        t56 =
            Bitwise.xor z12 t48

        t57 =
            Bitwise.xor t50 t53

        t58 =
            Bitwise.xor z4 t46

        t59 =
            Bitwise.xor z3 t54

        t60 =
            Bitwise.xor t46 t57

        t61 =
            Bitwise.xor z14 t57

        t62 =
            Bitwise.xor t52 t58

        t63 =
            Bitwise.xor t49 t58

        t64 =
            Bitwise.xor z4 t59

        t65 =
            Bitwise.xor t61 t62

        t66 =
            Bitwise.xor z1 t63

        s0 =
            Bitwise.xor t59 t63

        s6 =
            Bitwise.xor t56 (Bitwise.complement t62)

        s7 =
            Bitwise.xor t48 (Bitwise.complement t60)

        t67 =
            Bitwise.xor t64 t65

        s3 =
            Bitwise.xor t53 t66

        s4 =
            Bitwise.xor t51 t66

        s5 =
            Bitwise.xor t47 t65

        s1 =
            Bitwise.xor t64 (Bitwise.complement s3)

        s2 =
            Bitwise.xor t55 (Bitwise.complement t67)
    in
    { q0 = s7, q1 = s6, q2 = s5, q3 = s4, q4 = s3, q5 = s2, q6 = s1, q7 = s0 }


{-| Bitslices two blocks of little-endian words, or back.
-}
ortho : State -> State
ortho q =
    let
        -- Swaps bits between x and y: the high bits of x with the low bits of y.
        low s m x y =
            Bitwise.or (Bitwise.and m x) (Bitwise.shiftLeftBy s (Bitwise.and m y))

        high s m x y =
            Bitwise.or (Bitwise.shiftRightZfBy s (Bitwise.and (Bitwise.complement m) x)) (Bitwise.and (Bitwise.complement m) y)

        a0 =
            low 1 0x55555555 q.q0 q.q1

        a1 =
            high 1 0x55555555 q.q0 q.q1

        a2 =
            low 1 0x55555555 q.q2 q.q3

        a3 =
            high 1 0x55555555 q.q2 q.q3

        a4 =
            low 1 0x55555555 q.q4 q.q5

        a5 =
            high 1 0x55555555 q.q4 q.q5

        a6 =
            low 1 0x55555555 q.q6 q.q7

        a7 =
            high 1 0x55555555 q.q6 q.q7

        b0 =
            low 2 0x33333333 a0 a2

        b2 =
            high 2 0x33333333 a0 a2

        b1 =
            low 2 0x33333333 a1 a3

        b3 =
            high 2 0x33333333 a1 a3

        b4 =
            low 2 0x33333333 a4 a6

        b6 =
            high 2 0x33333333 a4 a6

        b5 =
            low 2 0x33333333 a5 a7

        b7 =
            high 2 0x33333333 a5 a7
    in
    { q0 = low 4 0x0F0F0F0F b0 b4
    , q1 = low 4 0x0F0F0F0F b1 b5
    , q2 = low 4 0x0F0F0F0F b2 b6
    , q3 = low 4 0x0F0F0F0F b3 b7
    , q4 = high 4 0x0F0F0F0F b0 b4
    , q5 = high 4 0x0F0F0F0F b1 b5
    , q6 = high 4 0x0F0F0F0F b2 b6
    , q7 = high 4 0x0F0F0F0F b3 b7
    }


load : Block -> Block -> State
load x y =
    ortho { q0 = x.a, q1 = y.a, q2 = x.b, q3 = y.b, q4 = x.c, q5 = y.c, q6 = x.d, q7 = y.d }


unload : State -> ( Block, Block )
unload state =
    let
        q =
            ortho state
    in
    ( { a = q.q0, b = q.q2, c = q.q4, d = q.q6 }, { a = q.q1, b = q.q3, c = q.q5, d = q.q7 } )



-- BYTES


{-| Folds over the 16-byte blocks of some bytes. The trailing partial block
(or an empty one) gets `pad` appended, given its width.
-}
blocks : Bytes.Endianness -> (Int -> Encode.Encoder) -> (Block -> s -> s) -> s -> Bytes.Bytes -> s
blocks endianness pad step initial data =
    let
        full =
            Bytes.width data // 16

        loop count state =
            Decode.loop ( count, state )
                (\( i, s ) ->
                    if i <= 0 then
                        Decode.succeed (Decode.Done s)

                    else
                        Decode.map (\b -> Decode.Loop ( i - 1, step b s )) (blockDecoder endianness)
                )

        tail s rest =
            let
                padded =
                    concat [ Encode.bytes rest, pad (Bytes.width rest) ]
            in
            decodeOr s (loop (Bytes.width padded // 16) s) padded
    in
    decodeOr initial (Decode.map2 tail (loop full initial) (Decode.bytes (Bytes.width data - 16 * full))) data


zeroPad : Int -> Encode.Encoder
zeroPad width =
    zeros (modBy 16 (16 - width))


pkcs7 : Int -> Encode.Encoder
pkcs7 width =
    Encode.sequence (List.repeat (16 - width) (Encode.unsignedInt8 (16 - width)))


zeros : Int -> Encode.Encoder
zeros n =
    Encode.sequence (List.repeat n (Encode.unsignedInt8 0))


block : Bytes.Endianness -> Bytes.Bytes -> Maybe Block
block endianness bytes =
    if Bytes.width bytes == 16 then
        Decode.decode (blockDecoder endianness) bytes

    else
        Nothing


blockDecoder : Bytes.Endianness -> Decode.Decoder Block
blockDecoder endianness =
    Decode.map4 Block (Decode.unsignedInt32 endianness) (Decode.unsignedInt32 endianness) (Decode.unsignedInt32 endianness) (Decode.unsignedInt32 endianness)


encodeBlock : Bytes.Endianness -> Block -> Encode.Encoder
encodeBlock endianness b =
    Encode.sequence [ Encode.unsignedInt32 endianness b.a, Encode.unsignedInt32 endianness b.b, Encode.unsignedInt32 endianness b.c, Encode.unsignedInt32 endianness b.d ]


{-| Output blocks: the words of the latest blocks in reverse order, and
earlier ones already encoded in chunks of 256 blocks (much faster than one
huge list of encoders).
-}
type alias Output =
    { count : Int, words : List Encode.Encoder, chunks : List Encode.Encoder }


empty : Output
empty =
    { count = 0, words = [], chunks = [] }


{-| Adds a block of little-endian words.
-}
push : Block -> Output -> Output
push b out =
    let
        ws =
            Encode.unsignedInt32 Bytes.LE b.d :: Encode.unsignedInt32 Bytes.LE b.c :: Encode.unsignedInt32 Bytes.LE b.b :: Encode.unsignedInt32 Bytes.LE b.a :: out.words
    in
    if out.count >= 255 then
        { count = 0, words = [], chunks = Encode.bytes (concat (List.reverse ws)) :: out.chunks }

    else
        { count = out.count + 1, words = ws, chunks = out.chunks }


finish : Output -> Bytes.Bytes
finish out =
    concat (List.reverse (Encode.bytes (concat (List.reverse out.words)) :: out.chunks))


{-| The bytes of a block of little-endian words.
-}
blockBytes : Block -> List Int
blockBytes b =
    List.concatMap
        (\w -> [ Bitwise.and 0xFF w, Bitwise.and 0xFF (Bitwise.shiftRightZfBy 8 w), Bitwise.and 0xFF (Bitwise.shiftRightZfBy 16 w), Bitwise.shiftRightZfBy 24 w ])
        [ b.a, b.b, b.c, b.d ]


swapBlock : Block -> Block
swapBlock b =
    { a = swap b.a, b = swap b.b, c = swap b.c, d = swap b.d }


{-| Reverses the bytes of a word.
-}
swap : Int -> Int
swap w =
    Bitwise.or
        (Bitwise.or (Bitwise.shiftLeftBy 24 w) (Bitwise.and 0x00FF0000 (Bitwise.shiftLeftBy 8 w)))
        (Bitwise.or (Bitwise.and 0xFF00 (Bitwise.shiftRightZfBy 8 w)) (Bitwise.shiftRightZfBy 24 w))


zero : Block
zero =
    Block 0 0 0 0


xorBlock : Block -> Block -> Block
xorBlock x y =
    { a = Bitwise.xor x.a y.a, b = Bitwise.xor x.b y.b, c = Bitwise.xor x.c y.c, d = Bitwise.xor x.d y.d }


same : Block -> Block -> Bool
same x y =
    Bitwise.or (Bitwise.or (Bitwise.xor x.a y.a) (Bitwise.xor x.b y.b)) (Bitwise.or (Bitwise.xor x.c y.c) (Bitwise.xor x.d y.d)) == 0


words : Bytes.Endianness -> Int -> Decode.Decoder (List Int)
words endianness n =
    Decode.loop ( n, [] )
        (\( i, acc ) ->
            if i <= 0 then
                Decode.succeed (Decode.Done (List.reverse acc))

            else
                Decode.map (\w -> Decode.Loop ( i - 1, w :: acc )) (Decode.unsignedInt32 endianness)
        )


u32 : Decode.Decoder Int
u32 =
    Decode.unsignedInt32 Bytes.BE


concat : List Encode.Encoder -> Bytes.Bytes
concat encoders =
    Encode.encode (Encode.sequence encoders)


take : Int -> Bytes.Bytes -> Bytes.Bytes
take n bytes =
    decodeOr bytes (Decode.bytes n) bytes


decodeOr : a -> Decode.Decoder a -> Bytes.Bytes -> a
decodeOr default decoder bytes =
    Maybe.withDefault default (Decode.decode decoder bytes)
