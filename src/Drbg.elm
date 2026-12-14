module Drbg exposing (Drbg, bytes, fromSeed)

{-| A cryptographically secure random generator: HMAC-DRBG with SHA-256 (NIST
SP 800-90A), seeded once with entropy from `crypto.getRandomValues`. No nonce,
personalization string, additional input or reseeding.
-}

import Bytes
import Bytes.Decode as Decode
import Bytes.Encode as Encode
import Crypto


type Drbg
    = Drbg { key : Bytes.Bytes, value : Bytes.Bytes }


{-| Instantiates the generator with some entropy (use at least 32 bytes).
-}
fromSeed : Bytes.Bytes -> Drbg
fromSeed seed =
    update seed
        { key = Encode.encode (Encode.sequence (List.repeat 32 (Encode.unsignedInt8 0)))
        , value = Encode.encode (Encode.sequence (List.repeat 32 (Encode.unsignedInt8 1)))
        }


{-| `n` random bytes and the next generator.
-}
bytes : Int -> Drbg -> ( Bytes.Bytes, Drbg )
bytes n (Drbg { key, value }) =
    let
        generate v acc count =
            if count >= n then
                ( v, acc )

            else
                let
                    next =
                        Crypto.hmacSha256 key v
                in
                generate next (Encode.bytes next :: acc) (count + 32)

        ( last, chunks ) =
            generate value [] 0

        out =
            Encode.encode (Encode.sequence (List.reverse chunks))
    in
    ( Maybe.withDefault out (Decode.decode (Decode.bytes (max 0 n)) out)
    , update (Encode.encode (Encode.sequence [])) { key = key, value = last }
    )


update : Bytes.Bytes -> { key : Bytes.Bytes, value : Bytes.Bytes } -> Drbg
update provided state =
    let
        step byte s =
            let
                k =
                    Crypto.hmacSha256 s.key (Encode.encode (Encode.sequence [ Encode.bytes s.value, Encode.unsignedInt8 byte, Encode.bytes provided ]))
            in
            { key = k, value = Crypto.hmacSha256 k s.value }

        once =
            step 0 state
    in
    if Bytes.width provided == 0 then
        Drbg once

    else
        Drbg (step 1 once)
