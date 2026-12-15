module Ogg exposing (opus)

{-| Opus packets in an Ogg file (RFC 3533, RFC 7845), the only format WhatsApp
plays voice messages from. Browsers encode Opus but don't write Ogg.

@docs opus

-}

import Bitwise
import Bytes
import Bytes.Decode as Decode
import Bytes.Encode as Encode


{-| A mono file from packets of 20 ms each.
-}
opus : List Bytes.Bytes -> Bytes.Bytes
opus packets =
    let
        pages =
            chunks 25 packets

        last =
            List.length pages - 1

        audio index chunk =
            page
                { kind =
                    if index == last then
                        4

                    else
                        0
                , samples = 960 * min (List.length packets) (25 * (index + 1))
                , sequence = index + 2
                }
                chunk
    in
    (page { kind = 2, samples = 0, sequence = 0 } [ head ]
        :: page { kind = 0, samples = 0, sequence = 1 } [ tags ]
        :: List.indexedMap audio pages
    )
        |> List.map Encode.bytes
        |> Encode.sequence
        |> Encode.encode


{-| One channel, skipping the encoder's first 312 samples (libopus's delay).
-}
head : Bytes.Bytes
head =
    Encode.encode
        (Encode.sequence
            [ Encode.string "OpusHead"
            , Encode.unsignedInt8 1
            , Encode.unsignedInt8 1
            , Encode.unsignedInt16 Bytes.LE 312
            , Encode.unsignedInt32 Bytes.LE 48000
            , Encode.unsignedInt16 Bytes.LE 0
            , Encode.unsignedInt8 0
            ]
        )


{-| No encoder name and no comments.
-}
tags : Bytes.Bytes
tags =
    Encode.encode
        (Encode.sequence
            [ Encode.string "OpusTags", Encode.unsignedInt32 Bytes.LE 0, Encode.unsignedInt32 Bytes.LE 0 ]
        )


{-| `kind` is 2 for the first page and 4 for the last. `samples` counts those
that end by this page, at 48 kHz. 25 packets never need more than the 255
lengths a page has room for: one takes six at most.
-}
page : { kind : Int, samples : Int, sequence : Int } -> List Bytes.Bytes -> Bytes.Bytes
page { kind, samples, sequence } packets =
    let
        lengths =
            List.concatMap (\packet -> List.repeat (Bytes.width packet // 255) 255 ++ [ modBy 255 (Bytes.width packet) ]) packets

        with checksum =
            Encode.encode
                (Encode.sequence
                    ([ Encode.string "OggS"
                     , Encode.unsignedInt8 0
                     , Encode.unsignedInt8 kind
                     , Encode.unsignedInt32 Bytes.LE samples
                     , Encode.unsignedInt32 Bytes.LE 0
                     , Encode.unsignedInt32 Bytes.LE 1
                     , Encode.unsignedInt32 Bytes.LE sequence
                     , Encode.unsignedInt32 Bytes.LE checksum
                     , Encode.unsignedInt8 (List.length lengths)
                     ]
                        ++ List.map Encode.unsignedInt8 lengths
                        ++ List.map Encode.bytes packets
                    )
                )
    in
    with (crc (with 0))


{-| Ogg's CRC-32: polynomial 04C11DB7, most significant bit first, from zero.
-}
crc : Bytes.Bytes -> Int
crc bytes =
    let
        shift times sum =
            if times == 0 then
                sum

            else if sum < 0 then
                shift (times - 1) (Bitwise.xor 0x04C11DB7 (Bitwise.shiftLeftBy 1 sum))

            else
                shift (times - 1) (Bitwise.shiftLeftBy 1 sum)

        step ( left, sum ) =
            if left == 0 then
                Decode.succeed (Decode.Done sum)

            else
                Decode.map (\byte -> Decode.Loop ( left - 1, shift 8 (Bitwise.xor sum (Bitwise.shiftLeftBy 24 byte)) )) Decode.unsignedInt8
    in
    Decode.decode (Decode.loop ( Bytes.width bytes, 0 ) step) bytes
        |> Maybe.withDefault 0
        |> Bitwise.shiftRightZfBy 0


chunks : Int -> List a -> List (List a)
chunks size list =
    if List.isEmpty list then
        []

    else
        List.take size list :: chunks size (List.drop size list)
