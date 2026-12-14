module WhatsApp.SenderKey exposing
    ( Mine, Theirs, Error(..)
    , create, distribution, encrypt
    , process, decrypt
    , encodeMine, decodeMine, encodeTheirs, decodeTheirs
    )

{-| Group sender keys (`skmsg`). Every member has a sender key of its own per
group: a symmetric chain plus a signing key pair. It reaches the other members
once as a `SenderKeyDistributionMessage` (sent over the 1:1 sessions); every
group message is then encrypted once with it and signed.

`Mine` is our sender key in one group, `Theirs` what we know of one member's
(up to 5 keys, the newest first). Like Baileys' `GroupCipher`, which WhatsApp
interoperates with, the first message of a chain uses iteration 0 and every
later one `iteration + 1`, so receivers skip a key each time.

@docs Mine, Theirs, Error
@docs create, distribution, encrypt
@docs process, decrypt
@docs encodeMine, decodeMine, encodeTheirs, decodeTheirs

-}

import Bitwise
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Curve25519
import Dict
import Drbg
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode
import WhatsApp.Creds as Creds


type Mine
    = Mine { id : Int, iteration : Int, seed : Bytes.Bytes, signing : Creds.KeyPair }


type Theirs
    = Theirs (List State)


{-| One sender key of theirs: its chain, signing public key and the keys of
iterations skipped so far.
-}
type alias State =
    { id : Int, iteration : Int, seed : Bytes.Bytes, signing : Bytes.Bytes, skipped : Dict.Dict Int Bytes.Bytes }


type Error
    = NoKey
    | InvalidMessage
    | InvalidSignature
    | DuplicateMessage
    | UnsupportedVersion


maxStates : Int
maxStates =
    5


maxSkipped : Int
maxSkipped =
    2000



-- OURS


{-| A new sender key: a random id below 2^31, a 32-byte chain seed and a
signing key pair.
-}
create : Drbg.Drbg -> ( Mine, Drbg.Drbg )
create drbg =
    let
        ( idBytes, drbg1 ) =
            Drbg.bytes 4 drbg

        ( seed, drbg2 ) =
            Drbg.bytes 32 drbg1

        ( private, drbg3 ) =
            Drbg.bytes 32 drbg2
    in
    ( Mine
        { id = Bitwise.and 0x7FFFFFFF (Maybe.withDefault 0 (Bytes.Decode.decode (Bytes.Decode.unsignedInt32 Bytes.BE) idBytes))
        , iteration = 0
        , seed = seed
        , signing = { public = orEmpty (Curve25519.publicKey private), private = private }
        }
    , drbg3
    )


{-| The `SenderKeyDistributionMessage` that gives other members our sender key
as it stands, so take it before encrypting the message it goes with.
-}
distribution : Mine -> Bytes.Bytes
distribution (Mine key) =
    concat
        [ version
        , Encode.encode
            (Encode.message
                [ ( 1, Encode.uint32 key.id )
                , ( 2, Encode.uint32 key.iteration )
                , ( 3, Encode.bytes key.seed )
                , ( 4, Encode.bytes (concat [ bytesOf [ 5 ], key.signing.public ]) )
                ]
            )
        ]


{-| Encrypts a group message and advances the chain:
`0x33 || protobuf || XEdDSA signature of both`.
-}
encrypt : Bytes.Bytes -> Drbg.Drbg -> Mine -> ( Bytes.Bytes, Mine, Drbg.Drbg )
encrypt plaintext drbg (Mine key) =
    let
        iteration =
            if key.iteration == 0 then
                0

            else
                key.iteration + 1

        seed =
            repeat (iteration - key.iteration) (\s -> Crypto.hmacSha256 s (bytesOf [ 2 ])) key.seed

        keys =
            messageKeys (Crypto.hmacSha256 seed (bytesOf [ 1 ]))

        signed =
            concat
                [ version
                , Encode.encode
                    (Encode.message
                        [ ( 1, Encode.uint32 key.id )
                        , ( 2, Encode.uint32 iteration )
                        , ( 3, Encode.bytes (orEmpty (Crypto.aesCbcEncrypt keys plaintext)) )
                        ]
                    )
                ]

        ( random, drbg1 ) =
            Drbg.bytes 64 drbg
    in
    ( concat [ signed, orEmpty (Curve25519.sign { private = key.signing.private, message = signed, random = random }) ]
    , Mine { key | iteration = iteration + 1, seed = Crypto.hmacSha256 seed (bytesOf [ 2 ]) }
    , drbg1
    )


repeat : Int -> (a -> a) -> a -> a
repeat n f a =
    if n <= 0 then
        a

    else
        repeat (n - 1) f (f a)



-- THEIRS


{-| Takes in a member's `SenderKeyDistributionMessage`. A sender key we
already have is left alone (a replay must not rewind its chain); a new one
becomes the newest, and the oldest beyond 5 is forgotten.
-}
process : Bytes.Bytes -> Maybe Theirs -> Result Error Theirs
process bytes existing =
    let
        states =
            case existing of
                Just (Theirs list) ->
                    list

                Nothing ->
                    []
    in
    stripVersion bytes
        |> Result.andThen
            (\rest ->
                Decode.decode
                    (Decode.message { id = Nothing, iteration = 0, seed = Nothing, signing = Nothing }
                        [ Decode.optional 1 (Decode.map Just Decode.uint32) (\v r -> { r | id = v })
                        , Decode.optional 2 Decode.uint32 (\v r -> { r | iteration = v })
                        , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | seed = v })
                        , Decode.optional 4 (Decode.map Just Decode.bytes) (\v r -> { r | signing = v })
                        ]
                    )
                    rest
                    |> Maybe.andThen
                        (\m ->
                            Maybe.map3
                                (\id seed signing -> { id = id, iteration = m.iteration, seed = seed, signing = signing, skipped = Dict.empty })
                                m.id
                                m.seed
                                (Maybe.andThen signingKey m.signing)
                        )
                    |> Result.fromMaybe InvalidMessage
            )
        |> Result.map
            (\state ->
                if List.any (\s -> s.id == state.id) states then
                    Theirs states

                else
                    Theirs (List.take maxStates (state :: states))
            )


{-| A signing key: 32 bytes, or 33 with the `0x05` prefix.
-}
signingKey : Bytes.Bytes -> Maybe Bytes.Bytes
signingKey key =
    if Bytes.width key == 33 && Bytes.Decode.decode Bytes.Decode.unsignedInt8 key == Just 5 then
        Just (slice 1 32 key)

    else if Bytes.width key == 32 then
        Just key

    else
        Nothing


{-| Decrypts a group message from the member: finds its sender key by id
(`NoKey`), checks the signature, then takes the key of its iteration,
skipping at most 2000 ahead (`InvalidMessage`) and serving earlier iterations
once (`DuplicateMessage`).
-}
decrypt : Bytes.Bytes -> Theirs -> Result Error ( Bytes.Bytes, Theirs )
decrypt bytes (Theirs states) =
    stripVersion bytes
        |> Result.andThen
            (\rest ->
                if Bytes.width rest <= 64 then
                    Err InvalidMessage

                else
                    let
                        split =
                            Bytes.width bytes - 64
                    in
                    Decode.decode
                        (Decode.message { id = Nothing, iteration = Nothing, ciphertext = Nothing }
                            [ Decode.optional 1 (Decode.map Just Decode.uint32) (\v r -> { r | id = v })
                            , Decode.optional 2 (Decode.map Just Decode.uint32) (\v r -> { r | iteration = v })
                            , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | ciphertext = v })
                            ]
                        )
                        (slice 1 (split - 1) bytes)
                        |> Maybe.andThen
                            (\m ->
                                Maybe.map3
                                    (\id iteration ciphertext ->
                                        { signed = slice 0 split bytes
                                        , signature = slice split 64 bytes
                                        , id = id
                                        , iteration = iteration
                                        , ciphertext = ciphertext
                                        }
                                    )
                                    m.id
                                    m.iteration
                                    m.ciphertext
                            )
                        |> Result.fromMaybe InvalidMessage
            )
        |> Result.andThen
            (\message ->
                case List.head (List.filter (\s -> s.id == message.id) states) of
                    Just state ->
                        if not (Curve25519.verify { public = state.signing, message = message.signed, signature = message.signature }) then
                            Err InvalidSignature

                        else
                            advance message.iteration state
                                |> Result.andThen
                                    (\( advanced, key ) ->
                                        Crypto.aesCbcDecrypt (messageKeys key) message.ciphertext
                                            |> Result.fromMaybe InvalidMessage
                                            |> Result.map
                                                (\plaintext ->
                                                    ( plaintext
                                                    , Theirs
                                                        (List.map
                                                            (\s ->
                                                                if s.id == message.id then
                                                                    advanced

                                                                else
                                                                    s
                                                            )
                                                            states
                                                        )
                                                    )
                                                )
                                    )

                    Nothing ->
                        Err NoKey
            )


{-| Moves the chain to `iteration` and returns that iteration's key,
remembering the keys of the iterations it skips (the newest 2000). An
iteration behind the chain is served from the remembered keys, once.
-}
advance : Int -> State -> Result Error ( State, Bytes.Bytes )
advance iteration state =
    if state.iteration > iteration then
        case Dict.get iteration state.skipped of
            Just key ->
                Ok ( { state | skipped = Dict.remove iteration state.skipped }, key )

            Nothing ->
                Err DuplicateMessage

    else if iteration - state.iteration > maxSkipped then
        Err InvalidMessage

    else
        let
            go at seed skipped =
                if at >= iteration then
                    ( seed, skipped )

                else
                    go (at + 1) (Crypto.hmacSha256 seed (bytesOf [ 2 ])) (Dict.insert at (Crypto.hmacSha256 seed (bytesOf [ 1 ])) skipped)

            ( last, remembered ) =
                go state.iteration state.seed state.skipped

            excess =
                Dict.size remembered - maxSkipped
        in
        Ok
            ( { state
                | iteration = iteration + 1
                , seed = Crypto.hmacSha256 last (bytesOf [ 2 ])
                , skipped =
                    if excess > 0 then
                        Dict.fromList (List.drop excess (Dict.toList remembered))

                    else
                        remembered
              }
            , Crypto.hmacSha256 last (bytesOf [ 1 ])
            )


{-| The AES-256-CBC key and IV of one message: `WhisperGroup` HKDF of its key.
-}
messageKeys : Bytes.Bytes -> { key : Bytes.Bytes, iv : Bytes.Bytes }
messageKeys key =
    let
        okm =
            Crypto.hkdf { salt = bytesOf (List.repeat 32 0), info = Bytes.Encode.encode (Bytes.Encode.string "WhisperGroup"), length = 64 } key
    in
    { key = slice 16 32 okm, iv = slice 0 16 okm }


stripVersion : Bytes.Bytes -> Result Error Bytes.Bytes
stripVersion bytes =
    case Bytes.Decode.decode Bytes.Decode.unsignedInt8 bytes of
        Just first ->
            if Bitwise.shiftRightBy 4 first == 3 then
                Ok (slice 1 (Bytes.width bytes - 1) bytes)

            else
                Err UnsupportedVersion

        Nothing ->
            Err InvalidMessage


version : Bytes.Bytes
version =
    bytesOf [ 0x33 ]



-- STORAGE


encodeMine : Mine -> Bytes.Bytes
encodeMine (Mine key) =
    Encode.encode
        (Encode.message
            [ ( 1, Encode.uint32 key.id )
            , ( 2, Encode.uint32 key.iteration )
            , ( 3, Encode.bytes key.seed )
            , ( 4, Encode.bytes key.signing.public )
            , ( 5, Encode.bytes key.signing.private )
            ]
        )


decodeMine : Bytes.Bytes -> Maybe Mine
decodeMine =
    Decode.decode
        (Decode.message { id = 0, iteration = 0, seed = Nothing, public = Nothing, private = Nothing }
            [ Decode.optional 1 Decode.uint32 (\v r -> { r | id = v })
            , Decode.optional 2 Decode.uint32 (\v r -> { r | iteration = v })
            , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | seed = v })
            , Decode.optional 4 (Decode.map key32 Decode.bytes) (\v r -> { r | public = v })
            , Decode.optional 5 (Decode.map key32 Decode.bytes) (\v r -> { r | private = v })
            ]
        )
        >> Maybe.andThen
            (\r ->
                Maybe.map3 (\seed public private -> Mine { id = r.id, iteration = r.iteration, seed = seed, signing = { public = public, private = private } })
                    r.seed
                    r.public
                    r.private
            )


encodeTheirs : Theirs -> Bytes.Bytes
encodeTheirs (Theirs states) =
    Encode.encode
        (Encode.message
            [ ( 1
              , Encode.list
                    (\state ->
                        Encode.message
                            [ ( 1, Encode.uint32 state.id )
                            , ( 2, Encode.uint32 state.iteration )
                            , ( 3, Encode.bytes state.seed )
                            , ( 4, Encode.bytes state.signing )
                            , ( 5
                              , Encode.list
                                    (\( iteration, key ) -> Encode.message [ ( 1, Encode.uint32 iteration ), ( 2, Encode.bytes key ) ])
                                    (Dict.toList state.skipped)
                              )
                            ]
                    )
                    states
              )
            ]
        )


decodeTheirs : Bytes.Bytes -> Maybe Theirs
decodeTheirs =
    let
        skippedDecoder =
            Decode.message ( 0, Nothing )
                [ Decode.optional 1 Decode.uint32 (\v ( _, k ) -> ( v, k ))
                , Decode.optional 2 (Decode.map Just Decode.bytes) (\v ( i, _ ) -> ( i, v ))
                ]
                |> Decode.map (\( i, k ) -> Maybe.map (Tuple.pair i) k)

        stateDecoder =
            Decode.message { id = 0, iteration = 0, seed = Nothing, signing = Nothing, skipped = [] }
                [ Decode.optional 1 Decode.uint32 (\v r -> { r | id = v })
                , Decode.optional 2 Decode.uint32 (\v r -> { r | iteration = v })
                , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | seed = v })
                , Decode.optional 4 (Decode.map key32 Decode.bytes) (\v r -> { r | signing = v })
                , Decode.repeated 5 skippedDecoder .skipped (\v r -> { r | skipped = v })
                ]
                |> Decode.map
                    (\r ->
                        Maybe.map3 (\seed signing skipped -> { id = r.id, iteration = r.iteration, seed = seed, signing = signing, skipped = Dict.fromList skipped })
                            r.seed
                            r.signing
                            (combine r.skipped)
                    )
    in
    Decode.decode (Decode.message [] [ Decode.repeated 1 stateDecoder identity always ])
        >> Maybe.andThen combine
        >> Maybe.map Theirs



-- BYTES


key32 : Bytes.Bytes -> Maybe Bytes.Bytes
key32 key =
    if Bytes.width key == 32 then
        Just key

    else
        Nothing


bytesOf : List Int -> Bytes.Bytes
bytesOf ints =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 ints))


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length bytes =
    Bytes.Decode.decode (Bytes.Decode.map2 (\_ b -> b) (Bytes.Decode.bytes offset) (Bytes.Decode.bytes length)) bytes
        |> orEmpty


{-| For results that cannot be missing: AES with HKDF-derived keys, XEdDSA
with a 32-byte key and 64 random bytes, slices within checked bounds.
-}
orEmpty : Maybe Bytes.Bytes -> Bytes.Bytes
orEmpty =
    Maybe.withDefault (bytesOf [])


combine : List (Maybe a) -> Maybe (List a)
combine =
    List.foldr (Maybe.map2 (::)) (Just [])
