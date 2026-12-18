module PairingTest exposing (suite)

{-| Linking with a pairing code. The code and wrapping vectors are robotina's
(`Pairing.test.ts`, computed there with Python's `hashlib.pbkdf2_hmac` and
`cryptography`): byte `i` of a random value of `n` bytes is `(i * 37 + n) & 0xff`.
-}

import Bytes
import Bytes.Encode
import Crypto
import Curve25519
import Drbg
import Expect
import Hex
import Test
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Creds as Creds
import WhatsApp.Pairing as Pairing


suite : Test.Test
suite =
    Test.describe "Pairing"
        [ Test.test "five random bytes are eight Crockford characters" <|
            \() ->
                Pairing.code (patterned 5) |> Expect.equal "1MN5YX5S"
        , Test.test "the code never uses 0, I, O or U" <|
            \() ->
                Pairing.code (Hex.toBytes "0000000000")
                    ++ Pairing.code (Hex.toBytes "ffffffffff")
                    |> Expect.equal "11111111ZZZZZZZZ"
        , Test.test "wraps a key as salt || iv || AES-CTR(PBKDF2(code, salt), iv, key)" <|
            \() ->
                Pairing.wrap 131072 "1MN5YX5S" { salt = patterned 32, iv = patterned 16 } (filled 32 3)
                    |> Hex.fromBytes
                    |> Expect.equal
                        ("20456a8fb4d9fe23486d92b7dc01264b7095badf04294e7398bde2072c51769b"
                            ++ "10355a7fa4c9ee13385d82a7ccf1163b5ecb8862bc1e495f1f14f9b69e45f13b"
                            ++ "93619a2eb8cab3b93659f1b5c466998b"
                        )
        , Test.test "the same code unwraps the key, another one does not" <|
            \() ->
                let
                    wrapped =
                        Pairing.wrap 2 "1MN5YX5S" { salt = patterned 32, iv = patterned 16 } (filled 32 3)
                in
                ( Pairing.unwrap 2 "1MN5YX5S" wrapped |> Maybe.map Hex.fromBytes
                , Pairing.unwrap 2 "AAAAAAAA" wrapped |> Maybe.map Hex.fromBytes |> Maybe.map ((==) (Hex.fromBytes (filled 32 3)))
                , Pairing.unwrap 2 "1MN5YX5S" (filled 47 0)
                )
                    |> Expect.equal ( Just (Hex.fromBytes (filled 32 3)), Just False, Nothing )
        , Test.test "a phone number is the JID of its account, without formatting" <|
            \() ->
                List.map Pairing.jid [ "+1 (555) 123-4567", "+55 (11) 91234-5678", "call me" ]
                    |> Expect.equal [ Just "15551234567@s.whatsapp.net", Just "5511912345678@s.whatsapp.net", Nothing ]
        , Test.test "the companion_hello carries our wrapped pairing key and noise key" <|
            \() ->
                let
                    node =
                        Pairing.hello { id = "tag-1", jid = "15551234567@s.whatsapp.net", wrapped = filled 80 9, noise = filled 32 1 }

                    reg =
                        BinaryNode.child "link_code_companion_reg" node
                in
                ( node.attrs
                , Maybe.map .attrs reg
                , reg
                    |> Maybe.map
                        (\r ->
                            case r.content of
                                BinaryNode.Nodes parts ->
                                    List.map (\part -> ( part.tag, contentHex part )) parts

                                _ ->
                                    []
                        )
                )
                    |> Expect.equal
                        ( [ ( "id", "tag-1" ), ( "to", "s.whatsapp.net" ), ( "type", "set" ), ( "xmlns", "md" ) ]
                        , Just [ ( "jid", "15551234567@s.whatsapp.net" ), ( "stage", "companion_hello" ), ( "should_show_push_notification", "true" ) ]
                        , Just
                            [ ( "link_code_pairing_wrapped_companion_ephemeral_pub", Hex.fromBytes (filled 80 9) )
                            , ( "companion_server_auth_key_pub", Hex.fromBytes (filled 32 1) )
                            , ( "companion_platform_id", "1" )
                            , ( "companion_platform_display", "Chrome (Wagent)" )
                            , ( "link_code_pairing_nonce", "0" )
                            ]
                        )
        , Test.test "reads the phone's confirmation" <|
            \() ->
                Pairing.confirmation (confirmationNode { ref = filled 4 7, identity = filled 32 8, wrapped = filled 80 9 })
                    |> Maybe.map (\c -> [ Hex.fromBytes c.ref, Hex.fromBytes c.identity, Hex.fromBytes c.wrapped ])
                    |> Expect.equal (Just [ Hex.fromBytes (filled 4 7), Hex.fromBytes (filled 32 8), Hex.fromBytes (filled 80 9) ])
        , Test.test "a confirmation without the phone's identity is not one" <|
            \() ->
                Pairing.confirmation { tag = "notification", attrs = [], content = BinaryNode.Nodes [ { tag = "link_code_companion_reg", attrs = [], content = BinaryNode.Nodes [] } ] }
                    |> Expect.equal Nothing
        , Test.test "the phone opens our key bundle only with the right code, and derives the same ADV secret" <|
            \() ->
                let
                    -- What we sent in companion_hello, and what the phone unwrapped with what was typed on it.
                    ourKey =
                        Pairing.wrap 2 "1MN5YX5S" { salt = patterned 32, iv = patterned 16 } creds.pairing.public

                    typedRight =
                        Pairing.unwrap 2 "1MN5YX5S" ourKey

                    typedWrong =
                        Pairing.unwrap 2 "AAAAAAAA" ourKey
                in
                case finished () of
                    Just ours ->
                        Expect.all
                            [ \_ -> typedRight |> Maybe.andThen (phoneOpens ours) |> Maybe.map (.advSecret >> Hex.fromBytes) |> Expect.equal (Just (Hex.fromBytes ours.advSecret))
                            , \_ -> typedRight |> Maybe.andThen (phoneOpens ours) |> Maybe.map (.plain >> Hex.fromBytes) |> Expect.equal (Just (Hex.fromBytes creds.identity.public ++ Hex.fromBytes phone.identity.public ++ Hex.fromBytes (patterned 32)))
                            , \_ -> typedWrong |> Maybe.andThen (phoneOpens ours) |> Maybe.map (.advSecret >> Hex.fromBytes) |> Expect.equal Nothing
                            ]
                            ()

                    Nothing ->
                        Expect.fail "no key bundle"
        , Test.test "the companion_finish carries the bundle, our identity and the phone's reference" <|
            \() ->
                Pairing.finishNode { id = "tag-2", jid = "15551234567@s.whatsapp.net", identity = filled 32 5, bundle = filled 140 6, ref = filled 4 7 }
                    |> BinaryNode.child "link_code_companion_reg"
                    |> Maybe.map
                        (\r ->
                            ( r.attrs
                            , case r.content of
                                BinaryNode.Nodes parts ->
                                    List.map (\part -> ( part.tag, contentHex part )) parts

                                _ ->
                                    []
                            )
                        )
                    |> Expect.equal
                        (Just
                            ( [ ( "jid", "15551234567@s.whatsapp.net" ), ( "stage", "companion_finish" ) ]
                            , [ ( "link_code_pairing_wrapped_key_bundle", Hex.fromBytes (filled 140 6) )
                              , ( "companion_identity_public", Hex.fromBytes (filled 32 5) )
                              , ( "link_code_pairing_ref", Hex.fromBytes (filled 4 7) )
                              ]
                            )
                        )
        ]



-- A PHONE


creds : Creds.Creds
creds =
    case Creds.generate (Drbg.fromSeed (filled 32 42)) of
        Just ( c, _ ) ->
            c

        Nothing ->
            Debug.todo "creds"


{-| The phone's identity key and its pairing key.
-}
phone : { identity : Creds.KeyPair, ephemeral : Creds.KeyPair }
phone =
    case Creds.keyPair (Drbg.fromSeed (filled 32 43)) |> Maybe.andThen (\( identity, d ) -> Creds.keyPair d |> Maybe.map (\( ephemeral, _ ) -> { identity = identity, ephemeral = ephemeral })) of
        Just keys ->
            keys

        Nothing ->
            Debug.todo "phone keys"


{-| Our answer once the phone confirmed `1MN5YX5S` with its keys.
-}
finished : () -> Maybe { advSecret : Bytes.Bytes, bundle : Bytes.Bytes }
finished () =
    Pairing.finish { rounds = 2, code = "1MN5YX5S", creds = creds }
        { random = patterned 32, salt = Hex.toBytes (String.repeat 32 "ab"), iv = patterned 12 }
        { ref = filled 4 7, identity = phone.identity.public, wrapped = Pairing.wrap 2 "1MN5YX5S" { salt = patterned 32, iv = patterned 16 } phone.ephemeral.public }


{-| The phone's side, from the primitives, with the pairing key it unwrapped
from our hello: it opens our bundle and derives the ADV secret.
-}
phoneOpens : { advSecret : Bytes.Bytes, bundle : Bytes.Bytes } -> Bytes.Bytes -> Maybe { plain : Bytes.Bytes, advSecret : Bytes.Bytes }
phoneOpens ours ourKey =
    Curve25519.sharedSecret phone.ephemeral.private ourKey
        |> Maybe.andThen
            (\shared ->
                Crypto.aesGcmDecrypt
                    { key = Crypto.hkdf { salt = slice 0 32 ours.bundle, info = utf8 "link_code_pairing_key_bundle_encryption_key", length = 32 } shared
                    , iv = slice 32 12 ours.bundle
                    , aad = Hex.toBytes ""
                    }
                    (slice 44 (Bytes.width ours.bundle - 44) ours.bundle)
                    |> Maybe.andThen
                        (\plain ->
                            Curve25519.sharedSecret phone.identity.private creds.identity.public
                                |> Maybe.map
                                    (\identityShared ->
                                        { plain = plain
                                        , advSecret = Crypto.hkdf { salt = Hex.toBytes "", info = utf8 "adv_secret", length = 32 } (concat [ shared, identityShared, slice 64 32 plain ])
                                        }
                                    )
                        )
            )


confirmationNode : { ref : Bytes.Bytes, identity : Bytes.Bytes, wrapped : Bytes.Bytes } -> BinaryNode.Node
confirmationNode { ref, identity, wrapped } =
    { tag = "notification"
    , attrs = [ ( "type", "link_code_companion_reg" ) ]
    , content =
        BinaryNode.Nodes
            [ { tag = "link_code_companion_reg"
              , attrs = []
              , content =
                    BinaryNode.Nodes
                        [ { tag = "link_code_pairing_ref", attrs = [], content = BinaryNode.Data ref }
                        , { tag = "primary_identity_pub", attrs = [], content = BinaryNode.Data identity }
                        , { tag = "link_code_pairing_wrapped_primary_ephemeral_pub", attrs = [], content = BinaryNode.Data wrapped }
                        ]
              }
            ]
    }



-- BYTES


patterned : Int -> Bytes.Bytes
patterned n =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map (\i -> Bytes.Encode.unsignedInt8 (modBy 256 (i * 37 + n))) (List.range 0 (n - 1))))


filled : Int -> Int -> Bytes.Bytes
filled n value =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.repeat n (Bytes.Encode.unsignedInt8 value)))


contentHex : BinaryNode.Node -> String
contentHex node =
    case node.content of
        BinaryNode.Data data ->
            Hex.fromBytes data

        BinaryNode.Text text ->
            text

        _ ->
            ""


utf8 : String -> Bytes.Bytes
utf8 text =
    Bytes.Encode.encode (Bytes.Encode.string text)


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length data =
    Hex.toBytes (String.slice (offset * 2) ((offset + length) * 2) (Hex.fromBytes data))
