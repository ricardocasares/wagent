module WhatsApp.Pairing exposing
    ( Confirmation
    , jid, code, wrap, unwrap, hello, confirmation, finish, finishNode
    )

{-| Linking with a pairing code instead of a QR: the user gives the phone
number of their account, we ask that phone to show a "link a new device"
prompt, and the user types there the 8-character code we show.

    hello   : salt(32) || iv(16) || AES-CTR(PBKDF2(code, salt), iv, our pairing public key)
    confirm : the phone's identity key and its pairing key, wrapped the same way
    finish  : shared = X25519(our pairing key, the phone's)
              bundle = salt(32) || iv(12) || AES-GCM(HKDF(shared, salt), our identity || its identity || random)
              ADV secret = HKDF(shared || X25519(our identity, its identity) || random, "adv_secret")

The new ADV secret is what the phone's `<pair-success>` is authenticated
with.

@docs Confirmation
@docs jid, code, wrap, unwrap, hello, confirmation, finish, finishNode

-}

import Bitwise
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Curve25519
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Creds as Creds
import WhatsApp.Jid as Jid


{-| The JID of the account behind a phone number, ignoring `+`, spaces and
dashes. Not a number without digits.
-}
jid : String -> Maybe String
jid phone =
    case String.filter Char.isDigit phone of
        "" ->
            Nothing

        digits ->
            Just (digits ++ "@s.whatsapp.net")


{-| Five random bytes as eight characters of Crockford's base32 without `0`,
`I`, `O` and `U`, as WhatsApp prints codes.
-}
code : Bytes.Bytes -> String
code random =
    let
        alphabet =
            "123456789ABCDEFGHJKLMNPQRSTVWXYZ"

        char i =
            String.slice i (i + 1) alphabet

        step byte ( value, bits, out ) =
            let
                go v b o =
                    if b >= 5 then
                        go v (b - 5) (o ++ char (Bitwise.and 31 (Bitwise.shiftRightZfBy (b - 5) v)))

                    else
                        ( Bitwise.and v (Bitwise.shiftLeftBy b 1 - 1), b, o )
            in
            go (Bitwise.or (Bitwise.shiftLeftBy 8 value) byte) (bits + 8) out

        ( rest, remaining, encoded ) =
            List.foldl step ( 0, 0, "" ) (byteList random)
    in
    if remaining > 0 then
        encoded ++ char (Bitwise.and 31 (Bitwise.shiftLeftBy (5 - remaining) rest))

    else
        encoded


{-| The key a pairing code wraps with: PBKDF2-HMAC-SHA256 of the code, with
as many `rounds` as the server's clients use (`Client.whatsApp`).
-}
key : Int -> String -> Bytes.Bytes -> Bytes.Bytes
key rounds pairingCode salt =
    Crypto.pbkdf2Sha256 { salt = salt, iterations = rounds, length = 32 } (Bytes.Encode.encode (Bytes.Encode.string pairingCode))


{-| `salt(32) || iv(16) || AES-CTR(key, iv, public key)`.
-}
wrap : Int -> String -> { salt : Bytes.Bytes, iv : Bytes.Bytes } -> Bytes.Bytes -> Bytes.Bytes
wrap rounds pairingCode { salt, iv } public =
    Crypto.aesCtr { key = key rounds pairingCode salt, iv = iv } public
        |> Maybe.map (\body -> concat [ salt, iv, body ])
        |> Maybe.withDefault empty


{-| What `wrap` wrapped, if it has the right shape. A wrong code gives other
bytes, not an error.
-}
unwrap : Int -> String -> Bytes.Bytes -> Maybe Bytes.Bytes
unwrap rounds pairingCode wrapped =
    case ( slice 0 32 wrapped, slice 32 16 wrapped, slice 48 32 wrapped ) of
        ( Just salt, Just iv, Just body ) ->
            Crypto.aesCtr { key = key rounds pairingCode salt, iv = iv } body

        _ ->
            Nothing


{-| The `companion_hello` that makes the phone show the prompt: our wrapped
pairing key, our noise key (how the server knows us) and what we are.
-}
hello : { id : String, jid : String, wrapped : Bytes.Bytes, noise : Bytes.Bytes } -> BinaryNode.Node
hello r =
    iq r.id
        [ { tag = "link_code_companion_reg"
          , attrs = [ ( "jid", r.jid ), ( "stage", "companion_hello" ), ( "should_show_push_notification", "true" ) ]
          , content =
                BinaryNode.Nodes
                    [ leaf "link_code_pairing_wrapped_companion_ephemeral_pub" r.wrapped
                    , leaf "companion_server_auth_key_pub" r.noise
                    , textLeaf "companion_platform_id" "1"
                    , textLeaf "companion_platform_display" "Chrome (Wagent)"
                    , textLeaf "link_code_pairing_nonce" "0"
                    ]
          }
        ]


{-| The phone confirmed the code (`<notification type="link_code_companion_reg">`):
the reference to answer to, its identity key and its wrapped pairing key.
-}
type alias Confirmation =
    { ref : Bytes.Bytes, identity : Bytes.Bytes, wrapped : Bytes.Bytes }


confirmation : BinaryNode.Node -> Maybe Confirmation
confirmation node =
    let
        part tag =
            BinaryNode.child "link_code_companion_reg" node
                |> Maybe.andThen (BinaryNode.child tag)
                |> Maybe.andThen
                    (\n ->
                        case n.content of
                            BinaryNode.Data data ->
                                Just data

                            BinaryNode.Text text ->
                                Just (Bytes.Encode.encode (Bytes.Encode.string text))

                            _ ->
                                Nothing
                    )
    in
    Maybe.map3 Confirmation
        (part "link_code_pairing_ref")
        (part "primary_identity_pub")
        (part "link_code_pairing_wrapped_primary_ephemeral_pub")


{-| Our answer to the phone: the key bundle it checks (our identity, its
identity and 32 random bytes, encrypted under our shared pairing secret) and
the ADV secret both sides now share. `fresh` holds 32 random bytes, a 32-byte
salt and a 12-byte IV.
-}
finish : { rounds : Int, code : String, creds : Creds.Creds } -> { random : Bytes.Bytes, salt : Bytes.Bytes, iv : Bytes.Bytes } -> Confirmation -> Maybe { advSecret : Bytes.Bytes, bundle : Bytes.Bytes }
finish linking fresh confirmed =
    let
        creds =
            linking.creds
    in
    unwrap linking.rounds linking.code confirmed.wrapped
        |> Maybe.andThen (Curve25519.sharedSecret creds.pairing.private)
        |> Maybe.andThen
            (\shared ->
                Maybe.map2
                    (\encrypted identityShared ->
                        { advSecret = Crypto.hkdf { salt = empty, info = string "adv_secret", length = 32 } (concat [ shared, identityShared, fresh.random ])
                        , bundle = concat [ fresh.salt, fresh.iv, encrypted ]
                        }
                    )
                    (Crypto.aesGcmEncrypt
                        { key = Crypto.hkdf { salt = fresh.salt, info = string "link_code_pairing_key_bundle_encryption_key", length = 32 } shared
                        , iv = fresh.iv
                        , aad = empty
                        }
                        (concat [ creds.identity.public, confirmed.identity, fresh.random ])
                    )
                    (Curve25519.sharedSecret creds.identity.private confirmed.identity)
            )


{-| The `companion_finish` stanza that carries the bundle.
-}
finishNode : { id : String, jid : String, identity : Bytes.Bytes, bundle : Bytes.Bytes, ref : Bytes.Bytes } -> BinaryNode.Node
finishNode r =
    iq r.id
        [ { tag = "link_code_companion_reg"
          , attrs = [ ( "jid", r.jid ), ( "stage", "companion_finish" ) ]
          , content =
                BinaryNode.Nodes
                    [ leaf "link_code_pairing_wrapped_key_bundle" r.bundle
                    , leaf "companion_identity_public" r.identity
                    , leaf "link_code_pairing_ref" r.ref
                    ]
          }
        ]



-- HELPERS


iq : String -> List BinaryNode.Node -> BinaryNode.Node
iq id children =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", "set" ), ( "xmlns", "md" ) ]
    , content = BinaryNode.Nodes children
    }


leaf : String -> Bytes.Bytes -> BinaryNode.Node
leaf tag content =
    { tag = tag, attrs = [], content = BinaryNode.Data content }


textLeaf : String -> String -> BinaryNode.Node
textLeaf tag text =
    { tag = tag, attrs = [], content = BinaryNode.Text text }


byteList : Bytes.Bytes -> List Int
byteList data =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width data, [] )
            (\( n, acc ) ->
                if n <= 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done (List.reverse acc))

                else
                    Bytes.Decode.map (\b -> Bytes.Decode.Loop ( n - 1, b :: acc )) Bytes.Decode.unsignedInt8
            )
        )
        data
        |> Maybe.withDefault []


slice : Int -> Int -> Bytes.Bytes -> Maybe Bytes.Bytes
slice offset length data =
    Bytes.Decode.decode (Bytes.Decode.bytes offset |> Bytes.Decode.andThen (\_ -> Bytes.Decode.bytes length)) data


string : String -> Bytes.Bytes
string s =
    Bytes.Encode.encode (Bytes.Encode.string s)


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


empty : Bytes.Bytes
empty =
    concat []
