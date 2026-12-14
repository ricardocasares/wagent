module WhatsApp.Noise exposing
    ( Handshake, start, clientHello, finish, Error(..)
    , Transport, encrypt, decrypt
    , header, root
    )

{-| WhatsApp's Noise handshake (`Noise_XX_25519_AESGCM_SHA256`), initiator
side, and the transport it yields.

@docs Handshake, start, clientHello, finish, Error
@docs Transport, encrypt, decrypt
@docs header, root

-}

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode as Encode
import Crypto
import Curve25519
import WhatsApp.Creds as Creds
import WhatsApp.Proto as Proto


{-| The intro header that prefixes the first frame and the handshake hash.
-}
header : Bytes.Bytes
header =
    bytes [ 87, 65, 6, 3 ]


protocolName : Bytes.Bytes
protocolName =
    Encode.encode (Encode.string "Noise_XX_25519_AESGCM_SHA256\u{0000}\u{0000}\u{0000}\u{0000}")


{-| `WhatsAppLongTerm1`, the root that signs the server's intermediate
certificate.
-}
root : Bytes.Bytes
root =
    bytes
        [ 0x14
        , 0x23
        , 0x75
        , 0x57
        , 0x4D
        , 0x0A
        , 0x58
        , 0x71
        , 0x66
        , 0xAA
        , 0xE7
        , 0x1E
        , 0xBE
        , 0x51
        , 0x64
        , 0x37
        , 0xC4
        , 0xA2
        , 0x8B
        , 0x73
        , 0xE3
        , 0x69
        , 0x5C
        , 0x6C
        , 0xE1
        , 0xF7
        , 0xF9
        , 0x54
        , 0x5D
        , 0xA8
        , 0xEE
        , 0x6B
        ]


type Error
    = InvalidServerHello
    | DecryptionFailed
    | InvalidCertificate
    | CertificateSignature
    | CertificateIssuer
    | CertificateKeyMismatch


{-| The handshake after the client hello: the ephemeral key and the hash so far.
-}
type Handshake
    = Handshake { ephemeral : Creds.KeyPair, hash : Bytes.Bytes }


{-| Symmetric state once a key has been mixed in.
-}
type alias Symmetric =
    { hash : Bytes.Bytes, chainKey : Bytes.Bytes, key : Bytes.Bytes, counter : Int }


start : Creds.KeyPair -> Handshake
start ephemeral =
    Handshake
        { ephemeral = ephemeral
        , hash = mixHash (mixHash protocolName header) ephemeral.public
        }


clientHello : Handshake -> Bytes.Bytes
clientHello (Handshake { ephemeral }) =
    Proto.clientHello ephemeral.public


{-| Processes the server hello (checking the certificate chain) and answers
with the client finish carrying our static key and `payload`.
-}
finish : { static : Creds.KeyPair, payload : Bytes.Bytes, root : Bytes.Bytes } -> Bytes.Bytes -> Handshake -> Result Error ( Bytes.Bytes, Transport )
finish ours serverHello (Handshake { ephemeral, hash }) =
    let
        static =
            ours.static
    in
    Proto.serverHello serverHello
        |> Result.fromMaybe InvalidServerHello
        |> Result.andThen
            (\hello ->
                agree ephemeral.private hello.ephemeral
                    |> Result.map (mixKey { hash = mixHash hash hello.ephemeral, chainKey = protocolName, key = empty, counter = 0 })
                    |> Result.andThen (decryptAndHash hello.static)
                    |> Result.andThen
                        (\( serverStatic, s1 ) ->
                            agree ephemeral.private serverStatic
                                |> Result.map (mixKey s1)
                                |> Result.andThen (decryptAndHash hello.payload)
                                |> Result.andThen
                                    (\( chain, s2 ) ->
                                        verifyChain ours.root chain serverStatic
                                            |> Result.andThen (\_ -> encryptAndHash static.public s2)
                                    )
                        )
                    |> Result.andThen
                        (\( encryptedStatic, s3 ) ->
                            agree static.private hello.ephemeral
                                |> Result.map (mixKey s3)
                                |> Result.andThen (encryptAndHash ours.payload)
                                |> Result.map
                                    (\( encryptedPayload, s4 ) ->
                                        ( Proto.clientFinish { static = encryptedStatic, payload = encryptedPayload }
                                        , split s4
                                        )
                                    )
                        )
            )


agree : Bytes.Bytes -> Bytes.Bytes -> Result Error Bytes.Bytes
agree private public =
    if Bytes.width public /= 32 then
        Err InvalidServerHello

    else
        Curve25519.sharedSecret private public |> Result.fromMaybe InvalidServerHello


mixHash : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
mixHash hash data =
    Crypto.sha256 (concat [ hash, data ])


mixKey : Symmetric -> Bytes.Bytes -> Symmetric
mixKey state material =
    let
        output =
            Crypto.hkdf { salt = state.chainKey, info = empty, length = 64 } material
    in
    { state | chainKey = slice 0 32 output, key = slice 32 32 output, counter = 0 }


encryptAndHash : Bytes.Bytes -> Symmetric -> Result Error ( Bytes.Bytes, Symmetric )
encryptAndHash plaintext state =
    Crypto.aesGcmEncrypt { key = state.key, iv = nonce state.counter, aad = state.hash } plaintext
        |> Result.fromMaybe DecryptionFailed
        |> Result.map
            (\ciphertext ->
                ( ciphertext, { state | hash = mixHash state.hash ciphertext, counter = state.counter + 1 } )
            )


decryptAndHash : Bytes.Bytes -> Symmetric -> Result Error ( Bytes.Bytes, Symmetric )
decryptAndHash ciphertext state =
    Crypto.aesGcmDecrypt { key = state.key, iv = nonce state.counter, aad = state.hash } ciphertext
        |> Result.fromMaybe DecryptionFailed
        |> Result.map
            (\plaintext ->
                ( plaintext, { state | hash = mixHash state.hash ciphertext, counter = state.counter + 1 } )
            )


split : Symmetric -> Transport
split state =
    let
        output =
            Crypto.hkdf { salt = state.chainKey, info = empty, length = 64 } empty
    in
    Transport { write = slice 0 32 output, read = slice 32 32 output, writeCounter = 0, readCounter = 0 }


{-| The root signs the intermediate, the intermediate signs the leaf, and the
leaf certifies the server's static key.
-}
verifyChain : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes -> Result Error ()
verifyChain rootKey chain serverStatic =
    case Proto.certChain chain of
        Just { leaf, intermediate } ->
            case ( Proto.certificateDetails intermediate.details, Proto.certificateDetails leaf.details ) of
                ( Just intermediateDetails, Just leafDetails ) ->
                    case intermediateDetails.key of
                        Just intermediateKey ->
                            if not (Curve25519.verify { public = rootKey, message = intermediate.details, signature = intermediate.signature }) then
                                Err CertificateSignature

                            else if intermediateDetails.issuerSerial /= 0 then
                                Err CertificateIssuer

                            else if not (Curve25519.verify { public = intermediateKey, message = leaf.details, signature = leaf.signature }) then
                                Err CertificateSignature

                            else if leafDetails.issuerSerial /= intermediateDetails.serial then
                                Err CertificateIssuer

                            else if Maybe.map Base64.fromBytes leafDetails.key /= Just (Base64.fromBytes serverStatic) then
                                Err CertificateKeyMismatch

                            else
                                Ok ()

                        Nothing ->
                            Err InvalidCertificate

                _ ->
                    Err InvalidCertificate

        Nothing ->
            Err InvalidCertificate



-- TRANSPORT


{-| Keys and counters for frames after the handshake.
-}
type Transport
    = Transport { write : Bytes.Bytes, read : Bytes.Bytes, writeCounter : Int, readCounter : Int }


encrypt : Bytes.Bytes -> Transport -> Maybe ( Bytes.Bytes, Transport )
encrypt plaintext (Transport t) =
    Crypto.aesGcmEncrypt { key = t.write, iv = nonce t.writeCounter, aad = empty } plaintext
        |> Maybe.map (\ciphertext -> ( ciphertext, Transport { t | writeCounter = t.writeCounter + 1 } ))


decrypt : Bytes.Bytes -> Transport -> Maybe ( Bytes.Bytes, Transport )
decrypt ciphertext (Transport t) =
    Crypto.aesGcmDecrypt { key = t.read, iv = nonce t.readCounter, aad = empty } ciphertext
        |> Maybe.map (\plaintext -> ( plaintext, Transport { t | readCounter = t.readCounter + 1 } ))



-- BYTES


{-| 12-byte IV: 8 zero bytes and the counter, big endian.
-}
nonce : Int -> Bytes.Bytes
nonce counter =
    Encode.encode (Encode.sequence [ Encode.unsignedInt32 Bytes.BE 0, Encode.unsignedInt32 Bytes.BE 0, Encode.unsignedInt32 Bytes.BE counter ])


empty : Bytes.Bytes
empty =
    concat []


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Encode.encode (Encode.sequence (List.map Encode.bytes parts))


bytes : List Int -> Bytes.Bytes
bytes list =
    Encode.encode (Encode.sequence (List.map Encode.unsignedInt8 list))


slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length data =
    let
        decoder =
            Bytes.Decode.bytes offset |> Bytes.Decode.andThen (\_ -> Bytes.Decode.bytes length)
    in
    Bytes.Decode.decode decoder data |> Maybe.withDefault empty
