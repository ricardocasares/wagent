module WhatsApp.Creds exposing (Code, Creds, KeyPair, generate, keyPair)

{-| The keys a linked device is born with.
-}

import Bytes
import Bytes.Decode
import Bytes.Encode as Encode
import Curve25519
import Drbg


type alias KeyPair =
    { public : Bytes.Bytes, private : Bytes.Bytes }


type alias Creds =
    { noise : KeyPair
    , identity : KeyPair
    , signedPreKey : { id : Int, keys : KeyPair, signature : Bytes.Bytes }
    , registrationId : Int
    , advSecret : Bytes.Bytes
    , nextPreKeyId : Int
    , pairing : KeyPair
    , code : Maybe Code
    }


{-| The pairing code we asked the phone behind `jid` to confirm, kept until
the device is linked.
-}
type alias Code =
    { text : String, jid : String }


{-| A fresh key pair.
-}
keyPair : Drbg.Drbg -> Maybe ( KeyPair, Drbg.Drbg )
keyPair drbg =
    let
        ( private, next ) =
            Drbg.bytes 32 drbg
    in
    Curve25519.publicKey private
        |> Maybe.map (\public -> ( { public = public, private = private }, next ))


{-| A fresh set of credentials: noise and identity keys, a signed pre-key
(signed over its `0x05`-prefixed public key), a 14-bit registration id, the
ADV secret and the ephemeral key pair for linking with a pairing code.
-}
generate : Drbg.Drbg -> Maybe ( Creds, Drbg.Drbg )
generate drbg0 =
    keyPair drbg0
        |> Maybe.andThen
            (\( noise, drbg1 ) ->
                keyPair drbg1
                    |> Maybe.andThen
                        (\( identity, drbg2 ) ->
                            keyPair drbg2
                                |> Maybe.andThen
                                    (\( preKey, drbg3 ) ->
                                        let
                                            ( random, drbg4 ) =
                                                Drbg.bytes 64 drbg3

                                            ( advSecret, drbg5 ) =
                                                Drbg.bytes 32 drbg4

                                            ( idBytes, drbg6 ) =
                                                Drbg.bytes 2 drbg5

                                            message =
                                                Encode.encode (Encode.sequence [ Encode.unsignedInt8 5, Encode.bytes preKey.public ])
                                        in
                                        Maybe.map3
                                            (\signature registrationId ( pairing, drbg7 ) ->
                                                ( { noise = noise
                                                  , identity = identity
                                                  , signedPreKey = { id = 1, keys = preKey, signature = signature }
                                                  , registrationId = registrationId
                                                  , advSecret = advSecret
                                                  , nextPreKeyId = 1
                                                  , pairing = pairing
                                                  , code = Nothing
                                                  }
                                                , drbg7
                                                )
                                            )
                                            (Curve25519.sign { private = identity.private, message = message, random = random })
                                            (Bytes.Decode.decode (Bytes.Decode.map (\n -> modBy 0x4000 n) (Bytes.Decode.unsignedInt16 Bytes.BE)) idBytes)
                                            (keyPair drbg6)
                                    )
                        )
            )
