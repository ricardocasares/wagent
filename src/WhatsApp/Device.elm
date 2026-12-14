module WhatsApp.Device exposing
    ( Device(..), Account
    , creds, encode, decoder
    )

{-| This browser as a WhatsApp companion device: fresh keys waiting to be
linked, or linked to an account.

@docs Device, Account
@docs creds, encode, decoder

-}

import Base64
import Bytes
import Json.Decode as Decode
import Json.Encode as Encode
import WhatsApp.Creds as Creds


type Device
    = Unpaired Creds.Creds
    | Paired Creds.Creds Account


{-| What the phone told us when it linked this device: our JIDs and the
account-signed identity we present to other devices.
-}
type alias Account =
    { jid : String
    , lid : Maybe String
    , name : Maybe String
    , platform : Maybe String
    , details : Bytes.Bytes
    , signatureKey : Bytes.Bytes
    , signature : Bytes.Bytes
    , deviceSignature : Bytes.Bytes
    , keyIndex : Int
    }


creds : Device -> Creds.Creds
creds device =
    case device of
        Unpaired c ->
            c

        Paired c _ ->
            c



-- STORAGE


encode : Device -> Encode.Value
encode device =
    case device of
        Unpaired c ->
            Encode.object [ ( "creds", encodeCreds c ) ]

        Paired c account ->
            Encode.object [ ( "creds", encodeCreds c ), ( "account", encodeAccount account ) ]


decoder : Decode.Decoder Device
decoder =
    Decode.map2
        (\c account ->
            case account of
                Just a ->
                    Paired c a

                Nothing ->
                    Unpaired c
        )
        (Decode.field "creds" credsDecoder)
        (Decode.maybe (Decode.field "account" accountDecoder))


encodeCreds : Creds.Creds -> Encode.Value
encodeCreds c =
    Encode.object
        [ ( "noise", encodeKeyPair c.noise )
        , ( "identity", encodeKeyPair c.identity )
        , ( "signedPreKey"
          , Encode.object
                [ ( "id", Encode.int c.signedPreKey.id )
                , ( "keys", encodeKeyPair c.signedPreKey.keys )
                , ( "signature", bytes c.signedPreKey.signature )
                ]
          )
        , ( "registrationId", Encode.int c.registrationId )
        , ( "advSecret", bytes c.advSecret )
        , ( "nextPreKeyId", Encode.int c.nextPreKeyId )
        ]


credsDecoder : Decode.Decoder Creds.Creds
credsDecoder =
    Decode.map6 Creds.Creds
        (Decode.field "noise" keyPairDecoder)
        (Decode.field "identity" keyPairDecoder)
        (Decode.field "signedPreKey"
            (Decode.map3 (\id keys signature -> { id = id, keys = keys, signature = signature })
                (Decode.field "id" Decode.int)
                (Decode.field "keys" keyPairDecoder)
                (Decode.field "signature" bytesDecoder)
            )
        )
        (Decode.field "registrationId" Decode.int)
        (Decode.field "advSecret" bytesDecoder)
        (Decode.field "nextPreKeyId" Decode.int)


encodeAccount : Account -> Encode.Value
encodeAccount a =
    Encode.object
        ([ ( "jid", Encode.string a.jid )
         , ( "details", bytes a.details )
         , ( "signatureKey", bytes a.signatureKey )
         , ( "signature", bytes a.signature )
         , ( "deviceSignature", bytes a.deviceSignature )
         , ( "keyIndex", Encode.int a.keyIndex )
         ]
            ++ List.filterMap identity
                [ Maybe.map (\v -> ( "lid", Encode.string v )) a.lid
                , Maybe.map (\v -> ( "name", Encode.string v )) a.name
                , Maybe.map (\v -> ( "platform", Encode.string v )) a.platform
                ]
        )


accountDecoder : Decode.Decoder Account
accountDecoder =
    Decode.map8 (\jid lid name platform details signatureKey signature ( deviceSignature, keyIndex ) -> Account jid lid name platform details signatureKey signature deviceSignature keyIndex)
        (Decode.field "jid" Decode.string)
        (Decode.maybe (Decode.field "lid" Decode.string))
        (Decode.maybe (Decode.field "name" Decode.string))
        (Decode.maybe (Decode.field "platform" Decode.string))
        (Decode.field "details" bytesDecoder)
        (Decode.field "signatureKey" bytesDecoder)
        (Decode.field "signature" bytesDecoder)
        (Decode.map2 Tuple.pair (Decode.field "deviceSignature" bytesDecoder) (Decode.field "keyIndex" Decode.int))


encodeKeyPair : Creds.KeyPair -> Encode.Value
encodeKeyPair k =
    Encode.object [ ( "public", bytes k.public ), ( "private", bytes k.private ) ]


keyPairDecoder : Decode.Decoder Creds.KeyPair
keyPairDecoder =
    Decode.map2 Creds.KeyPair (Decode.field "public" bytesDecoder) (Decode.field "private" bytesDecoder)


bytes : Bytes.Bytes -> Encode.Value
bytes =
    Base64.fromBytes >> Encode.string


bytesDecoder : Decode.Decoder Bytes.Bytes
bytesDecoder =
    Decode.string
        |> Decode.andThen
            (\s ->
                case Base64.toBytes s of
                    Just b ->
                        Decode.succeed b

                    Nothing ->
                        Decode.fail "invalid base64"
            )
