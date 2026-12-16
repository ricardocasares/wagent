module WhatsApp.Proto exposing
    ( ServerHello, serverHello, clientHello, clientFinish
    , Certificate, certChain, CertificateDetails, certificateDetails
    , registrationPayload, loginPayload, version
    , DeviceIdentityHmac, deviceIdentityHmac, SignedDeviceIdentity, signedDeviceIdentity, DeviceIdentity, deviceIdentity, encodeSignedDeviceIdentity
    )

{-| The protobuf messages of the WhatsApp handshake (`WAProto.proto`): only the
fields this client reads or writes.

@docs ServerHello, serverHello, clientHello, clientFinish
@docs Certificate, certChain, CertificateDetails, certificateDetails
@docs registrationPayload, loginPayload, version
@docs DeviceIdentityHmac, deviceIdentityHmac, SignedDeviceIdentity, signedDeviceIdentity, DeviceIdentity, deviceIdentity, encodeSignedDeviceIdentity

-}

import Bytes
import Bytes.Encode
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode
import Protobuf.Types.Int64 as Int64
import WhatsApp.Creds as Creds



-- HANDSHAKE


clientHello : Bytes.Bytes -> Bytes.Bytes
clientHello ephemeral =
    Encode.encode (Encode.message [ ( 2, Encode.message [ ( 1, Encode.bytes ephemeral ) ] ) ])


clientFinish : { static : Bytes.Bytes, payload : Bytes.Bytes } -> Bytes.Bytes
clientFinish { static, payload } =
    Encode.encode
        (Encode.message
            [ ( 4, Encode.message [ ( 1, Encode.bytes static ), ( 2, Encode.bytes payload ) ] ) ]
        )


type alias ServerHello =
    { ephemeral : Bytes.Bytes, static : Bytes.Bytes, payload : Bytes.Bytes }


{-| A `HandshakeMessage` carrying a complete `ServerHello`.
-}
serverHello : Bytes.Bytes -> Maybe ServerHello
serverHello bytes =
    let
        hello =
            Decode.message { ephemeral = Nothing, static = Nothing, payload = Nothing }
                [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | ephemeral = v })
                , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | static = v })
                , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | payload = v })
                ]

        message =
            Decode.message Nothing [ Decode.optional 3 (Decode.map Just hello) always ]
    in
    case Decode.decode message bytes of
        Just (Just { ephemeral, static, payload }) ->
            Maybe.map3 ServerHello ephemeral static payload

        _ ->
            Nothing



-- CERTIFICATES


type alias Certificate =
    { details : Bytes.Bytes, signature : Bytes.Bytes }


{-| The `CertChain` the server sends in its hello: leaf and intermediate.
-}
certChain : Bytes.Bytes -> Maybe { leaf : Certificate, intermediate : Certificate }
certChain bytes =
    let
        certificate =
            Decode.message { details = Nothing, signature = Nothing }
                [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | details = v })
                , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | signature = v })
                ]

        complete c =
            Maybe.map2 Certificate c.details c.signature

        chain =
            Decode.message { leaf = Nothing, intermediate = Nothing }
                [ Decode.optional 1 (Decode.map (Just >> Maybe.andThen complete) certificate) (\v r -> { r | leaf = v })
                , Decode.optional 2 (Decode.map (Just >> Maybe.andThen complete) certificate) (\v r -> { r | intermediate = v })
                ]
    in
    Decode.decode chain bytes
        |> Maybe.andThen (\c -> Maybe.map2 (\leaf intermediate -> { leaf = leaf, intermediate = intermediate }) c.leaf c.intermediate)


{-| Missing serials are 0, as in proto2.
-}
type alias CertificateDetails =
    { serial : Int, issuerSerial : Int, key : Maybe Bytes.Bytes }


certificateDetails : Bytes.Bytes -> Maybe CertificateDetails
certificateDetails =
    Decode.decode
        (Decode.message { serial = 0, issuerSerial = 0, key = Nothing }
            [ Decode.optional 1 Decode.uint32 (\v r -> { r | serial = v })
            , Decode.optional 2 Decode.uint32 (\v r -> { r | issuerSerial = v })
            , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | key = v })
            ]
        )



-- CLIENT PAYLOAD


{-| The WhatsApp Web version advertised in the handshake.
-}
version : { primary : Int, secondary : Int, tertiary : Int }
version =
    { primary = 2, secondary = 3000, tertiary = 1052855845 }


{-| MD5 of `"2.3000.1052855845"`, the dotted `version`. Update both together.
-}
buildHash : Bytes.Bytes
buildHash =
    hexBytes "8194d4d2458c7ae4dcac47db64601509"


{-| The `ClientPayload` a new companion sends to register its keys and get
QR refs.
-}
registrationPayload : Creds.Creds -> Bytes.Bytes
registrationPayload creds =
    Encode.encode
        (Encode.message
            (basePayload
                ++ [ ( 3, Encode.bool False )
                   , ( 19
                     , Encode.message
                        [ ( 1, Encode.bytes (bigEndian 4 creds.registrationId) )
                        , ( 2, Encode.bytes (bigEndian 1 5) )
                        , ( 3, Encode.bytes creds.identity.public )
                        , ( 4, Encode.bytes (bigEndian 3 creds.signedPreKey.id) )
                        , ( 5, Encode.bytes creds.signedPreKey.keys.public )
                        , ( 6, Encode.bytes creds.signedPreKey.signature )
                        , ( 7, Encode.bytes buildHash )
                        , ( 8, Encode.bytes (Encode.encode deviceProps) )
                        ]
                     )
                   , ( 33, Encode.bool False )
                   ]
            )
        )


{-| The `ClientPayload` a linked device logs in with: its phone number and
device id, from its JID.
-}
loginPayload : { user : Int, device : Int } -> Bytes.Bytes
loginPayload { user, device } =
    let
        high =
            floor (toFloat user / 4294967296)
    in
    Encode.encode
        (Encode.message
            (basePayload
                ++ [ ( 1, Encode.uint64 (Int64.fromInts high (user - high * 4294967296)) )
                   , ( 3, Encode.bool True )
                   , ( 18, Encode.uint32 device )
                   , ( 33, Encode.bool True )
                   , ( 41, Encode.bool False )
                   ]
            )
        )


basePayload : List ( Int, Encode.Encoder )
basePayload =
    [ ( 5, userAgent )
    , ( 6, Encode.message [ ( 4, Encode.int32 webBrowser ) ] )
    , ( 12, Encode.int32 wifiUnknown )
    , ( 13, Encode.int32 userActivated )
    ]


userAgent : Encode.Encoder
userAgent =
    Encode.message
        [ ( 1, Encode.int32 web )
        , ( 2, appVersion version )
        , ( 3, Encode.string "000" )
        , ( 4, Encode.string "000" )
        , ( 5, Encode.string "0.1" )
        , ( 7, Encode.string "Desktop" )
        , ( 8, Encode.string "0.1" )
        , ( 10, Encode.int32 release )
        , ( 11, Encode.string "en" )
        , ( 12, Encode.string "US" )
        ]


{-| What the phone lists under "Linked devices": `os` is the device name.
-}
deviceProps : Encode.Encoder
deviceProps =
    Encode.message
        [ ( 1, Encode.string "Wagent" )
        , ( 2, appVersion { primary = 10, secondary = 15, tertiary = 7 } )
        , ( 3, Encode.int32 chrome )
        , ( 4, Encode.bool False )
        , ( 5
          , Encode.message
                [ ( 3, Encode.uint32 10240 )
                , ( 4, Encode.bool True )
                , ( 6, Encode.bool False )
                , ( 7, Encode.bool True )
                , ( 8, Encode.bool True )
                , ( 9, Encode.bool True )
                , ( 10, Encode.bool True )
                , ( 11, Encode.bool True )
                , ( 12, Encode.bool True )
                , ( 14, Encode.bool True )
                , ( 15, Encode.bool False )
                ]
          )
        ]


appVersion : { primary : Int, secondary : Int, tertiary : Int } -> Encode.Encoder
appVersion v =
    Encode.message
        [ ( 1, Encode.uint32 v.primary )
        , ( 2, Encode.uint32 v.secondary )
        , ( 3, Encode.uint32 v.tertiary )
        ]



-- DEVICE IDENTITY (ADV)


type alias DeviceIdentityHmac =
    { details : Bytes.Bytes, hmac : Bytes.Bytes, hosted : Bool }


{-| The `ADVSignedDeviceIdentityHMAC` in `<pair-success>`.
-}
deviceIdentityHmac : Bytes.Bytes -> Maybe DeviceIdentityHmac
deviceIdentityHmac =
    Decode.decode
        (Decode.message { details = Nothing, hmac = Nothing, hosted = False }
            [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | details = v })
            , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | hmac = v })
            , Decode.optional 3 Decode.int32 (\v r -> { r | hosted = v == hosted })
            ]
        )
        >> Maybe.andThen (\r -> Maybe.map2 (\d h -> DeviceIdentityHmac d h r.hosted) r.details r.hmac)


type alias SignedDeviceIdentity =
    { details : Bytes.Bytes, accountSignatureKey : Bytes.Bytes, accountSignature : Bytes.Bytes }


signedDeviceIdentity : Bytes.Bytes -> Maybe SignedDeviceIdentity
signedDeviceIdentity =
    Decode.decode
        (Decode.message { details = Nothing, key = Nothing, signature = Nothing }
            [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | details = v })
            , Decode.optional 2 (Decode.map Just Decode.bytes) (\v r -> { r | key = v })
            , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | signature = v })
            ]
        )
        >> Maybe.andThen (\r -> Maybe.map3 SignedDeviceIdentity r.details r.key r.signature)


type alias DeviceIdentity =
    { keyIndex : Int, hosted : Bool }


deviceIdentity : Bytes.Bytes -> Maybe DeviceIdentity
deviceIdentity =
    Decode.decode
        (Decode.message { keyIndex = 0, hosted = False }
            [ Decode.optional 3 Decode.uint32 (\v r -> { r | keyIndex = v })
            , Decode.optional 5 Decode.int32 (\v r -> { r | hosted = v == hosted })
            ]
        )


{-| `ADVSignedDeviceIdentity` as we present it: without the account key when
answering the phone, with it when sending messages.
-}
encodeSignedDeviceIdentity : { details : Bytes.Bytes, accountSignatureKey : Maybe Bytes.Bytes, accountSignature : Bytes.Bytes, deviceSignature : Bytes.Bytes } -> Bytes.Bytes
encodeSignedDeviceIdentity identity =
    Encode.encode
        (Encode.message
            ([ ( 1, Encode.bytes identity.details )
             , ( 3, Encode.bytes identity.accountSignature )
             , ( 4, Encode.bytes identity.deviceSignature )
             ]
                ++ (identity.accountSignatureKey |> Maybe.map (\k -> [ ( 2, Encode.bytes k ) ]) |> Maybe.withDefault [])
            )
        )



-- ENUMS


hosted : Int
hosted =
    1


web : Int
web =
    14


release : Int
release =
    0


webBrowser : Int
webBrowser =
    0


wifiUnknown : Int
wifiUnknown =
    1


userActivated : Int
userActivated =
    1


chrome : Int
chrome =
    1



-- BYTES


bigEndian : Int -> Int -> Bytes.Bytes
bigEndian width n =
    List.range 0 (width - 1)
        |> List.reverse
        |> List.map (\i -> Bytes.Encode.unsignedInt8 (modBy 256 (n // (256 ^ i))))
        |> Bytes.Encode.sequence
        |> Bytes.Encode.encode


hexBytes : String -> Bytes.Bytes
hexBytes hex =
    let
        digit c =
            String.indexes (String.fromChar c) "0123456789abcdef" |> List.head |> Maybe.withDefault 0

        go chars acc =
            case chars of
                a :: b :: rest ->
                    go rest (Bytes.Encode.unsignedInt8 (digit a * 16 + digit b) :: acc)

                _ ->
                    List.reverse acc
    in
    Bytes.Encode.encode (Bytes.Encode.sequence (go (String.toList hex) []))
