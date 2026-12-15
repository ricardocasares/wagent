module MediaCryptoTest exposing (suite)

{-| robotina's media encryption vectors (`fixtures/media-crypto.ts`, made with
Node's crypto), plus decryption failures and URLs.
-}

import Bytes
import Bytes.Encode
import Expect
import Hex
import Test
import WhatsApp.MediaCrypto as MediaCrypto


suite : Test.Test
suite =
    Test.describe "WhatsApp.MediaCrypto"
        [ Test.describe "keys" (List.map keysTest keyVectors)
        , Test.describe "encrypt" (List.map encryptTest encryptVectors)
        , Test.describe "decrypt" (List.map decryptTest encryptVectors)
        , Test.test "uses the \"WhatsApp <Label> Keys\" info strings" <|
            \() ->
                List.map MediaCrypto.info [ MediaCrypto.Image, MediaCrypto.Sticker, MediaCrypto.AppState, MediaCrypto.History, MediaCrypto.LinkThumbnail ]
                    |> Expect.equal [ "WhatsApp Image Keys", "WhatsApp Image Keys", "WhatsApp App State Keys", "WhatsApp History Keys", "WhatsApp Link Thumbnail Keys" ]
        , Test.test "fails with InvalidMac when a byte of the ciphertext changes" <|
            \() ->
                MediaCrypto.decrypt MediaCrypto.Image (reference Nothing) (Hex.toBytes "fbf3d5190d1a7a897cee64a98f73f4854e25ff7c000773995cc5")
                    |> Expect.equal (Err MediaCrypto.InvalidMac)
        , Test.test "fails with InvalidMac under another kind's keys" <|
            \() ->
                MediaCrypto.decrypt MediaCrypto.Document (reference Nothing) (Hex.toBytes "fbf3d5190d1a7a897cee64a98f73f4844e25ff7c000773995cc5")
                    |> Expect.equal (Err MediaCrypto.InvalidMac)
        , Test.test "fails with InvalidLength for data that isn't whole blocks and a mac" <|
            \() ->
                MediaCrypto.decrypt MediaCrypto.Image (reference Nothing) (Hex.toBytes "fbf3d5190d1a7a897cee64a98f73f4844e25ff7c0007739")
                    |> Expect.equal (Err MediaCrypto.InvalidLength)
        , Test.test "fails with HashMismatch when the promised plaintext hash differs" <|
            \() ->
                MediaCrypto.decrypt MediaCrypto.Image (reference (Just (Hex.toBytes "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))) (Hex.toBytes "fbf3d5190d1a7a897cee64a98f73f4844e25ff7c000773995cc5")
                    |> Expect.equal (Err (MediaCrypto.HashMismatch "fileSha256"))
        , Test.test "names an upload with base64url, no padding" <|
            \() ->
                MediaCrypto.uploadToken (Hex.toBytes "fbff3e")
                    |> Expect.equal "-_8-"
        , Test.test "builds the upload URL, URI-encoding the auth" <|
            \() ->
                MediaCrypto.uploadUrl { hostname = "mmg.whatsapp.net", kind = MediaCrypto.Sticker, encSha256 = Hex.toBytes "fbff3e", auth = "a+b/c=" }
                    |> Expect.equal (Just "https://mmg.whatsapp.net/mms/image/-_8-?auth=a%2Bb%2Fc%3D&token=-_8-")
        , Test.test "has no upload path for thumbnails and app state" <|
            \() ->
                List.map MediaCrypto.uploadPath [ MediaCrypto.ImageThumbnail, MediaCrypto.AppState, MediaCrypto.Video ]
                    |> Expect.equal [ Nothing, Nothing, Just "/mms/video" ]
        , Test.test "downloads a directPath from the default host, else the url" <|
            \() ->
                [ { blank | path = Just "/v/t62/abc?x=1", url = Just "https://other.example/x" }
                , { blank | url = Just "https://other.example/x" }
                , { blank | path = Just "@evil.example/x", url = Just "https://other.example/x" }
                , blank
                ]
                    |> List.map MediaCrypto.downloadUrl
                    |> Expect.equal [ Just "https://mmg.whatsapp.net/v/t62/abc?x=1", Just "https://other.example/x", Nothing, Nothing ]
        ]


keysTest : ( MediaCrypto.Kind, { iv : String, cipher : String, mac : String } ) -> Test.Test
keysTest ( kind, expected ) =
    Test.test (MediaCrypto.info kind) <|
        \() ->
            MediaCrypto.keys kind mediaKey
                |> (\k -> { iv = Hex.fromBytes k.iv, cipher = Hex.fromBytes k.cipher, mac = Hex.fromBytes k.mac })
                |> Expect.equal expected


type alias EncryptVector =
    { data : String, mac : String, sha256 : String, encSha256 : String }


encryptTest : ( ( MediaCrypto.Kind, String ), EncryptVector ) -> Test.Test
encryptTest ( ( kind, name ), expected ) =
    Test.test (MediaCrypto.info kind ++ ", " ++ name) <|
        \() ->
            MediaCrypto.encrypt kind mediaKey (plaintext name)
                |> Maybe.map
                    (\e ->
                        { data =
                            if expected.data == "" then
                                ""

                            else
                                Hex.fromBytes e.data
                        , mac = String.right 20 (Hex.fromBytes e.data)
                        , sha256 = Hex.fromBytes e.sha256
                        , encSha256 = Hex.fromBytes e.encSha256
                        }
                    )
                |> Expect.equal (Just expected)


{-| Encrypts (the long vectors are only given by their hashes), then decrypts
with every hash and the length checked.
-}
decryptTest : ( ( MediaCrypto.Kind, String ), EncryptVector ) -> Test.Test
decryptTest ( ( kind, name ), expected ) =
    Test.test (MediaCrypto.info kind ++ ", " ++ name) <|
        \() ->
            MediaCrypto.encrypt kind mediaKey (plaintext name)
                |> Maybe.map .data
                |> Maybe.map
                    (MediaCrypto.decrypt kind
                        { key = mediaKey
                        , path = Nothing
                        , url = Nothing
                        , sha256 = Just (Hex.toBytes expected.sha256)
                        , encSha256 = Just (Hex.toBytes expected.encSha256)
                        , length = Just (Bytes.width (plaintext name))
                        }
                    )
                |> Maybe.map (Result.map Hex.fromBytes)
                |> Expect.equal (Just (Ok (Hex.fromBytes (plaintext name))))


reference : Maybe Bytes.Bytes -> MediaCrypto.Reference
reference sha256 =
    { blank | sha256 = sha256 }


blank : MediaCrypto.Reference
blank =
    { key = mediaKey, path = Nothing, url = Nothing, sha256 = Nothing, encSha256 = Nothing, length = Nothing }


{-| Byte `i` is `(i * 7 + 0x11) & 0xff`.
-}
mediaKey : Bytes.Bytes
mediaKey =
    Hex.toBytes "11181f262d343b424950575e656c737a81888f969da4abb2b9c0c7ced5dce3ea"


{-| Byte `i` is `(i * 31 + 7) & 0xff`: 0, 15 or 1000 bytes.
-}
plaintext : String -> Bytes.Bytes
plaintext name =
    let
        length =
            case name of
                "short" ->
                    15

                "long" ->
                    1000

                _ ->
                    0
    in
    List.range 0 (length - 1)
        |> List.map (\i -> Bytes.Encode.unsignedInt8 (modBy 256 (i * 31 + 7)))
        |> Bytes.Encode.sequence
        |> Bytes.Encode.encode


keyVectors : List ( MediaCrypto.Kind, { iv : String, cipher : String, mac : String } )
keyVectors =
    [ ( MediaCrypto.Image, { iv = "9785099d003795b460745e8267c514ec", cipher = "2a0c6f1d9dd587c934889d5f3e98fdb7a2cd995a9f26c1b2dfa9599f396bcf88", mac = "11e7e0bd297807cf9555b24995564183c62c0d50b754dabb9e86883c63cc8469" } )
    , ( MediaCrypto.Document, { iv = "50979d12750e6e9b34e501282096a280", cipher = "197ecbcc887ee3c4c40555f8dc6169332389ab3e6a9c04697012c4ad9f801d9d", mac = "d08eddc2346069188e53072e6f9ae0277076651fbffcda2cc1fbb35f1d910c58" } )
    , ( MediaCrypto.History, { iv = "255587a561d569b9d95ff115cf2bc1a1", cipher = "11f9ea275d77e644dbecc67d801bc8ae64b22e323e4489aac783916344326aa3", mac = "31708a99c9e0cba87df9ccdacb9872ae11b678902263c2f7a8352b91f79e36ed" } )
    ]


encryptVectors : List ( ( MediaCrypto.Kind, String ), EncryptVector )
encryptVectors =
    [ ( ( MediaCrypto.Image, "empty" ), { data = "34d5f2c8e980d5df35cab47a3eedd5efd4ff0e400cf3cb2f8fef", mac = "d4ff0e400cf3cb2f8fef", sha256 = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855", encSha256 = "dd3785db4f519ed19400d385ee8425cc94c144946792d8710afdded467557757" } )
    , ( ( MediaCrypto.Image, "short" ), { data = "fbf3d5190d1a7a897cee64a98f73f4844e25ff7c000773995cc5", mac = "4e25ff7c000773995cc5", sha256 = "45d2755c5c700f214e3422972d36e5de4416645f498926ac719fae09605c09f4", encSha256 = "a4050605452f4c7758691fcf351e8882163aaec25ee35234142cecd1ac1b90e5" } )
    , ( ( MediaCrypto.Image, "long" ), { data = "", mac = "ff3e9c5df5ddc372ac99", sha256 = "5097e7d587352f5097062ae679f37bda5802d9f875aba14c8cb4d1a188ada179", encSha256 = "e2880d674e796973614756b169f3926f62ac97ab66dcfb62666163041098fe05" } )
    , ( ( MediaCrypto.Document, "empty" ), { data = "69357a733a2d710531f7b4b64e9af1b3197bf0ec2a7f7a414c65", mac = "197bf0ec2a7f7a414c65", sha256 = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855", encSha256 = "6d2db0a3020b1a289307be77da69bf0871f32d1b52670d521fad03bd35848a68" } )
    , ( ( MediaCrypto.Document, "short" ), { data = "484f1949c8a1fc007fa7023eb358cc130534ad1f469f9e551031", mac = "0534ad1f469f9e551031", sha256 = "45d2755c5c700f214e3422972d36e5de4416645f498926ac719fae09605c09f4", encSha256 = "bc6f764e11ade19a6888b45f8d4dcbf3593dbcdee1d8f95372fd21fff4ed370c" } )
    , ( ( MediaCrypto.Document, "long" ), { data = "", mac = "006bfa3439746045e1fb", sha256 = "5097e7d587352f5097062ae679f37bda5802d9f875aba14c8cb4d1a188ada179", encSha256 = "c317c881ff2ca6b50bf53b7af658fe1db82674c280d3a2c19badd3acebc5883d" } )
    , ( ( MediaCrypto.History, "empty" ), { data = "e8d9822b54cd3582bad38a8ab917022f668cd2e6887dfb4b8547", mac = "668cd2e6887dfb4b8547", sha256 = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855", encSha256 = "fedd79f7dcabf3aaeb0d46f35ac9d81bab02d99d1e454025c014648b0a7ccfa9" } )
    , ( ( MediaCrypto.History, "short" ), { data = "0fd8e62963268a2beda2d2ff56b1899549e908a670fa730c045b", mac = "49e908a670fa730c045b", sha256 = "45d2755c5c700f214e3422972d36e5de4416645f498926ac719fae09605c09f4", encSha256 = "9b03a1fd81133954bd1eb03bd312729ce1a4cbb3cbe443aa49b25c8904894896" } )
    , ( ( MediaCrypto.History, "long" ), { data = "", mac = "1ba9a59642e8ef28191a", sha256 = "5097e7d587352f5097062ae679f37bda5802d9f875aba14c8cb4d1a188ada179", encSha256 = "aeb4422b180fca37cf53d19a0637a5a3b833458b99095e070e75519ef701f1fb" } )
    ]
