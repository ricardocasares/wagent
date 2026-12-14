module Curve25519Test exposing (suite)

{-| RFC 7748 X25519 vectors, and keys and XEdDSA signatures cross-checked with
curve25519-js (what libsignal and WhatsApp use).
-}

import Curve25519
import Expect
import Hex
import Test


suite : Test.Test
suite =
    Test.describe "Curve25519"
        [ Test.test "RFC 7748 shared secret #1" <|
            \() ->
                Curve25519.sharedSecret (Hex.toBytes "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4") (Hex.toBytes "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552")
        , Test.test "RFC 7748 shared secret #2" <|
            \() ->
                Curve25519.sharedSecret (Hex.toBytes "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a") (Hex.toBytes "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742")
        , Test.test "curve25519-js shared secret #3" <|
            \() ->
                Curve25519.sharedSecret (Hex.toBytes "20da82bb8a1a280a812649a1d7f491d7eefb72b5d30848db44e5218af482b375") (Hex.toBytes "54cc71d6596bbf70f1b20aea5be59d0bb475b84d908f45b180927baaa731bc0d") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "a8fd8364f27e38ae338d0af0154db18485c771b7599c2d30b5df1f318d5d206a")
        , Test.test "curve25519-js shared secret #4" <|
            \() ->
                Curve25519.sharedSecret (Hex.toBytes "b0e9a4cf2384e0603232629237b923d7935525ac9f7761ab673d5a8e3994e350") (Hex.toBytes "81accc23afeb208b37f6fcbea445f3e7eb1f178c84876314f7aa0060b8892a02") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "465f87ee18a8d0dc471f5e91e48e7c328d727ab73d80c5be1db1b9903aeea13d")
        , Test.test "public key #1" <|
            \() ->
                Curve25519.publicKey (Hex.toBytes "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a")
        , Test.test "public key #2" <|
            \() ->
                Curve25519.publicKey (Hex.toBytes "5dab087e624a8a4b79e17f8b83800ee66f3bb1292618b6fd1c2f8b27ff88e0eb") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f")
        , Test.test "public key #3" <|
            \() ->
                Curve25519.publicKey (Hex.toBytes "20da82bb8a1a280a812649a1d7f491d7eefb72b5d30848db44e5218af482b375") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "7ee6ac1ac600fe4318dbfd1e6a907b069ab8fb9bb59b6be66a853d4f9196777f")
        , Test.test "XEdDSA signature matches curve25519-js #1" <|
            \() ->
                Curve25519.sign { private = Hex.toBytes "40672572ccb629aa7907a6cbeae3b1af4ba1d495fc2b1c9895f146cedbcbc37b", message = Hex.toBytes "", random = Hex.toBytes "32be4725f675a7156b1e6deffdfc27403679db869f39961825d4dfb65cd8403ead1c0855b6a83e35a2469bc73417cfe73d6ae485173d2e1042f4a589453832ed" } |> Maybe.map Hex.fromBytes |> Expect.equal (Just "695d9a364dd8d793d84e2f8e416da185aea5c89c5c2b60d4dcfd821f356f8e3fbd61ddfc3dcb43831273d4144acece789343a7e06b370335e117443e30cce406")
        , Test.test "verifies a curve25519-js signature #1" <|
            \() ->
                Curve25519.verify { public = Hex.toBytes "20357471f93ab5a7b7c7e46280e18cce352f6689d3a39928ee67865290853a7e", message = Hex.toBytes "", signature = Hex.toBytes "695d9a364dd8d793d84e2f8e416da185aea5c89c5c2b60d4dcfd821f356f8e3fbd61ddfc3dcb43831273d4144acece789343a7e06b370335e117443e30cce406" } |> Expect.equal True
        , Test.test "XEdDSA signature matches curve25519-js #2" <|
            \() ->
                Curve25519.sign { private = Hex.toBytes "68619f788697e5ae9038bdd3ba278da091436faf03b00608e6e52c2c9206397e", message = Hex.toBytes "fa814fd5368d402fe576c84e7baf9333b9", random = Hex.toBytes "38efccd03aec26f0d82174b94e790f010711990ab5840b78e5fed8e4af59d1e773d03ffffe8115424fcd5c9e78a35b006487f7d184ab5ce25de7f66452cd9d59" } |> Maybe.map Hex.fromBytes |> Expect.equal (Just "a8ac55f2388aa7f6240c57c8ed876e259f26c46e62aaa02278f1827a90beb8c79067b139d5bf0efaa3ccef0e84480625ea82e9b9049ad879dfd776378454a682")
        , Test.test "verifies a curve25519-js signature #2" <|
            \() ->
                Curve25519.verify { public = Hex.toBytes "bf5843ef9e5f968538c6ce140cecbfc243cd1e904fb3e7ce0463518a93cfe02c", message = Hex.toBytes "fa814fd5368d402fe576c84e7baf9333b9", signature = Hex.toBytes "a8ac55f2388aa7f6240c57c8ed876e259f26c46e62aaa02278f1827a90beb8c79067b139d5bf0efaa3ccef0e84480625ea82e9b9049ad879dfd776378454a682" } |> Expect.equal True
        , Test.test "XEdDSA signature matches curve25519-js #3" <|
            \() ->
                Curve25519.sign { private = Hex.toBytes "e823d9443c024484bd57a7da137fa395892160d61b7973cd71fc17a80f8bcf59", message = Hex.toBytes "010fd6e6ace90b0215543d13334ff07c6ef93558f6b57c19d34ad2b23aae3eb0804c", random = Hex.toBytes "7643c1d3552742d7551d6c07a2316cb49ef46ef943cec2d40c81652e775077e0ca1d2719fc927a9a030f1683ab9f7d44dbe6cfc30230c477462d8abc7156ae8f" } |> Maybe.map Hex.fromBytes |> Expect.equal (Just "9736549f9e32420e87c5ed31adc5ba01c15758ba09b4d655c64ff5e1ff5d1d32e5c57e7f402884ed2cc8bc5d4a6fb862a138672de1098019bd202a85e37f5f88")
        , Test.test "verifies a curve25519-js signature #3" <|
            \() ->
                Curve25519.verify { public = Hex.toBytes "ceb232583d5c9a84a9fef6ad1e1ef9ca907583ea1fea08dee3e6de4f2e92f048", message = Hex.toBytes "010fd6e6ace90b0215543d13334ff07c6ef93558f6b57c19d34ad2b23aae3eb0804c", signature = Hex.toBytes "9736549f9e32420e87c5ed31adc5ba01c15758ba09b4d655c64ff5e1ff5d1d32e5c57e7f402884ed2cc8bc5d4a6fb862a138672de1098019bd202a85e37f5f88" } |> Expect.equal True
        , Test.test "accepts the 0x05-prefixed Signal key form" <|
            \() ->
                Curve25519.verify { public = Hex.toBytes "05bf5843ef9e5f968538c6ce140cecbfc243cd1e904fb3e7ce0463518a93cfe02c", message = Hex.toBytes "fa814fd5368d402fe576c84e7baf9333b9", signature = Hex.toBytes "a8ac55f2388aa7f6240c57c8ed876e259f26c46e62aaa02278f1827a90beb8c79067b139d5bf0efaa3ccef0e84480625ea82e9b9049ad879dfd776378454a682" } |> Expect.equal True
        , Test.test "rejects a tampered message" <|
            \() ->
                Curve25519.verify { public = Hex.toBytes "bf5843ef9e5f968538c6ce140cecbfc243cd1e904fb3e7ce0463518a93cfe02c", message = Hex.toBytes "fffa814fd5368d402fe576c84e7baf9333b9", signature = Hex.toBytes "a8ac55f2388aa7f6240c57c8ed876e259f26c46e62aaa02278f1827a90beb8c79067b139d5bf0efaa3ccef0e84480625ea82e9b9049ad879dfd776378454a682" } |> Expect.equal False
        , Test.test "rejects another key" <|
            \() ->
                Curve25519.verify { public = Hex.toBytes "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a", message = Hex.toBytes "fa814fd5368d402fe576c84e7baf9333b9", signature = Hex.toBytes "a8ac55f2388aa7f6240c57c8ed876e259f26c46e62aaa02278f1827a90beb8c79067b139d5bf0efaa3ccef0e84480625ea82e9b9049ad879dfd776378454a682" } |> Expect.equal False
        , Test.test "rejects a low-order public key" <|
            \() ->
                Curve25519.sharedSecret (Hex.toBytes "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4") (Hex.toBytes "0000000000000000000000000000000000000000000000000000000000000000") |> Maybe.map Hex.fromBytes |> Expect.equal Nothing
        , Test.test "rejects keys of the wrong length" <|
            \() ->
                Curve25519.publicKey (Hex.toBytes "0102") |> Maybe.map Hex.fromBytes |> Expect.equal Nothing
        ]
