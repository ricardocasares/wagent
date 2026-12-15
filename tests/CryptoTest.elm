module CryptoTest exposing (suite)

{-| Standard vectors: RFC 4231 (HMAC), RFC 5869 (HKDF), RFC 7914 and the
RFC 6070 inputs for SHA-256 (PBKDF2, cross-checked with node:crypto), McGrew–Viega GCM, FIPS-197,
SP 800-38A (CTR, CBC), NIST CAVP HMAC\_DRBG. Generated from the crypto harness.
-}

import Crypto
import Drbg
import Expect
import Hex
import Test


suite : Test.Test
suite =
    Test.describe "Crypto"
        [ Test.describe "standard vectors"
            [ Test.test "sha256 \"\"" <|
                \() ->
                    Crypto.sha256 (Hex.toBytes "") |> Hex.fromBytes |> Expect.equal "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            , Test.test "sha256 \"abc\"" <|
                \() ->
                    Crypto.sha256 (Hex.toBytes "616263") |> Hex.fromBytes |> Expect.equal "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
            , Test.test "RFC 4231 #1" <|
                \() ->
                    Crypto.hmacSha256 (Hex.toBytes "0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b") (Hex.toBytes "4869205468657265") |> Hex.fromBytes |> Expect.equal "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
            , Test.test "RFC 4231 #2" <|
                \() ->
                    Crypto.hmacSha256 (Hex.toBytes "4a656665") (Hex.toBytes "7768617420646f2079612077616e7420666f72206e6f7468696e673f") |> Hex.fromBytes |> Expect.equal "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
            , Test.test "RFC 4231 #3" <|
                \() ->
                    Crypto.hmacSha256 (Hex.toBytes "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa") (Hex.toBytes "dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd") |> Hex.fromBytes |> Expect.equal "773ea91e36800e46854db8ebd09181a72959098b3ef8c122d9635514ced565fe"
            , Test.test "RFC 4231 #4" <|
                \() ->
                    Crypto.hmacSha256 (Hex.toBytes "0102030405060708090a0b0c0d0e0f10111213141516171819") (Hex.toBytes "cdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcdcd") |> Hex.fromBytes |> Expect.equal "82558a389a443c0ea4cc819899f2083a85f0faa3e578f8077a2e3ff46729665b"
            , Test.test "RFC 4231 #5" <|
                \() ->
                    Crypto.hmacSha256 (Hex.toBytes "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa") (Hex.toBytes "54657374205573696e67204c6172676572205468616e20426c6f636b2d53697a65204b6579202d2048617368204b6579204669727374") |> Hex.fromBytes |> Expect.equal "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54"
            , Test.test "RFC 4231 #6" <|
                \() ->
                    Crypto.hmacSha256 (Hex.toBytes "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa") (Hex.toBytes "5468697320697320612074657374207573696e672061206c6172676572207468616e20626c6f636b2d73697a65206b657920616e642061206c6172676572207468616e20626c6f636b2d73697a6520646174612e20546865206b6579206e6565647320746f20626520686173686564206265666f7265206265696e6720757365642062792074686520484d414320616c676f726974686d2e") |> Hex.fromBytes |> Expect.equal "9b09ffa71b942fcb27635fbcd5b0e944bfdc63644f0713938a7f51535c3a35e2"
            , Test.test "RFC 5869 #1" <|
                \() ->
                    Crypto.hkdf { salt = Hex.toBytes "000102030405060708090a0b0c", info = Hex.toBytes "f0f1f2f3f4f5f6f7f8f9", length = 42 } (Hex.toBytes "0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b") |> Hex.fromBytes |> Expect.equal "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf34007208d5b887185865"
            , Test.test "RFC 5869 #2" <|
                \() ->
                    Crypto.hkdf { salt = Hex.toBytes "606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeaf", info = Hex.toBytes "b0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff", length = 82 } (Hex.toBytes "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f") |> Hex.fromBytes |> Expect.equal "b11e398dc80327a1c8e7f78c596a49344f012eda2d4efad8a050cc4c19afa97c59045a99cac7827271cb41c65e590e09da3275600c2f09b8367793a9aca3db71cc30c58179ec3e87c14c01d5c1f3434f1d87"
            , Test.test "RFC 5869 #3" <|
                \() ->
                    Crypto.hkdf { salt = Hex.toBytes "", info = Hex.toBytes "", length = 42 } (Hex.toBytes "0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b") |> Hex.fromBytes |> Expect.equal "8da4e775a563c18f715f802a063c5a31b8a11f5c5ee1879ec3454e5f3c738d2d9d201395faa4b61a96c8"
            , Test.test "PBKDF2-SHA256 RFC 7914 #1" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "73616c74", iterations = 1, length = 64 } (Hex.toBytes "706173737764") |> Hex.fromBytes |> Expect.equal "55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc49ca9cccf179b645991664b39d77ef317c71b845b1e30bd509112041d3a19783"
            , Test.test "PBKDF2-SHA256 RFC 7914 #2" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "4e61436c", iterations = 80000, length = 64 } (Hex.toBytes "50617373776f7264") |> Hex.fromBytes |> Expect.equal "4ddcd8f60b98be21830cee5ef22701f9641a4418d04c0414aeff08876b34ab56a1d425a1225833549adb841b51c9b3176a272bdebba1d078478f62b397f33c8d"
            , Test.test "PBKDF2-SHA256 RFC 6070-style c=1" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "73616c74", iterations = 1, length = 32 } (Hex.toBytes "70617373776f7264") |> Hex.fromBytes |> Expect.equal "120fb6cffcf8b32c43e7225256c4f837a86548c92ccc35480805987cb70be17b"
            , Test.test "PBKDF2-SHA256 RFC 6070-style c=2" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "73616c74", iterations = 2, length = 32 } (Hex.toBytes "70617373776f7264") |> Hex.fromBytes |> Expect.equal "ae4d0c95af6b46d32d0adff928f06dd02a303f8ef3c251dfd6e2d85a95474c43"
            , Test.test "PBKDF2-SHA256 RFC 6070-style c=4096" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "73616c74", iterations = 4096, length = 32 } (Hex.toBytes "70617373776f7264") |> Hex.fromBytes |> Expect.equal "c5e478d59288c841aa530db6845c4c8d962893a001ce4e11a4963873aa98134a"
            , Test.test "PBKDF2-SHA256 RFC 6070-style long, 40 bytes" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "73616c7453414c5473616c7453414c5473616c7453414c5473616c7453414c5473616c74", iterations = 4096, length = 40 } (Hex.toBytes "70617373776f726450415353574f524470617373776f7264") |> Hex.fromBytes |> Expect.equal "348c89dbcbd32b2f32d814b8116e84cf2b17347ebc1800181c4e2a1fb8dd53e1c635518c7dac47e9"
            , Test.test "PBKDF2-SHA256 RFC 6070-style NULs, 16 bytes" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "7361006c74", iterations = 4096, length = 16 } (Hex.toBytes "7061737300776f7264") |> Hex.fromBytes |> Expect.equal "89b69d0516f829893c696226650a8687"
            , Test.test "PBKDF2-SHA256 password longer than a block (node:crypto)" <|
                \() ->
                    Crypto.pbkdf2Sha256 { salt = Hex.toBytes "73616c74", iterations = 3, length = 32 } (Hex.toBytes "61616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161616161") |> Hex.fromBytes |> Expect.equal "338c89a22703aed3e2d593f2febdd48122aedc8ee805d48b5aa2a6b2c2d3db60"
            , Test.test "GCM TC1 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "00000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "58e2fccefa7e3061367f1d57a4e7455a")
            , Test.test "GCM TC1 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "00000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "58e2fccefa7e3061367f1d57a4e7455a") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "")
            , Test.test "GCM TC2 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "00000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "00000000000000000000000000000000") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "0388dace60b6a392f328c2b971b2fe78ab6e47d42cec13bdf53a67b21257bddf")
            , Test.test "GCM TC2 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "00000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "0388dace60b6a392f328c2b971b2fe78ab6e47d42cec13bdf53a67b21257bddf") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "00000000000000000000000000000000")
            , Test.test "GCM TC3 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "feffe9928665731c6d6a8f9467308308", iv = Hex.toBytes "cafebabefacedbaddecaf888", aad = Hex.toBytes "" } (Hex.toBytes "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091473f59854d5c2af327cd64a62cf35abd2ba6fab4")
            , Test.test "GCM TC3 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "feffe9928665731c6d6a8f9467308308", iv = Hex.toBytes "cafebabefacedbaddecaf888", aad = Hex.toBytes "" } (Hex.toBytes "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091473f59854d5c2af327cd64a62cf35abd2ba6fab4") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b391aafd255")
            , Test.test "GCM TC4 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "feffe9928665731c6d6a8f9467308308", iv = Hex.toBytes "cafebabefacedbaddecaf888", aad = Hex.toBytes "feedfacedeadbeeffeedfacedeadbeefabaddad2" } (Hex.toBytes "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e0915bc94fbc3221a5db94fae95ae7121a47")
            , Test.test "GCM TC4 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "feffe9928665731c6d6a8f9467308308", iv = Hex.toBytes "cafebabefacedbaddecaf888", aad = Hex.toBytes "feedfacedeadbeeffeedfacedeadbeefabaddad2" } (Hex.toBytes "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e0915bc94fbc3221a5db94fae95ae7121a47") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39")
            , Test.test "GCM TC13 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "0000000000000000000000000000000000000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "530f8afbc74536b9a963b4f1c4cb738b")
            , Test.test "GCM TC13 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "0000000000000000000000000000000000000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "530f8afbc74536b9a963b4f1c4cb738b") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "")
            , Test.test "GCM TC14 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "0000000000000000000000000000000000000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "00000000000000000000000000000000") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "cea7403d4d606b6e074ec5d3baf39d18d0d1c8a799996bf0265b98b5d48ab919")
            , Test.test "GCM TC14 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "0000000000000000000000000000000000000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "cea7403d4d606b6e074ec5d3baf39d18d0d1c8a799996bf0265b98b5d48ab919") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "00000000000000000000000000000000")
            , Test.test "GCM TC16 encrypt" <|
                \() ->
                    Crypto.aesGcmEncrypt { key = Hex.toBytes "feffe9928665731c6d6a8f9467308308feffe9928665731c6d6a8f9467308308", iv = Hex.toBytes "cafebabefacedbaddecaf888", aad = Hex.toBytes "feedfacedeadbeeffeedfacedeadbeefabaddad2" } (Hex.toBytes "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "522dc1f099567d07f47f37a32a84427d643a8cdcbfe5c0c97598a2bd2555d1aa8cb08e48590dbb3da7b08b1056828838c5f61e6393ba7a0abcc9f66276fc6ece0f4e1768cddf8853bb2d551b")
            , Test.test "GCM TC16 decrypt" <|
                \() ->
                    Crypto.aesGcmDecrypt { key = Hex.toBytes "feffe9928665731c6d6a8f9467308308feffe9928665731c6d6a8f9467308308", iv = Hex.toBytes "cafebabefacedbaddecaf888", aad = Hex.toBytes "feedfacedeadbeeffeedfacedeadbeefabaddad2" } (Hex.toBytes "522dc1f099567d07f47f37a32a84427d643a8cdcbfe5c0c97598a2bd2555d1aa8cb08e48590dbb3da7b08b1056828838c5f61e6393ba7a0abcc9f66276fc6ece0f4e1768cddf8853bb2d551b") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39")
            , Test.test "FIPS-197 AES-128" <|
                \() ->
                    Crypto.aesCtr { key = Hex.toBytes "000102030405060708090a0b0c0d0e0f", iv = Hex.toBytes "00112233445566778899aabbccddeeff" } (Hex.toBytes "00000000000000000000000000000000") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "69c4e0d86a7b0430d8cdb78070b4c55a")
            , Test.test "FIPS-197 AES-192" <|
                \() ->
                    Crypto.aesCtr { key = Hex.toBytes "000102030405060708090a0b0c0d0e0f1011121314151617", iv = Hex.toBytes "00112233445566778899aabbccddeeff" } (Hex.toBytes "00000000000000000000000000000000") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "dda97ca4864cdfe06eaf70a0ec0d7191")
            , Test.test "FIPS-197 AES-256" <|
                \() ->
                    Crypto.aesCtr { key = Hex.toBytes "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f", iv = Hex.toBytes "00112233445566778899aabbccddeeff" } (Hex.toBytes "00000000000000000000000000000000") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "8ea2b7ca516745bfeafc49904b496089")
            , Test.test "SP800-38A F.5.1 CTR-AES128" <|
                \() ->
                    Crypto.aesCtr { key = Hex.toBytes "2b7e151628aed2a6abf7158809cf4f3c", iv = Hex.toBytes "f0f1f2f3f4f5f6f7f8f9fafbfcfdfeff" } (Hex.toBytes "6bc1bee22e409f96e93d7e117393172aae2d8a571e03ac9c9eb76fac45af8e5130c81c46a35ce411e5fbc1191a0a52eff69f2445df4f9b17ad2b417be66c3710") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "874d6191b620e3261bef6864990db6ce9806f66b7970fdff8617187bb9fffdff5ae4df3edbd5d35e5b4f09020db03eab1e031dda2fbe03d1792170a0f3009cee")
            , Test.test "SP800-38A F.2.1 CBC-AES128 (+pad block)" <|
                \() ->
                    Crypto.aesCbcEncrypt { key = Hex.toBytes "2b7e151628aed2a6abf7158809cf4f3c", iv = Hex.toBytes "000102030405060708090a0b0c0d0e0f" } (Hex.toBytes "6bc1bee22e409f96e93d7e117393172aae2d8a571e03ac9c9eb76fac45af8e5130c81c46a35ce411e5fbc1191a0a52eff69f2445df4f9b17ad2b417be66c3710") |> Maybe.map Hex.fromBytes |> Expect.equal (Just "7649abac8119b246cee98e9b12e9197d5086cb9b507219ee95db113a917678b273bed6b8e3c1743b7116e69e222295163ff1caa1681fac09120eca307586e1a78cb82807230e1321d3fae00d18cc2012")
            , Test.test "CAVP HMAC_DRBG SHA-256 count 0" <|
                \() ->
                    Drbg.fromSeed (Hex.toBytes "ca851911349384bffe89de1cbdc46e6831e44d34a4fb935ee285dd14b71a7488659ba96c601dc69fc902940805ec0ca8") |> Drbg.bytes 128 |> Tuple.second |> Drbg.bytes 128 |> Tuple.first |> Hex.fromBytes |> Expect.equal "e528e9abf2dece54d47c7e75e5fe302149f817ea9fb4bee6f4199697d04d5b89d54fbb978a15b5c443c9ec21036d2460b6f73ebad0dc2aba6e624abf07745bc107694bb7547bb0995f70de25d6b29e2d3011bb19d27676c07162c8b5ccde0668961df86803482cb37ed6d5c0bb8d50cf1f50d476aa0458bdaba806f48be9dcb8"
            ]
        , Test.test "GCM rejects a tampered tag" <|
            \() ->
                Crypto.aesGcmEncrypt { key = Hex.toBytes "00000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" } (Hex.toBytes "00")
                    |> Maybe.map (Hex.fromBytes >> String.dropRight 2 >> (\h -> h ++ "00") >> Hex.toBytes)
                    |> Maybe.andThen (Crypto.aesGcmDecrypt { key = Hex.toBytes "00000000000000000000000000000000", iv = Hex.toBytes "000000000000000000000000", aad = Hex.toBytes "" })
                    |> Maybe.map Hex.fromBytes
                    |> Expect.equal Nothing
        , Test.test "CBC round-trips through PKCS#7 padding" <|
            \() ->
                Crypto.aesCbcEncrypt { key = Hex.toBytes "000102030405060708090a0b0c0d0e0f", iv = Hex.toBytes "0f0e0d0c0b0a09080706050403020100" } (Hex.toBytes "68656c6c6f")
                    |> Maybe.andThen (Crypto.aesCbcDecrypt { key = Hex.toBytes "000102030405060708090a0b0c0d0e0f", iv = Hex.toBytes "0f0e0d0c0b0a09080706050403020100" })
                    |> Maybe.map Hex.fromBytes
                    |> Expect.equal (Just "68656c6c6f")
        ]
