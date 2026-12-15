module WhatsApp.MediaCrypto exposing
    ( Kind(..), Keys, keys, info
    , Encrypted, encrypt
    , Reference, Error(..), decrypt, errorToString
    , host, uploadToken, uploadPath, uploadUrl, downloadUrl
    )

{-| How WhatsApp encrypts media (images, videos, audio, documents, stickers),
history-sync and app-state blobs before they go to the media CDN, and the URLs
that go with them. A port of robotina's `MediaCrypto.ts`.

Every blob has its own random 32-byte media key, carried in the message that
references the blob. HKDF stretches it into an IV, an AES-256 key and an HMAC
key; the plaintext is encrypted with AES-256-CBC and the first 10 bytes of an
HMAC-SHA256 over `iv ++ ciphertext` are appended. The CDN stores
`ciphertext ++ mac`.

@docs Kind, Keys, keys, info
@docs Encrypted, encrypt
@docs Reference, Error, decrypt, errorToString
@docs host, uploadToken, uploadPath, uploadUrl, downloadUrl

-}

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Url


{-| What a blob is. It picks the HKDF label (stickers are keyed like images)
and the upload path.
-}
type Kind
    = Image
    | Video
    | Audio
    | Document
    | Sticker
    | History
    | AppState
    | ImageThumbnail
    | VideoThumbnail
    | DocumentThumbnail
    | LinkThumbnail


{-| The HKDF `info`: `"WhatsApp <Label> Keys"`.
-}
info : Kind -> String
info kind =
    "WhatsApp "
        ++ (case kind of
                Image ->
                    "Image"

                Video ->
                    "Video"

                Audio ->
                    "Audio"

                Document ->
                    "Document"

                Sticker ->
                    "Image"

                History ->
                    "History"

                AppState ->
                    "App State"

                ImageThumbnail ->
                    "Image Thumbnail"

                VideoThumbnail ->
                    "Video Thumbnail"

                DocumentThumbnail ->
                    "Document Thumbnail"

                LinkThumbnail ->
                    "Link Thumbnail"
           )
        ++ " Keys"


{-| What a media key expands into: `HKDF-SHA256(mediaKey, no salt, info, 112)`
split 16/32/32/32. `ref` (the last 32 bytes) is unused by WhatsApp Web.
-}
type alias Keys =
    { iv : Bytes.Bytes, cipher : Bytes.Bytes, mac : Bytes.Bytes, ref : Bytes.Bytes }


keys : Kind -> Bytes.Bytes -> Keys
keys kind mediaKey =
    let
        expanded =
            Crypto.hkdf { salt = empty, info = Bytes.Encode.encode (Bytes.Encode.string (info kind)), length = 112 } mediaKey
    in
    { iv = slice 0 16 expanded
    , cipher = slice 16 32 expanded
    , mac = slice 48 32 expanded
    , ref = slice 80 32 expanded
    }


macLength : Int
macLength =
    10


{-| The first 10 bytes of `HMAC-SHA256(macKey, iv ++ ciphertext)`.
-}
macOf : Keys -> Bytes.Bytes -> Bytes.Bytes
macOf k ciphertext =
    slice 0 macLength (Crypto.hmacSha256 k.mac (concat [ k.iv, ciphertext ]))



-- ENCRYPTION


{-| An encrypted blob and what the message says about it: `data` is
`ciphertext ++ mac`, the body to upload; `sha256` hashes the plaintext,
`encSha256` the data, `length` is the plaintext's.
-}
type alias Encrypted =
    { data : Bytes.Bytes, sha256 : Bytes.Bytes, encSha256 : Bytes.Bytes, length : Int }


{-| Encrypts a blob under a media key (32 random bytes the caller picks).
-}
encrypt : Kind -> Bytes.Bytes -> Bytes.Bytes -> Maybe Encrypted
encrypt kind mediaKey plaintext =
    let
        k =
            keys kind mediaKey
    in
    Crypto.aesCbcEncrypt { key = k.cipher, iv = k.iv } plaintext
        |> Maybe.map
            (\ciphertext ->
                let
                    data =
                        concat [ ciphertext, macOf k ciphertext ]
                in
                { data = data
                , sha256 = Crypto.sha256 plaintext
                , encSha256 = Crypto.sha256 data
                , length = Bytes.width plaintext
                }
            )



-- DECRYPTION


{-| Where a blob is and what the message promises about it. Each hash or
length that is present is checked after decryption.
-}
type alias Reference =
    { key : Bytes.Bytes
    , path : Maybe String
    , url : Maybe String
    , sha256 : Maybe Bytes.Bytes
    , encSha256 : Maybe Bytes.Bytes
    , length : Maybe Int
    }


{-| Why a download didn't decrypt, checked in this order: the data can't be
`ciphertext ++ mac`, the mac doesn't authenticate it, the padding is broken,
or a promised hash or length disagrees.
-}
type Error
    = InvalidLength
    | InvalidMac
    | InvalidPadding
    | HashMismatch String


errorToString : Error -> String
errorToString error =
    case error of
        InvalidLength ->
            "the data is not ciphertext and mac"

        InvalidMac ->
            "the mac does not authenticate the ciphertext"

        InvalidPadding ->
            "the padding of the plaintext is invalid"

        HashMismatch what ->
            what ++ " does not match"


{-| Decrypts a downloaded blob: checks the mac before touching the
ciphertext, then decrypts and verifies what the reference promises.
-}
decrypt : Kind -> Reference -> Bytes.Bytes -> Result Error Bytes.Bytes
decrypt kind reference data =
    let
        width =
            Bytes.width data

        k =
            keys kind reference.key

        ciphertext =
            slice 0 (width - macLength) data

        promised name expected actual =
            case expected of
                Just e ->
                    if Base64.fromBytes e == Base64.fromBytes actual then
                        Ok ()

                    else
                        Err (HashMismatch name)

                Nothing ->
                    Ok ()
    in
    if width < 16 + macLength || modBy 16 (width - macLength) /= 0 then
        Err InvalidLength

    else if Base64.fromBytes (macOf k ciphertext) /= Base64.fromBytes (slice (width - macLength) macLength data) then
        Err InvalidMac

    else
        case Crypto.aesCbcDecrypt { key = k.cipher, iv = k.iv } ciphertext of
            Nothing ->
                Err InvalidPadding

            Just plaintext ->
                promised "fileEncSha256" reference.encSha256 (Crypto.sha256 data)
                    |> Result.andThen (\_ -> promised "fileSha256" reference.sha256 (Crypto.sha256 plaintext))
                    |> Result.andThen
                        (\_ ->
                            case reference.length of
                                Just n ->
                                    if n == Bytes.width plaintext then
                                        Ok plaintext

                                    else
                                        Err (HashMismatch "fileLength")

                                Nothing ->
                                    Ok plaintext
                        )



-- URLS


{-| The CDN host that serves a `directPath` when the message names no other.
-}
host : String
host =
    "mmg.whatsapp.net"


{-| Names an upload: base64url (no padding) of the SHA-256 of the encrypted
blob.
-}
uploadToken : Bytes.Bytes -> String
uploadToken encSha256 =
    Base64.fromBytes encSha256
        |> String.replace "+" "-"
        |> String.replace "/" "_"
        |> String.replace "=" ""


{-| The CDN path a blob is uploaded to, for the kinds a companion uploads.
-}
uploadPath : Kind -> Maybe String
uploadPath kind =
    case kind of
        Image ->
            Just "/mms/image"

        Sticker ->
            Just "/mms/image"

        Video ->
            Just "/mms/video"

        Audio ->
            Just "/mms/audio"

        Document ->
            Just "/mms/document"

        History ->
            Just "/mms/md-app-state"

        _ ->
            Nothing


{-| `https://<hostname><path>/<token>?auth=<auth>&token=<token>`, with the
`auth` from `media_conn` URI-encoded.
-}
uploadUrl : { hostname : String, kind : Kind, encSha256 : Bytes.Bytes, auth : String } -> Maybe String
uploadUrl r =
    uploadPath r.kind
        |> Maybe.map
            (\path ->
                let
                    token =
                        uploadToken r.encSha256
                in
                "https://" ++ r.hostname ++ path ++ "/" ++ token ++ "?auth=" ++ Url.percentEncode r.auth ++ "&token=" ++ token
            )


{-| `https://mmg.whatsapp.net<directPath>`, else the message's `url`. A
`directPath` that isn't a path is refused rather than allowed to change the
host.
-}
downloadUrl : Reference -> Maybe String
downloadUrl reference =
    case ( reference.path, reference.url ) of
        ( Just path, _ ) ->
            if path == "" then
                downloadUrl { reference | path = Nothing }

            else if String.startsWith "/" path then
                Just ("https://" ++ host ++ path)

            else
                Nothing

        ( Nothing, Just url ) ->
            if url == "" then
                Nothing

            else
                Just url

        ( Nothing, Nothing ) ->
            Nothing



-- BYTES


empty : Bytes.Bytes
empty =
    concat []


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length data =
    Bytes.Decode.decode (Bytes.Decode.bytes offset |> Bytes.Decode.andThen (\_ -> Bytes.Decode.bytes length)) data
        |> Maybe.withDefault empty
