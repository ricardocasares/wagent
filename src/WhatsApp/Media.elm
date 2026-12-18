module WhatsApp.Media exposing
    ( Store, Attachment, Content(..), Upload, Stage(..)
    , empty, load, key, save, attach, attachment, setContent
    , Conn, connQuery, conn, fresh
    , kindOf, cryptoKind, uploaded, eager
    )

{-| Media in chats: what each message's attachment is and whether we have its
file, the uploads on their way, and the media connection (`media_conn`) that
says where and how to upload. A port of robotina's `Media.ts`, as pure steps.

@docs Store, Attachment, Content, Upload, Stage
@docs empty, load, key, save, attach, attachment, setContent
@docs Conn, connQuery, conn, fresh
@docs kindOf, cryptoKind, uploaded, eager

-}

import Base64
import Bytes
import Bytes.Decode
import Dict
import Json.Decode as Decode
import Json.Encode as Encode
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Jid as Jid
import WhatsApp.MediaCrypto as MediaCrypto
import WhatsApp.Message as Message


{-| Attachments by storage key (see `key`), uploads by message id, and the
media connection once we have one.
-}
type alias Store =
    { attachments : Dict.Dict String Attachment
    , uploads : Dict.Dict String Upload
    , conn : Maybe Conn
    }


{-| A message's media and what we have of its file.
-}
type alias Attachment =
    { media : Message.MediaMessage, content : Content }


{-| The file: still on the CDN, being downloaded, here (decrypted), or not to
be had.
-}
type Content
    = Remote
    | Downloading
    | Ready Bytes.Bytes
    | Failed String


{-| An encrypted file on its way to the CDN, for the message `id` in `chat`.
-}
type alias Upload =
    { chat : String
    , id : String
    , media : Message.MediaMessage
    , encrypted : MediaCrypto.Encrypted
    , stage : Stage
    }


{-| Waiting for a media connection, or posted to the first of `hosts` (the
rest are tried in turn if it fails).
-}
type Stage
    = Waiting
    | Posting (List String)


empty : Store
empty =
    { attachments = Dict.empty, uploads = Dict.empty, conn = Nothing }


{-| The attachments IndexedDB holds. Their files are not stored: they are
downloaded again when wanted.
-}
load : Dict.Dict String String -> Store
load entries =
    { empty
        | attachments =
            entries
                |> Dict.filter (\k _ -> String.startsWith "media:" k)
                |> Dict.toList
                |> List.filterMap
                    (\( k, value ) ->
                        Decode.decodeString mediaDecoder value
                            |> Result.toMaybe
                            |> Maybe.map (\m -> ( k, { media = m, content = Remote } ))
                    )
                |> Dict.fromList
    }


{-| Where an entry's attachment is stored: `media:<chat>:<id>`.
-}
key : { a | chat : String, id : String } -> String
key message =
    "media:" ++ message.chat ++ ":" ++ message.id


save : Chat.Entry -> Message.MediaMessage -> ( String, Maybe String )
save entry m =
    ( key entry, Just (Encode.encode 0 (encodeMedia m)) )


attach : Chat.Entry -> Attachment -> Store -> Store
attach entry a store =
    { store | attachments = Dict.insert (key entry) a store.attachments }


attachment : Chat.Entry -> Store -> Maybe Attachment
attachment entry store =
    Dict.get (key entry) store.attachments


setContent : String -> Content -> Store -> Store
setContent k content store =
    { store | attachments = Dict.update k (Maybe.map (\a -> { a | content = content })) store.attachments }



-- MEDIA CONNECTION


{-| Where to upload: the hosts, the `auth` token, and how long (seconds after
`fetched`, our clock) they stay valid.
-}
type alias Conn =
    { auth : String, ttl : Int, hosts : List String, fetched : Int }


connQuery : String -> BinaryNode.Node
connQuery id =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", "set" ), ( "xmlns", "w:m" ) ]
    , content = BinaryNode.Nodes [ { tag = "media_conn", attrs = [], content = BinaryNode.Empty } ]
    }


{-| The `<media_conn auth ttl><host hostname/>…</media_conn>` of a reply.
-}
conn : Int -> BinaryNode.Node -> Result String Conn
conn now reply =
    case BinaryNode.child "media_conn" reply of
        Just mc ->
            case ( BinaryNode.attr "auth" mc, BinaryNode.attr "ttl" mc |> Maybe.andThen String.toInt ) of
                ( Just auth, Just ttl ) ->
                    case List.filterMap (BinaryNode.attr "hostname") (BinaryNode.children "host" mc) of
                        [] ->
                            Err "media_conn has no hosts"

                        hosts ->
                            Ok { auth = auth, ttl = ttl, hosts = hosts, fetched = now }

                ( Nothing, _ ) ->
                    Err "media_conn has no auth"

                ( _, Nothing ) ->
                    Err "media_conn has a bad ttl"

        Nothing ->
            Err "the reply has no media_conn"


fresh : Int -> Conn -> Bool
fresh now c =
    now - c.fetched < c.ttl



-- KINDS


{-| What kind of message a picked file makes, by its MIME type.
-}
kindOf : String -> Message.Kind
kindOf mimetype =
    if String.startsWith "image/" mimetype then
        Message.Image

    else if String.startsWith "video/" mimetype then
        Message.Video

    else if String.startsWith "audio/" mimetype then
        Message.Audio

    else
        Message.Document


cryptoKind : Message.Kind -> MediaCrypto.Kind
cryptoKind kind =
    case kind of
        Message.Image ->
            MediaCrypto.Image

        Message.Video ->
            MediaCrypto.Video

        Message.Audio ->
            MediaCrypto.Audio

        Message.Document ->
            MediaCrypto.Document

        Message.Sticker ->
            MediaCrypto.Sticker


{-| Whether a file is fetched without being asked for: photos, stickers and
voice messages are, as in WhatsApp.
-}
eager : Message.MediaMessage -> Bool
eager m =
    m.kind == Message.Image || m.kind == Message.Sticker || m.voice /= Nothing


{-| Where the CDN put an upload: `{ "url", "direct_path" }`. A `direct_path`
that isn't a path is refused; without one, the path comes from the `url`.
-}
uploaded : String -> Bytes.Bytes -> Result String { url : String, path : String }
uploaded hostname body =
    let
        reply =
            Decode.map2 Tuple.pair
                (Decode.maybe (Decode.field "url" Decode.string))
                (Decode.maybe (Decode.field "direct_path" Decode.string))
    in
    case Bytes.Decode.decode (Bytes.Decode.string (Bytes.width body)) body |> Maybe.map (Decode.decodeString reply) of
        Just (Ok ( url, Just path )) ->
            if String.startsWith "/" path then
                Ok { url = Maybe.withDefault ("https://" ++ hostname ++ path) url, path = path }

            else
                Err "direct_path is not a path"

        Just (Ok ( Just url, Nothing )) ->
            case String.split "/" url of
                "https:" :: "" :: _ :: rest ->
                    Ok { url = url, path = "/" ++ String.join "/" rest }

                _ ->
                    Err "url is not a URL"

        Just (Ok ( Nothing, Nothing )) ->
            Err "the reply has neither url nor direct_path"

        _ ->
            Err "the reply is not JSON"



-- STORAGE


encodeMedia : Message.MediaMessage -> Encode.Value
encodeMedia m =
    let
        optional name encoder value =
            value |> Maybe.map (\v -> [ ( name, encoder v ) ]) |> Maybe.withDefault []

        bytes b =
            Encode.string (Base64.fromBytes b)
    in
    Encode.object
        (( "kind", Encode.string (Message.kindToString m.kind) )
            :: optional "caption" Encode.string m.caption
            ++ optional "mimetype" Encode.string m.mimetype
            ++ optional "name" Encode.string m.name
            ++ optional "thumbnail" bytes m.thumbnail
            ++ optional "timestamp" Encode.int m.timestamp
            ++ optional "voice" (\voice -> Encode.object [ ( "seconds", Encode.int voice.seconds ), ( "waveform", bytes voice.waveform ) ]) m.voice
            ++ optional "size" (\size -> Encode.object [ ( "width", Encode.int size.width ), ( "height", Encode.int size.height ) ]) m.size
            ++ optional "reference"
                (\r ->
                    Encode.object
                        (( "key", bytes r.key )
                            :: optional "path" Encode.string r.path
                            ++ optional "url" Encode.string r.url
                            ++ optional "sha256" bytes r.sha256
                            ++ optional "encSha256" bytes r.encSha256
                            ++ optional "length" Encode.int r.length
                        )
                )
                m.reference
        )


mediaDecoder : Decode.Decoder Message.MediaMessage
mediaDecoder =
    let
        optional name decoder =
            Decode.maybe (Decode.field name decoder)

        bytes =
            Decode.string
                |> Decode.andThen
                    (\s ->
                        case Base64.toBytes s of
                            Just b ->
                                Decode.succeed b

                            Nothing ->
                                Decode.fail "invalid base64"
                    )

        kind =
            Decode.string
                |> Decode.andThen
                    (\s ->
                        case List.filter (\k -> Message.kindToString k == s) [ Message.Image, Message.Video, Message.Audio, Message.Document, Message.Sticker ] of
                            k :: _ ->
                                Decode.succeed k

                            [] ->
                                Decode.fail ("unknown media kind " ++ s)
                    )

        reference =
            Decode.map6 MediaCrypto.Reference
                (Decode.field "key" bytes)
                (optional "path" Decode.string)
                (optional "url" Decode.string)
                (optional "sha256" bytes)
                (optional "encSha256" bytes)
                (optional "length" Decode.int)
    in
    Decode.map2 (<|)
        (Decode.map8 Message.MediaMessage
            (Decode.field "kind" kind)
            (optional "caption" Decode.string)
            (optional "mimetype" Decode.string)
            (optional "name" Decode.string)
            (optional "thumbnail" bytes)
            (optional "reference" reference)
            (optional "timestamp" Decode.int)
            (optional "voice" (Decode.map2 Message.Voice (Decode.field "seconds" Decode.int) (Decode.field "waveform" bytes)))
        )
        (optional "size" (Decode.map2 (\width height -> { width = width, height = height }) (Decode.field "width" Decode.int) (Decode.field "height" Decode.int)))
