module StorageTest exposing (suite)

{-| What the client keeps in IndexedDB reads back as it was written.
-}

import Bytes.Encode
import Curve25519
import Dict
import Drbg
import Expect
import Hex
import Json.Decode
import Json.Encode
import Test
import WhatsApp.Chat as Chat
import WhatsApp.Creds as Creds
import WhatsApp.Device as Device


suite : Test.Test
suite =
    Test.describe "Storage"
        [ Test.test "an unpaired device round-trips" <|
            \() ->
                Device.Unpaired creds
                    |> roundTrip
                    |> Result.map summary
                    |> Expect.equal (Ok (summary (Device.Unpaired creds)))
        , Test.test "a paired device round-trips with its account" <|
            \() ->
                Device.Paired creds account
                    |> roundTrip
                    |> Result.map summary
                    |> Expect.equal (Ok (summary (Device.Paired creds account)))
        , Test.test "an unpaired device waiting for a pairing code round-trips with it" <|
            \() ->
                Device.Unpaired { creds | code = Just { text = "1MN5YX5S", jid = "15551234567@s.whatsapp.net" } }
                    |> roundTrip
                    |> Result.map summary
                    |> Expect.equal (Ok (summary (Device.Unpaired { creds | code = Just { text = "1MN5YX5S", jid = "15551234567@s.whatsapp.net" } })))
        , Test.test "a device stored before pairing codes still loads, with a pairing key derived from its noise key" <|
            \() ->
                let
                    old =
                        Device.Paired creds account |> Device.encode |> withoutPairing

                    pairing value =
                        Json.Decode.decodeValue Device.decoder value
                            |> Result.map (Device.creds >> .pairing)
                            |> Result.map (\k -> ( Hex.fromBytes k.public, Curve25519.publicKey k.private |> Maybe.map Hex.fromBytes ))
                in
                Expect.all
                    [ \_ -> Json.Decode.decodeValue Device.decoder old |> Result.map (summary >> List.take 15) |> Expect.equal (Ok (List.take 15 (summary (Device.Paired creds account))))
                    , \_ -> pairing old |> Result.map (\( public, derived ) -> Just public == derived) |> Expect.equal (Ok True)
                    , \_ -> pairing old |> Expect.equal (pairing (withoutPairing (Device.encode (Device.Paired creds account))))
                    , \_ -> pairing old |> Result.map Tuple.first |> Expect.notEqual (Ok (Hex.fromBytes creds.pairing.public))
                    ]
                    ()
        , Test.test "a chat entry round-trips" <|
            \() ->
                Json.Decode.decodeValue Chat.decoder (Chat.encode entry)
                    |> Expect.equal (Ok entry)
        , Test.test "an info line round-trips as one" <|
            \() ->
                Json.Decode.decodeValue Chat.decoder (Chat.encode { entry | kind = Chat.Info })
                    |> Expect.equal (Ok { entry | kind = Chat.Info })
        , Test.test "a poll stored before votes were kept has none" <|
            \() ->
                case Json.Decode.decodeString Chat.decoder """{"chat":"1@s.whatsapp.net","id":"A","sender":"2@s.whatsapp.net","fromMe":true,"timestamp":1,"text":"Dinner?","status":"Sent","kind":"poll","poll":{"options":["a","b"],"multiple":false,"secret":"Cgs="}}""" |> Result.map .kind of
                    Ok (Chat.Poll _ votes) ->
                        Expect.equal Dict.empty votes

                    other ->
                        Expect.fail (Debug.toString other)
        , Test.test "a poll round-trips with its answers, secret and votes" <|
            \() ->
                let
                    votes =
                        Dict.fromList [ ( "1@s.whatsapp.net", { name = Just "Ana", options = [ "Yes" ] } ), ( "2@lid", { name = Nothing, options = [ "Yes", "No" ] } ) ]
                in
                case Json.Decode.decodeValue Chat.decoder (Chat.encode { entry | kind = Chat.Poll { options = [ "Yes", "No" ], multiple = True, secret = Hex.toBytes "0a0b" } votes }) |> Result.map .kind of
                    Ok (Chat.Poll poll counted) ->
                        ( ( poll.options, poll.multiple ), Hex.fromBytes poll.secret, counted ) |> Expect.equal ( ( [ "Yes", "No" ], True ), "0a0b", votes )

                    other ->
                        Expect.fail (Debug.toString other)
        , Test.test "an entry stored without a status counts as sent (ours) or read (theirs)" <|
            \() ->
                [ False, True ]
                    |> List.map
                        (\fromMe ->
                            Json.Decode.decodeString Chat.decoder
                                ("{\"chat\":\"1@s.whatsapp.net\",\"id\":\"A\",\"sender\":\"1@s.whatsapp.net\",\"fromMe\":"
                                    ++ (if fromMe then
                                            "true"

                                        else
                                            "false"
                                       )
                                    ++ ",\"timestamp\":100,\"text\":\"hola\"}"
                                )
                                |> Result.map .status
                        )
                    |> Expect.equal [ Ok Chat.Read, Ok Chat.Sent ]
        , Test.test "chats are listed most recent first, named after the other side" <|
            \() ->
                Chat.empty
                    |> Chat.insert entry
                    |> Chat.insert { entry | chat = "2@s.whatsapp.net", id = "B", timestamp = 200, name = Just "Bea" }
                    |> Chat.insert { entry | id = "C", timestamp = 150, fromMe = True, name = Nothing }
                    |> Chat.summaries
                    |> List.map (\s -> ( s.jid, s.name, s.last.id ))
                    |> Expect.equal [ ( "2@s.whatsapp.net", Just "Bea", "B" ), ( "1@s.whatsapp.net", Just "Ana", "C" ) ]
        , Test.test "a chat's summary goes by time, not by id: the latest message, the latest name, the unread count" <|
            \() ->
                Chat.empty
                    |> Chat.insert { entry | id = "Z", timestamp = 100, name = Just "Old", status = Chat.Delivered }
                    |> Chat.insert { entry | id = "M", timestamp = 200, name = Just "New", status = Chat.Delivered }
                    |> Chat.insert { entry | id = "B", timestamp = 250, name = Nothing, status = Chat.Read }
                    |> Chat.insert { entry | id = "A", timestamp = 300, fromMe = True, name = Just "Me", status = Chat.Sent }
                    |> Chat.summaries
                    |> List.map (\s -> ( s.name, s.last.id, s.unread ))
                    |> Expect.equal [ ( Just "New", "A", 2 ) ]
        , Test.test "a chat's messages are oldest first" <|
            \() ->
                Chat.empty
                    |> Chat.insert { entry | id = "late", timestamp = 300 }
                    |> Chat.insert entry
                    |> Chat.messages "1@s.whatsapp.net"
                    |> List.map .id
                    |> Expect.equal [ "A", "late" ]
        , Test.test "a reply with reactions, edited, round-trips" <|
            \() ->
                let
                    changed =
                        { entry
                            | quote = Just { id = "Q", sender = Just "2@s.whatsapp.net", text = Just "¿hola?" }
                            , reactions = Dict.fromList [ ( "1@s.whatsapp.net", "👍" ), ( "2@s.whatsapp.net", "❤️" ) ]
                            , revision = Chat.Edited
                        }
                in
                Json.Decode.decodeValue Chat.decoder (Chat.encode changed)
                    |> Expect.equal (Ok changed)
        , Test.test "a deleted entry and a notice round-trip" <|
            \() ->
                [ { entry | revision = Chat.Deleted }, { entry | timer = Just 604800 } ]
                    |> List.map (\e -> Json.Decode.decodeValue Chat.decoder (Chat.encode e))
                    |> Expect.equal [ Ok { entry | revision = Chat.Deleted }, Ok { entry | timer = Just 604800 } ]
        , Test.test "entries stored before replies and reactions read as plain originals" <|
            \() ->
                Json.Decode.decodeString Chat.decoder "{\"chat\":\"1@s.whatsapp.net\",\"id\":\"A\",\"sender\":\"1@s.whatsapp.net\",\"name\":\"Ana\",\"fromMe\":false,\"timestamp\":100,\"text\":\"hola\"}"
                    |> Expect.equal (Ok { entry | status = Chat.Read })
        , Test.test "a chat's disappearing timer is the one its latest notice set" <|
            \() ->
                Chat.empty
                    |> Chat.insert entry
                    |> Chat.insert { entry | id = "on", timestamp = 110, timer = Just 86400 }
                    |> Chat.insert { entry | id = "off", timestamp = 120, timer = Just 0 }
                    |> Chat.insert { entry | id = "again", timestamp = 130, timer = Just 604800 }
                    |> Chat.insert { entry | id = "later", timestamp = 140 }
                    |> Chat.timer "1@s.whatsapp.net"
                    |> Expect.equal 604800
        ]


roundTrip : Device.Device -> Result Json.Decode.Error Device.Device
roundTrip device =
    Json.Decode.decodeValue Device.decoder (Device.encode device)


{-| Everything a device holds, as comparable strings (no `Bytes` equality).
-}
summary : Device.Device -> List String
summary device =
    let
        c =
            Device.creds device

        keys =
            [ Hex.fromBytes c.noise.public
            , Hex.fromBytes c.noise.private
            , Hex.fromBytes c.identity.public
            , Hex.fromBytes c.identity.private
            , String.fromInt c.signedPreKey.id
            , Hex.fromBytes c.signedPreKey.keys.private
            , Hex.fromBytes c.signedPreKey.signature
            , String.fromInt c.registrationId
            , Hex.fromBytes c.advSecret
            , String.fromInt c.nextPreKeyId
            , Hex.fromBytes c.pairing.public
            , Hex.fromBytes c.pairing.private
            , c.code |> Maybe.map (\code -> code.text ++ " " ++ code.jid) |> Maybe.withDefault "-"
            ]
    in
    case device of
        Device.Unpaired _ ->
            "unpaired" :: keys

        Device.Paired _ a ->
            "paired"
                :: a.jid
                :: Maybe.withDefault "-" a.lid
                :: Maybe.withDefault "-" a.name
                :: Maybe.withDefault "-" a.platform
                :: Hex.fromBytes a.details
                :: Hex.fromBytes a.signatureKey
                :: Hex.fromBytes a.signature
                :: Hex.fromBytes a.deviceSignature
                :: String.fromInt a.keyIndex
                :: keys


{-| A stored device as an older version wrote it: no pairing key pair.
-}
withoutPairing : Json.Encode.Value -> Json.Encode.Value
withoutPairing value =
    let
        object =
            Json.Decode.keyValuePairs Json.Decode.value
    in
    case Json.Decode.decodeValue object value of
        Ok fields ->
            Json.Encode.object
                (List.map
                    (\( name, field ) ->
                        if name == "creds" then
                            ( name
                            , Json.Decode.decodeValue object field
                                |> Result.map (List.filter (\( key, _ ) -> key /= "pairing") >> Json.Encode.object)
                                |> Result.withDefault field
                            )

                        else
                            ( name, field )
                    )
                    (List.reverse fields)
                )

        Err _ ->
            value


creds : Creds.Creds
creds =
    case Creds.generate (Drbg.fromSeed (Bytes.Encode.encode (Bytes.Encode.sequence (List.repeat 32 (Bytes.Encode.unsignedInt8 42))))) of
        Just ( c, _ ) ->
            c

        Nothing ->
            Debug.todo "keys"


account : Device.Account
account =
    { jid = "15551234567:7@s.whatsapp.net"
    , lid = Just "98765:7@lid"
    , name = Nothing
    , platform = Just "android"
    , details = Hex.toBytes "0807"
    , signatureKey = Hex.toBytes "01020304"
    , signature = Hex.toBytes "aa"
    , deviceSignature = Hex.toBytes "bb"
    , keyIndex = 1
    }


entry : Chat.Entry
entry =
    { chat = "1@s.whatsapp.net", id = "A", sender = "1@s.whatsapp.net", name = Just "Ana", fromMe = False, timestamp = 100, text = "hola", kind = Chat.Said, status = Chat.Delivered, quote = Nothing, reactions = Dict.empty, revision = Chat.Original, timer = Nothing }
