module EndToEndTest exposing (suite)

{-| The whole app against `FakeWhatsApp`, with the JavaScript side (IndexedDB,
WebSocket, localStorage) simulated in Elm: every value the app sends out is
answered the way `main.ts` would, until the app goes quiet. HTTP requests go
to the fake's media CDN (bodies travel base64-encoded through
`SimulatedEffect.Http`, which only speaks strings).
-}

import Base64
import Browser.Events
import Bytes
import Bytes.Encode
import Dict
import Expect
import FakeWhatsApp
import Hex
import Html.Attributes
import Http
import InteropPorts
import Json.Decode
import Json.Encode
import Main
import ProgramTest
import Protobuf.Encode
import SimulatedEffect.Cmd
import SimulatedEffect.Http
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import SimulatedEffect.Process
import SimulatedEffect.Task
import Test
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Test.Http
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
import WhatsApp.Device as Device
import WhatsApp.MediaCrypto as MediaCrypto
import WhatsApp.Message as Message


suite : Test.Test
suite =
    Test.describe "End to end"
        [ Test.test "links a new device by QR code" <|
            \() ->
                fresh
                    |> clickButton "Link WhatsApp"
                    |> expectView [ Selector.text "WhatsApp → Settings → Linked devices → Link a device" ]
        , Test.test "scanning the QR links the device, logs in and uploads pre-keys" <|
            \() ->
                linked
                    |> Expect.all
                        [ expectView [ Selector.text ("Online as " ++ FakeWhatsApp.phoneJid) ]
                        , \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal 812
                        , \run -> sentTags run |> List.member "pair-device-sign" |> Expect.equal True
                        , \run -> sentTags run |> List.filter (\t -> t == "ack" || t == "offline_batch") |> Expect.equal [ "ack", "offline_batch" ]
                        , \run -> storedDevice run |> Maybe.map isPaired |> Expect.equal (Just True)
                        ]
        , Test.test "a linked device logs straight back in after a reload" <|
            \() ->
                linked
                    |> reload
                    |> Expect.all
                        [ expectView [ Selector.text ("Online as " ++ FakeWhatsApp.phoneJid) ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "WhatsApp → Settings → Linked devices → Link a device" ] run.test
                        , \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal 812
                        ]
        , Test.test "a message from a contact shows up under their name" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> Expect.all
                        [ expectView [ Selector.text "Ana" ]
                        , expectView [ Selector.text "hola!" ]
                        , \run -> acks run |> Expect.equal [ ( "message", Nothing ) ]
                        , \run -> sentTags run |> List.member "receipt" |> Expect.equal True
                        ]
        , Test.test "messages after the first use the session it started" <|
            \() ->
                linked
                    |> contactSends "one"
                    |> contactSends "two"
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectView [ Selector.text "one" ]
                        , expectView [ Selector.text "two" ]
                        , \run -> acks run |> Expect.equal [ ( "message", Nothing ), ( "message", Nothing ) ]
                        ]
        , Test.test "received messages are still there after a reload" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> reload
                    |> expectView [ Selector.text "hola!" ]
        , Test.test "sending reaches the contact, with a copy on our phone" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Nothing, "hi Ana" ) ]
                        , \run -> FakeWhatsApp.inbox "15551234567@s.whatsapp.net" run.world.server |> Expect.equal [ ( Just FakeWhatsApp.anaJid, "hi Ana" ) ]
                        , expectView [ Selector.text "hi Ana" ]
                        ]
        , Test.test "a reply goes over the session the contact started" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> say "hola Ana"
                    |> say "¿qué tal?"
                    |> (\run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server)
                    |> Expect.equal [ ( Nothing, "hola Ana" ), ( Nothing, "¿qué tal?" ) ]
        , Test.test "a group message shows under the group's subject, with who wrote it" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hola grupo")
                    |> openChat "Weekend plans"
                    |> Expect.all
                        [ expectView [ Selector.text "Weekend plans" ]
                        , expectView [ Selector.text "Bob" ]
                        , expectView [ Selector.text "hola grupo" ]
                        , \run -> acks run |> Expect.equal [ ( "message", Nothing ) ]
                        , \run -> metadataQueries run |> Expect.equal [ FakeWhatsApp.groupJid ]
                        ]
        , Test.test "a group keeps its subject after a reload" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hola grupo")
                    |> reload
                    |> expectView [ Selector.text "Weekend plans" ]
        , Test.test "sending to a group reaches every member, with our sender key" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.anaJid "¿quedamos?")
                    |> openChat "Weekend plans"
                    |> say "hi all"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "hi all" ) ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.bobJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "hi all" ) ]
                        , \run -> FakeWhatsApp.inbox "15551234567@s.whatsapp.net" run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "hi all" ) ]
                        , \run ->
                            groupStanzas run
                                |> Expect.equal
                                    [ { encs = [ "skmsg" ]
                                      , to = [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ]
                                      , identity = True
                                      , addressing = Just "pn"
                                      }
                                    ]
                        , \run -> metadataQueries run |> Expect.equal [ FakeWhatsApp.groupJid ]
                        , expectView [ Selector.text "hi all" ]
                        ]
        , Test.test "a second group message reuses the sender key" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.anaJid "¿quedamos?")
                    |> openChat "Weekend plans"
                    |> say "one"
                    |> say "two"
                    |> Expect.all
                        [ \run -> groupStanzas run |> List.map .to |> Expect.equal [ [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ], [] ]
                        , \run -> groupStanzas run |> List.map .identity |> Expect.equal [ True, False ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.bobJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "one" ), ( Just FakeWhatsApp.groupJid, "two" ) ]
                        ]
        , Test.test "a refused group message hands our sender key to everybody again" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.anaJid "¿quedamos?")
                    |> openChat "Weekend plans"
                    |> say "one"
                    |> fromServer FakeWhatsApp.refuseNext
                    |> say "two"
                    |> say "three"
                    |> Expect.all
                        [ \run -> groupStanzas run |> List.map .to |> Expect.equal [ [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ], [], [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ] ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.bobJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "one" ), ( Just FakeWhatsApp.groupJid, "three" ) ]
                        , expectView [ Selector.attribute (Html.Attributes.attribute "aria-label" "Failed") ]
                        ]
        , Test.test "who holds our sender key survives a reload" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.anaJid "¿quedamos?")
                    |> openChat "Weekend plans"
                    |> say "one"
                    |> reload
                    |> openChat "Weekend plans"
                    |> say "two"
                    |> Expect.all
                        [ \run -> groupStanzas run |> List.map .to |> Expect.equal [ [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ], [] ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "one" ), ( Just FakeWhatsApp.groupJid, "two" ) ]
                        ]
        , Test.test "after someone is removed, the next message goes out under a new key" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hola grupo")
                    |> openChat "Weekend plans"
                    |> say "one"
                    |> fromServer (FakeWhatsApp.removeMember FakeWhatsApp.bobJid)
                    |> say "two"
                    |> Expect.all
                        [ expectView [ Selector.text "Ana removed Bob" ]
                        , \run -> groupStanzas run |> List.map .to |> Expect.equal [ [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ], [ FakeWhatsApp.anaJid, "15551234567@s.whatsapp.net" ] ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "one" ), ( Just FakeWhatsApp.groupJid, "two" ) ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.bobJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "one" ) ]
                        ]
        , Test.test "someone gone from the metadata on the next connection means a new key too" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hola grupo")
                    |> openChat "Weekend plans"
                    |> say "one"
                    |> (\run -> { run | world = (\w -> { w | server = FakeWhatsApp.leaves FakeWhatsApp.bobJid w.server }) run.world })
                    |> reload
                    |> openChat "Weekend plans"
                    |> say "two"
                    |> Expect.all
                        [ \run -> metadataQueries run |> Expect.equal [ FakeWhatsApp.groupJid, FakeWhatsApp.groupJid ]
                        , \run -> groupStanzas run |> List.map .to |> Expect.equal [ [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid, "15551234567@s.whatsapp.net" ], [ FakeWhatsApp.anaJid, "15551234567@s.whatsapp.net" ] ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "one" ), ( Just FakeWhatsApp.groupJid, "two" ) ]
                        ]
        , Test.test "someone added gets our sender key with the next message" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.removeMember FakeWhatsApp.bobJid)
                    |> openChat "Weekend plans"
                    |> say "one"
                    |> fromServer (FakeWhatsApp.addMember FakeWhatsApp.bobJid)
                    |> say "two"
                    |> Expect.all
                        [ expectView [ Selector.text "Ana added +4915550002" ]
                        , \run -> groupStanzas run |> List.map .to |> Expect.equal [ [ FakeWhatsApp.anaJid, "15551234567@s.whatsapp.net" ], [ FakeWhatsApp.bobJid ] ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.bobJid run.world.server |> Expect.equal [ ( Just FakeWhatsApp.groupJid, "two" ) ]
                        ]
        , Test.test "a renamed group shows its new subject, and a line saying so" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hola grupo")
                    |> fromServer (FakeWhatsApp.renameGroup "Road trip")
                    |> openChat "Road trip"
                    |> Expect.all
                        [ expectView [ Selector.text "Ana changed the subject to “Road trip”" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "Weekend plans" ] run.test
                        ]
        , Test.test "the QR code expires when every ref has been shown" <|
            \() ->
                fresh
                    |> clickButton "Link WhatsApp"
                    |> elapse Client.RotateQr
                    |> elapse Client.RotateQr
                    |> expectView [ Selector.text "The QR code expired." ]
        , Test.test "an image from a contact is downloaded and shown" <|
            \() ->
                linked
                    |> contactSendsMedia { kind = Message.Image, content = picture, mimetype = "image/png", caption = Just "a cat", name = Nothing }
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectView [ Selector.tag "img", Selector.attribute (Html.Attributes.src ("data:image/png;base64," ++ Base64.fromBytes picture)) ]
                        , expectView [ Selector.text "[image] a cat" ]
                        ]
        , Test.test "a document shows its thumbnail, and downloads on demand" <|
            \() ->
                linked
                    |> contactSendsMedia { kind = Message.Document, content = picture, mimetype = "application/pdf", caption = Nothing, name = Just "report.pdf" }
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectView [ Selector.tag "img", Selector.attribute (Html.Attributes.alt "Thumbnail") ]
                        , expectView [ Selector.tag "button", Selector.containing [ Selector.text "Download" ] ]
                        , clickButton "Download" >> expectView [ Selector.tag "a", Selector.attribute (Html.Attributes.href ("data:application/pdf;base64," ++ Base64.fromBytes picture)) ]
                        ]
        , Test.test "a received file whose blob is gone can't be had" <|
            \() ->
                linked
                    |> contactSendsMedia { kind = Message.Document, content = picture, mimetype = "application/pdf", caption = Nothing, name = Just "report.pdf" }
                    |> openChat "Ana"
                    |> withServer FakeWhatsApp.forgetMedia
                    |> clickButton "Download"
                    |> expectView [ Selector.text "Couldn't get the file: HTTP 404" ]
        , Test.test "a picked file is uploaded and sent: Ana decrypts the message and the file" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> pickFile { name = "notes.txt", mimetype = "text/plain", content = picture }
                    |> Expect.all
                        [ \run ->
                            FakeWhatsApp.media FakeWhatsApp.anaJid run.world.server
                                |> List.map
                                    (\m ->
                                        ( ( Message.kindToString m.kind, m.name, m.mimetype )
                                        , m.reference
                                            |> Maybe.andThen (\r -> FakeWhatsApp.download r run.world.server |> Maybe.map (MediaCrypto.decrypt MediaCrypto.Document r))
                                            |> Maybe.map (Result.map Base64.fromBytes)
                                        )
                                    )
                                |> Expect.equal [ ( ( "document", Just "notes.txt", Just "text/plain" ), Just (Ok (Base64.fromBytes picture)) ) ]
                        , \run -> FakeWhatsApp.media "15551234567@s.whatsapp.net" run.world.server |> List.map .name |> Expect.equal [ Just "notes.txt" ]
                        , expectView [ Selector.tag "a", Selector.attribute (Html.Attributes.download "notes.txt") ]
                        , \run -> sentMessageTypes run |> Expect.equal [ ( "media", [ "document", "document" ] ) ]
                        ]
        , Test.test "a picked file goes to a group under our sender key, mediatype on every enc" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.anaJid "¿quedamos?")
                    |> openChat "Weekend plans"
                    |> pickFile { name = "notes.txt", mimetype = "text/plain", content = picture }
                    |> Expect.all
                        [ \run -> FakeWhatsApp.media FakeWhatsApp.bobJid run.world.server |> List.map .name |> Expect.equal [ Just "notes.txt" ]
                        , \run -> FakeWhatsApp.media FakeWhatsApp.anaJid run.world.server |> List.map .name |> Expect.equal [ Just "notes.txt" ]
                        , \run ->
                            FakeWhatsApp.received run.world.server
                                |> List.filter (\node -> node.tag == "message" && BinaryNode.attr "to" node == Just FakeWhatsApp.groupJid)
                                |> List.map
                                    (\node ->
                                        ( BinaryNode.attr "type" node
                                        , List.filterMap (BinaryNode.attr "mediatype") (BinaryNode.children "enc" node)
                                        , BinaryNode.child "participants" node
                                            |> Maybe.map (BinaryNode.children "to" >> List.filterMap (BinaryNode.child "enc") >> List.filterMap (BinaryNode.attr "mediatype"))
                                            |> Maybe.withDefault []
                                        )
                                    )
                                |> Expect.equal [ ( Just "media", [ "document" ], [ "document", "document", "document" ] ) ]
                        ]
        , Test.test "history sync imports the phone's chats" <|
            \() ->
                linked
                    |> phoneSendsHistory history
                    |> Expect.all
                        [ expectView [ Selector.text "Bob" ]
                        , openChat "Bob" >> expectView [ Selector.text "are you coming?" ]
                        , openChat "Bob" >> expectView [ Selector.text "on my way" ]
                        , \run -> sentReceipts run |> List.member ( "hist_sync", "15551234567@s.whatsapp.net" ) |> Expect.equal True
                        , \run -> Dict.keys run.world.db |> List.filter (String.startsWith "message:120363000000000000@g.us:") |> List.length |> Expect.equal 520
                        , reload >> openChat "Bob" >> expectView [ Selector.text "are you coming?" ]
                        ]
        , Test.test "links with a pairing code typed on the phone instead of a QR" <|
            \() ->
                fresh
                    |> requestCode "+1 (555) 123-4567"
                    |> Expect.all
                        [ \run -> expectView [ Selector.text (codeShown run) ] run
                        , expectView [ Selector.text "Link with phone number instead" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.tag "svg" ] run.test
                        , \run -> companionReg run |> Expect.equal [ ( "companion_hello", "15551234567@s.whatsapp.net" ) ]
                        ]
        , Test.test "the phone confirming the code links the device, logs in and uploads pre-keys" <|
            \() ->
                fresh
                    |> requestCode "+1 (555) 123-4567"
                    |> typeCode
                    |> Expect.all
                        [ expectView [ Selector.text ("Online as " ++ FakeWhatsApp.phoneJid) ]
                        , \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal 812
                        , \run -> companionReg run |> Expect.equal [ ( "companion_hello", "15551234567@s.whatsapp.net" ), ( "companion_finish", "15551234567@s.whatsapp.net" ) ]
                        , \run -> sentTags run |> List.member "pair-device-sign" |> Expect.equal True
                        , \run -> storedDevice run |> Maybe.map (\d -> ( isPaired d, (Device.creds d).code )) |> Expect.equal (Just ( True, Nothing ))
                        ]
        , Test.test "a wrong code typed on the phone does not link" <|
            \() ->
                fresh
                    |> requestCode "15551234567"
                    |> enterCode "AAAAAAAA"
                    |> Expect.all
                        [ expectView [ Selector.text "Linking failed: the phone did not accept the pairing code" ]
                        , \run -> storedDevice run |> Maybe.map isPaired |> Expect.equal (Just False)
                        ]
        , Test.test "the pairing code expires with the server's refs" <|
            \() ->
                fresh
                    |> requestCode "15551234567"
                    |> elapse Client.RotateQr
                    |> elapse Client.RotateQr
                    |> expectView [ Selector.text "The pairing code expired." ]
        , Test.test "opening a chat subscribes to the contact's presence and shows when they were last seen" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> Expect.all
                        [ \run -> presences run |> Expect.equal [ [ ( "type", "subscribe" ), ( "to", FakeWhatsApp.anaJid ) ] ]
                        , expectView [ Selector.text "last seen 2025-12-14 08:13 UTC" ]
                        ]
        , Test.test "a contact coming online and going away shows in the chat header" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> contactOnline True
                    |> Expect.all
                        [ expectView [ Selector.text "online" ]
                        , \run -> contactOnline False run |> expectView [ Selector.text "last seen 2025-12-14 08:15 UTC" ]
                        ]
        , Test.test "a contact typing shows, and clears when they pause" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> contactTyping True
                    |> Expect.all
                        [ expectView [ Selector.text "typing…" ]
                        , \run ->
                            contactTyping False run
                                |> Expect.all
                                    [ \paused -> ProgramTest.expectViewHasNot [ Selector.text "typing…" ] paused.test
                                    , expectView [ Selector.text "online" ]
                                    ]
                        ]
        , Test.test "typing tells the contact once, then that we paused when we stop" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> typeDraft "h"
                    |> typeDraft "ho"
                    |> typeDraft "hol"
                    |> Expect.all
                        [ \run -> chatstates run |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ) ]
                        , \run -> wait 4000 run |> chatstates |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ) ]
                        , \run -> wait 5000 run |> chatstates |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ), ( FakeWhatsApp.anaJid, "paused" ) ]
                        ]
        , Test.test "sending what we typed stops the typing indicator" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> Expect.all
                        [ \run -> chatstates run |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ), ( FakeWhatsApp.anaJid, "paused" ) ]
                        , \run -> wait 5000 run |> chatstates |> Expect.equal [ ( FakeWhatsApp.anaJid, "composing" ), ( FakeWhatsApp.anaJid, "paused" ) ]
                        ]
        , Test.test "setting our push name announces us as available under it" <|
            \() ->
                linked
                    |> setName "Rick"
                    |> Expect.all
                        [ expectView [ Selector.text "Online as Rick" ]
                        , \run -> presences run |> Expect.equal [ [ ( "name", "Rick" ), ( "type", "available" ) ] ]
                        , \run -> storedDevice run |> Maybe.andThen accountName |> Expect.equal (Just "Rick")
                        ]
        , Test.test "with a push name, logging in announces us, and leaving the page says we are away" <|
            \() ->
                linked
                    |> setName "Rick"
                    |> reload
                    |> visibility Browser.Events.Hidden
                    |> Expect.all
                        [ expectView [ Selector.text "Online as Rick" ]
                        , \run -> presences run |> Expect.equal [ [ ( "name", "Rick" ), ( "type", "available" ) ], [ ( "name", "Rick" ), ( "type", "available" ) ], [ ( "name", "Rick" ), ( "type", "unavailable" ) ] ]
                        ]
        , Test.test "a server whose certificates don't lead to the root key is refused" <|
            \() ->
                start Dict.empty FakeWhatsApp.new { url = "wss://whatsapp.test/ws/chat", root = untrustedRoot }
                    |> clickButton "Link WhatsApp"
                    |> expectView [ Selector.text "The secure handshake failed." ]
        , receipts
        , retries
        , keys
        , content
        , appState
        ]


receipts : Test.Test
receipts =
    Test.describe "Receipts"
        [ Test.test "our message is sent once the server acks it, at the server's time" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> Expect.all
                        [ ticks "Sent" 1
                        , \run ->
                            storedEntries run
                                |> List.map (\e -> ( e.text, e.status ))
                                |> Expect.equal [ ( "hi Ana", Chat.Sent ) ]
                        , \run ->
                            storedEntries run
                                |> List.map .timestamp
                                |> Expect.equal [ 1765700001 ]
                        ]
        , Test.test "delivery and read receipts move our message on, and it stays read" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> serverDoes (FakeWhatsApp.contactReceipt Nothing)
                    |> Expect.all
                        [ ticks "Delivered" 1
                        , \run ->
                            run
                                |> serverDoes (FakeWhatsApp.contactReceipt (Just "read"))
                                |> reload
                                |> openChatWith FakeWhatsApp.anaJid
                                |> ticks "Read" 1
                        , \run -> sentNodes "ack" [ ( "class", "receipt" ) ] run |> List.length |> Expect.equal 1
                        ]
        , Test.test "a late delivery receipt doesn't undo a read" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi Ana"
                    |> serverDoes (FakeWhatsApp.contactReceipt (Just "read"))
                    |> serverDoes (FakeWhatsApp.contactReceipt Nothing)
                    |> ticks "Read" 1
        , Test.test "one receipt covers the messages in its list" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "one"
                    |> say "two"
                    |> serverDoes (FakeWhatsApp.contactReceipt (Just "read"))
                    |> Expect.all
                        [ ticks "Read" 2
                        , \run ->
                            sentNodes "ack" [ ( "class", "receipt" ) ] run
                                |> List.length
                                |> Expect.equal 1
                        ]
        , Test.test "unread messages are counted in the chat list" <|
            \() ->
                linked
                    |> contactSends "one"
                    |> contactSends "two"
                    |> Expect.all
                        [ \run -> ProgramTest.expectView (Query.find [ labelled "Unread" ] >> Query.has [ Selector.text "2" ]) run.test
                        , \run -> sentNodes "receipt" [ ( "type", "read" ) ] run |> Expect.equal []
                        ]
        , Test.test "opening a chat reads it: one read receipt for its unread messages" <|
            \() ->
                linked
                    |> contactSends "one"
                    |> contactSends "two"
                    |> openChat "Ana"
                    |> Expect.all
                        [ \run -> ProgramTest.expectView (Query.findAll [ labelled "Unread" ] >> Query.count (Expect.equal 0)) run.test
                        , \run ->
                            sentNodes "receipt" [ ( "type", "read" ) ] run
                                |> List.map (\node -> ( node.attrs, listed node ))
                                |> Expect.equal
                                    [ ( [ ( "id", "ANAserver.10" ), ( "t", "1765700120" ), ( "to", FakeWhatsApp.anaJid ), ( "type", "read" ) ], [ "ANAserver.11" ] ) ]
                        , \run ->
                            run
                                |> reload
                                |> .test
                                |> ProgramTest.expectView (Query.findAll [ labelled "Unread" ] >> Query.count (Expect.equal 0))
                        ]
        , Test.test "what arrives in the open chat is read right away" <|
            \() ->
                linked
                    |> contactSends "one"
                    |> openChatWith FakeWhatsApp.anaJid
                    |> contactSends "two"
                    |> sentNodes "receipt" [ ( "type", "read" ) ]
                    |> List.map (\node -> ( BinaryNode.attr "id" node, listed node ))
                    -- server.11 is Ana's presence, answering the subscription opening her chat made
                    |> Expect.equal [ ( Just "ANAserver.10", [] ), ( Just "ANAserver.12", [] ) ]
        ]


retries : Test.Test
retries =
    Test.describe "Retries"
        [ Test.test "a message we can't decrypt gets a retry receipt and a nack, and shows once sent again" <|
            \() ->
                linked
                    |> serverDoes (FakeWhatsApp.contactSendsUnreadable { id = "LOST", text = "can you read me?" })
                    |> openChatWith FakeWhatsApp.anaJid
                    |> Expect.all
                        [ expectView [ Selector.text "can you read me?" ]
                        , \run -> acks run |> Expect.equal [ ( "message", Just "500" ), ( "message", Nothing ) ]
                        , \run ->
                            sentNodes "receipt" [ ( "type", "retry" ) ] run
                                |> List.map (\node -> ( node.attrs, List.map .tag (childNodes node), BinaryNode.child "retry" node |> Maybe.map .attrs ))
                                |> Expect.equal
                                    [ ( [ ( "id", "LOST" ), ( "type", "retry" ), ( "to", FakeWhatsApp.anaJid ) ]
                                      , [ "retry", "registration" ]
                                      , Just [ ( "count", "1" ), ( "id", "LOST" ), ( "t", "1765700060" ), ( "v", "1" ), ( "error", "0" ) ]
                                      )
                                    ]
                        ]
        , Test.test "the second retry carries our keys, with a fresh one-time pre-key" <|
            \() ->
                linked
                    |> serverDoes (FakeWhatsApp.contactSendsUnreadable { id = "LOST", text = "again?" })
                    |> serverDoes (FakeWhatsApp.contactSendsUnreadable { id = "LOST", text = "again?" })
                    |> Expect.all
                        [ \run ->
                            sentNodes "receipt" [ ( "type", "retry" ) ] run
                                |> List.map (\node -> ( BinaryNode.child "retry" node |> Maybe.andThen (BinaryNode.attr "count"), BinaryNode.child "keys" node |> Maybe.map (childNodes >> List.map .tag) ))
                                |> Expect.equal [ ( Just "1", Nothing ), ( Just "2", Just [ "type", "identity", "key", "skey", "device-identity" ] ) ]
                        , \run ->
                            case ( storedDevice run, sentNodes "receipt" [ ( "type", "retry" ) ] run |> List.reverse |> List.head |> Maybe.andThen (BinaryNode.child "keys") ) of
                                ( Just device, Just k ) ->
                                    { identity = k |> BinaryNode.child "identity" |> Maybe.andThen nodeHex
                                    , preKey = k |> BinaryNode.child "key" |> Maybe.andThen (BinaryNode.child "id") |> Maybe.andThen nodeHex
                                    , next = (Device.creds device).nextPreKeyId

                                    -- Ana's resend used it up
                                    , kept = Dict.member "pre-key:813" run.world.db
                                    }
                                        |> Expect.equal { identity = Just (Hex.fromBytes (Device.creds device).identity.public), preKey = Just "00032d", next = 814, kept = False }

                                _ ->
                                    Expect.fail "no device or no keys"
                        , \run -> acks run |> Expect.equal [ ( "message", Just "500" ), ( "message", Nothing ), ( "message", Just "500" ), ( "message", Nothing ) ]
                        ]
        , Test.test "after five retry receipts for a message we stop asking" <|
            \() ->
                List.foldl (\_ run -> serverDoes (FakeWhatsApp.contactSendsUnreadable { id = "LOST", text = "?" }) run) linked (List.range 1 6)
                    |> Expect.all
                        [ \run ->
                            sentNodes "receipt" [ ( "type", "retry" ) ] run
                                |> List.filterMap (BinaryNode.child "retry" >> Maybe.andThen (BinaryNode.attr "count"))
                                |> Expect.equal [ "1", "2", "3", "4", "5" ]
                        , \run -> acks run |> List.filter (\( _, error ) -> error == Just "500") |> List.length |> Expect.equal 6
                        ]
        , Test.test "a contact who can't decrypt ours gets it again over a session from fresh keys" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "first"
                    |> serverDoes (\server -> ( FakeWhatsApp.contactForgets { keys = False } server, [] ))
                    |> say "second"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Nothing, "first" ), ( Nothing, "second" ) ]
                        , \run ->
                            keyQueries run
                                |> Expect.equal [ [ ( "jid", FakeWhatsApp.anaJid ) ], [ ( "jid", FakeWhatsApp.anaJid ), ( "reason", "identity" ) ] ]
                        , \run ->
                            resent run
                                |> Expect.equal [ ( [ ( "id", secondId run ), ( "to", FakeWhatsApp.anaJid ), ( "type", "text" ) ], [ ( "v", "2" ), ( "type", "pkmsg" ), ( "count", "1" ) ], [ "enc", "device-identity" ] ) ]
                        ]
        , Test.test "the keys in a retry receipt start the session without asking the server" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "first"
                    |> serverDoes (\server -> ( FakeWhatsApp.contactForgets { keys = True } server, [] ))
                    |> say "second"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Nothing, "first" ), ( Nothing, "second" ) ]
                        , \run -> keyQueries run |> Expect.equal [ [ ( "jid", FakeWhatsApp.anaJid ) ] ]
                        ]
        , Test.test "after five resends of a message to a device we stop" <|
            \() ->
                let
                    sent =
                        linked
                            |> startChat FakeWhatsApp.anaJid
                            |> say "again and again"
                in
                List.foldl (\count run -> serverDoes (FakeWhatsApp.contactRetries { id = firstId run, count = count, keys = True }) run) sent (List.range 1 6)
                    |> Expect.all
                        [ \run -> resent run |> List.map (\( _, enc, _ ) -> enc) |> List.filterMap (List.filter (Tuple.first >> (==) "count") >> List.head) |> Expect.equal (List.map (\n -> ( "count", String.fromInt n )) (List.range 1 5))
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> List.length |> Expect.equal 6
                        ]
        , Test.test "a retry for a message we never sent is ignored" <|
            \() ->
                linked
                    |> serverDoes (FakeWhatsApp.contactRetries { id = "NEVER-SENT", count = 1, keys = False })
                    |> Expect.all
                        [ \run -> sentNodes "message" [] run |> Expect.equal []
                        , \run -> sentNodes "ack" [ ( "class", "receipt" ) ] run |> List.length |> Expect.equal 1
                        ]
        ]


keys : Test.Test
keys =
    Test.describe "Key maintenance"
        [ Test.test "the server running low on our pre-keys gets more" <|
            \() ->
                linked
                    |> serverDoes (FakeWhatsApp.serverCountsPreKeys 3)
                    |> Expect.all
                        [ \run -> FakeWhatsApp.preKeys run.world.server |> Expect.equal (812 + 5)
                        , \run -> sentNodes "ack" [ ( "class", "notification" ), ( "type", "encrypt" ) ] run |> List.length |> Expect.equal 1
                        , \run -> sentTags run |> List.filter ((==) "active") |> List.length |> Expect.equal 1
                        ]
        , Test.test "plenty of pre-keys left needs none" <|
            \() ->
                linked
                    |> serverDoes (FakeWhatsApp.serverCountsPreKeys 50)
                    |> (\run -> FakeWhatsApp.preKeys run.world.server)
                    |> Expect.equal 812
        , Test.test "a contact's new identity drops their sessions, and the next message starts afresh" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "before"
                    |> Expect.all
                        [ \run -> Dict.member "session:4915550001.0" run.world.db |> Expect.equal True
                        , \run ->
                            run
                                |> serverDoes FakeWhatsApp.contactReinstalls
                                |> (\r -> Dict.member "session:4915550001.0" r.world.db)
                                |> Expect.equal False
                        , \run ->
                            run
                                |> serverDoes FakeWhatsApp.contactReinstalls
                                |> say "after"
                                |> (\r -> FakeWhatsApp.inbox FakeWhatsApp.anaJid r.world.server)
                                |> Expect.equal [ ( Nothing, "after" ) ]
                        ]
        , Test.test "a contact removing a device drops its session" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hi"
                    |> serverDoes FakeWhatsApp.contactRemovesDevice
                    |> Expect.all
                        [ \run -> Dict.member "session:4915550001.0" run.world.db |> Expect.equal False
                        , \run -> sentNodes "ack" [ ( "class", "notification" ), ( "type", "devices" ) ] run |> List.length |> Expect.equal 1
                        ]
        ]


{-| Reactions, edits, deletes, replies and disappearing messages, both ways.
-}
content : Test.Test
content =
    Test.describe "message content"
        [ Test.test "a contact's reaction shows under the message" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> anaReacts "❤️"
                    |> openChat "Ana"
                    |> expectInMessage "hola!" [ reactions [ Selector.text "❤️" ] ]
        , Test.test "a contact taking their reaction back removes it" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> anaReacts "❤️"
                    |> anaReacts ""
                    |> openChat "Ana"
                    |> expectNotInMessage "hola!" [ reactions [] ]
        , Test.test "a contact's edit replaces the text, marked edited, and stays after a reload" <|
            \() ->
                linked
                    |> contactSends "see you at 5"
                    |> (\run -> anaSends (Message.edit { key = anaKey (firstReceivedId run), text = "see you at 6", timestamp = 1765700100000 }).bytes run)
                    |> reload
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectInMessage "see you at 6" [ Selector.containing [ Selector.text "edited" ] ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "see you at 5" ] run.test
                        ]
        , Test.test "a contact deleting a message for everyone leaves a note" <|
            \() ->
                linked
                    |> contactSends "oops"
                    |> (\run -> anaSends (Message.revoke (anaKey (firstReceivedId run))).bytes run)
                    |> openChat "Ana"
                    |> Expect.all
                        [ expectView [ Selector.text "This message was deleted" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "oops" ] run.test
                        ]
        , Test.test "a contact can't edit or delete our messages" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "mine"
                    |> (\run ->
                            run
                                |> anaSends (Message.edit { key = ourKey (firstSentId run), text = "hacked", timestamp = 1765700100000 }).bytes
                                |> anaSends (Message.revoke (ourKey (firstSentId run))).bytes
                       )
                    |> Expect.all
                        [ expectView [ Selector.text "mine" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "hacked" ] run.test
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "You deleted this message" ] run.test
                        ]
        , Test.test "a contact's reply shows the message it quotes" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "lunch?"
                    |> (\run ->
                            anaSends
                                (Message.words
                                    { text = "sure"
                                    , quote = Just { id = firstSentId run, participant = Just ourUser, message = Just (Message.Text "lunch?") }
                                    , expiration = 0
                                    }
                                ).bytes
                                run
                       )
                    |> expectInMessage "sure" [ Selector.containing [ Selector.text "lunch?" ] ]
        , Test.test "a contact turning on disappearing messages is noted, and our messages disappear too" <|
            \() ->
                linked
                    |> anaSends (Protobuf.Encode.encode (Protobuf.Encode.message [ ( 12, Protobuf.Encode.message [ ( 2, Protobuf.Encode.int32 3 ), ( 4, Protobuf.Encode.uint32 604800 ) ] ) ]))
                    |> openChat "Ana"
                    |> say "ok"
                    |> Expect.all
                        [ expectView [ Selector.text "Disappearing messages turned on: 7 days" ]
                        , \run -> lastFromUs run |> Maybe.map (\m -> ( m.body, m.context.expiration )) |> Expect.equal (Just ( Message.Text "ok", 604800 ))
                        ]
        , Test.test "replying quotes the message for the contact" <|
            \() ->
                linked
                    |> contactSends "lunch?"
                    |> openChat "Ana"
                    |> inMessage "lunch?" (ProgramTest.clickButton "Reply")
                    |> say "sure"
                    |> Expect.all
                        [ \run ->
                            lastFromUs run
                                |> Maybe.map (\m -> ( m.body, m.context.quote ))
                                |> Expect.equal (Just ( Message.Text "sure", Just { id = firstReceivedId run, participant = Just FakeWhatsApp.anaJid, message = Just (Message.Text "lunch?") } ))
                        , expectInMessage "sure" [ Selector.containing [ Selector.text "lunch?" ] ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "Replying to: lunch?" ] run.test
                        ]
        , Test.test "the quoted message shows above the composer until the reply is cancelled" <|
            \() ->
                linked
                    |> contactSends "lunch?"
                    |> openChat "Ana"
                    |> inMessage "lunch?" (ProgramTest.clickButton "Reply")
                    |> Expect.all
                        [ expectView [ Selector.text "Replying to: lunch?" ]
                        , clickButton "Cancel" >> .test >> ProgramTest.expectViewHasNot [ Selector.text "Replying to: lunch?" ]
                        ]
        , Test.test "reacting reaches the contact and our phone" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> inMessage "hola!" (ProgramTest.clickButton "React 👍")
                    |> Expect.all
                        [ \run -> lastFromUs run |> Maybe.andThen reactionOf |> Expect.equal (Just ( { chat = FakeWhatsApp.anaJid, fromMe = False, id = firstReceivedId run, participant = Nothing }, "👍" ))
                        , \run -> FakeWhatsApp.messages ourUser run.world.server |> List.reverse |> List.head |> Maybe.map (\m -> ( Maybe.andThen reactionOf (Just m) |> Maybe.map Tuple.second, m.destination )) |> Expect.equal (Just ( Just "👍", Just FakeWhatsApp.anaJid ))
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "reaction" ) ], [ Just "hide", Just "hide" ] ))
                        , expectInMessage "hola!" [ reactions [ Selector.text "👍" ] ]
                        ]
        , Test.test "reacting again takes our reaction back" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> inMessage "hola!" (ProgramTest.clickButton "React 👍")
                    |> inMessage "hola!" (ProgramTest.clickButton "Remove 👍")
                    |> Expect.all
                        [ \run -> lastFromUs run |> Maybe.andThen reactionOf |> Expect.equal (Just ( { chat = FakeWhatsApp.anaJid, fromMe = False, id = firstReceivedId run, participant = Nothing }, "" ))
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "reaction" ), ( "edit", "7" ) ], [ Just "hide", Just "hide" ] ))
                        , expectNotInMessage "hola!" [ reactions [] ]
                        ]
        , Test.test "editing our message reaches the contact as an edit" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "see you at 5"
                    |> inMessage "see you at 5" (ProgramTest.clickButton "Edit")
                    |> (\run -> pump { run | test = run.test |> ProgramTest.fillIn "draft" "Message" "see you at 6" |> ProgramTest.clickButton "Save" })
                    |> Expect.all
                        [ \run ->
                            FakeWhatsApp.messages FakeWhatsApp.anaJid run.world.server
                                |> List.map .body
                                |> Expect.equal [ Message.Text "see you at 5", Message.Edit { key = { chat = FakeWhatsApp.anaJid, fromMe = True, id = firstSentId run, participant = Nothing }, text = "see you at 6" } ]
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "text" ), ( "edit", "1" ) ], [ Just "hide", Just "hide" ] ))
                        , expectInMessage "see you at 6" [ Selector.containing [ Selector.text "edited" ] ]
                        ]
        , Test.test "deleting our message for everyone reaches the contact as a revoke" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "oops"
                    |> inMessage "oops" (ProgramTest.clickButton "Delete for everyone")
                    |> Expect.all
                        [ \run -> lastFromUs run |> Maybe.map .body |> Expect.equal (Just (Message.Revoke { chat = FakeWhatsApp.anaJid, fromMe = True, id = firstSentId run, participant = Nothing }))
                        , \run -> lastStanza run |> Expect.equal (Just ( [ ( "type", "text" ), ( "edit", "7" ) ], [ Just "hide", Just "hide" ] ))
                        , expectView [ Selector.text "You deleted this message" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "oops" ] run.test
                        ]
        ]


appState : Test.Test
appState =
    Test.describe "App-state sync"
        [ Test.test "once the phone shares its key, contact names, pins, unread marks and mutes arrive" <|
            \() ->
                let
                    write modification before =
                        FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid modification before |> Tuple.first

                    server =
                        FakeWhatsApp.new
                            |> write (AppState.SaveContact { name = "Ana López", firstName = Just "Ana" })
                            |> write (AppState.PinChat True)
                            |> write (AppState.MarkChatRead { read = False, last = [] })
                            |> write (AppState.PinChat False)
                            |> write (AppState.PinChat True)
                            |> write (AppState.MuteChat { muted = True, until = Nothing })
                in
                start Dict.empty server (FakeWhatsApp.config server)
                    |> clickButton "Link WhatsApp"
                    |> scanQr
                    |> contactSends "hola!"
                    |> fromServer FakeWhatsApp.phoneSharesKey
                    |> Expect.all
                        [ expectView [ Selector.text "Ana López" ]
                        , expectView [ labelled "Pinned" ]
                        , expectView [ labelled "Unread" ]
                        , expectView [ labelled "Muted" ]
                        , \run ->
                            -- four regular_low patches, two per reply: a second round
                            FakeWhatsApp.syncRequests run.world.server
                                |> Expect.equal
                                    [ List.map (\c -> [ ( "name", c ), ( "version", "0" ), ( "return_snapshot", "true" ) ]) [ "critical_block", "critical_unblock_low", "regular_high", "regular_low", "regular" ]
                                    , [ [ ( "name", "regular_low" ), ( "version", "2" ), ( "return_snapshot", "false" ) ] ]
                                    ]
                        ]
        , Test.test "a snapshot on the media CDN is downloaded and applied in the same sync" <|
            \() ->
                let
                    write modification before =
                        FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid modification before |> Tuple.first

                    server =
                        FakeWhatsApp.new
                            |> write (AppState.SaveContact { name = "Ana López", firstName = Just "Ana" })
                            |> write (AppState.PinChat True)
                            |> write (AppState.MuteChat { muted = True, until = Nothing })
                            |> FakeWhatsApp.servesSnapshots
                in
                start Dict.empty server (FakeWhatsApp.config server)
                    |> clickButton "Link WhatsApp"
                    |> scanQr
                    |> contactSends "hola!"
                    |> fromServer FakeWhatsApp.phoneSharesKey
                    |> Expect.all
                        [ expectView [ Selector.text "Ana López" ]
                        , expectView [ labelled "Pinned" ]
                        , expectView [ labelled "Muted" ]
                        , \run ->
                            -- one sync: regular_low comes as a snapshot, nothing is asked again
                            FakeWhatsApp.syncRequests run.world.server
                                |> Expect.equal [ List.map (\c -> [ ( "name", c ), ( "version", "0" ), ( "return_snapshot", "true" ) ]) [ "critical_block", "critical_unblock_low", "regular_high", "regular_low", "regular" ] ]
                        , reload >> expectView [ Selector.text "Ana López" ]
                        ]
        , Test.test "the phone's peer message gets a peer_msg receipt" <|
            \() ->
                synced
                    |> (\run ->
                            FakeWhatsApp.received run.world.server
                                |> List.filter (\node -> node.tag == "receipt" && Maybe.map (String.startsWith "PHONE") (BinaryNode.attr "id" node) == Just True)
                                |> List.map (\node -> ( BinaryNode.attr "type" node, BinaryNode.attr "recipient" node ))
                                |> Expect.equal [ ( Just "peer_msg", Nothing ) ]
                       )
        , Test.test "the phone pinning a chat puts it on top" <|
            \() ->
                let
                    first name run =
                        ProgramTest.expectView (Query.find [ Selector.id "chats" ] >> Query.findAll [ Selector.tag "li" ] >> Query.first >> Query.has [ Selector.text name ]) run.test

                    twoChats =
                        synced
                            |> startChat "15550009999@s.whatsapp.net"
                            |> say "hi there"
                in
                Expect.all
                    [ \_ -> twoChats |> first "15550009999"
                    , \_ -> twoChats |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.PinChat True)) |> first "Ana"
                    ]
                    ()
        , Test.test "the phone archiving a chat hides it behind the Archived toggle" <|
            \() ->
                synced
                    |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.ArchiveChat { archived = True, last = [] }))
                    |> Expect.all
                        [ \run -> ProgramTest.expectViewHasNot [ Selector.text "hola!" ] run.test
                        , clickButton "Archived (1)" >> expectView [ Selector.text "hola!" ]
                        ]
        , Test.test "pinning in the app publishes a patch the server verifies" <|
            \() ->
                synced
                    |> openChat "Ana"
                    |> clickButton "Pin"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.published run.world.server |> Expect.equal [ ( "regular_low", AppState.Pin { jid = FakeWhatsApp.anaJid, pinned = True } ) ]
                        , expectView [ labelled "Pinned" ]
                        , expectView [ Selector.text "Unpin" ]
                        ]
        , Test.test "a pin made in the app is still there after a reload, which syncs from the stored version" <|
            \() ->
                synced
                    |> openChat "Ana"
                    |> clickButton "Pin"
                    |> reload
                    |> Expect.all
                        [ expectView [ labelled "Pinned" ]
                        , \run ->
                            FakeWhatsApp.syncRequests run.world.server
                                |> List.reverse
                                |> List.head
                                |> Maybe.map (List.member [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "false" ) ])
                                |> Expect.equal (Just True)
                        ]
        , Test.test "a patch whose MAC does not verify is rejected, retried from a snapshot, then given up" <|
            \() ->
                synced
                    |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.PinChat True))
                    |> fromServer (FakeWhatsApp.phoneChangesTampered FakeWhatsApp.anaJid (AppState.ArchiveChat { archived = True, last = [] }))
                    |> Expect.all
                        [ expectView [ Selector.text "hola!" ]
                        , expectView [ labelled "Pinned" ]
                        , \run ->
                            FakeWhatsApp.syncRequests run.world.server
                                |> List.reverse
                                |> List.take 2
                                |> Expect.equal
                                    [ [ [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "true" ) ] ]
                                    , [ [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "false" ) ] ]
                                    ]
                        ]
        , Test.test "a key the phone has not shared is asked for, and what waited for it applies" <|
            \() ->
                synced
                    |> fromServer (\server -> ( FakeWhatsApp.rotateKey server, [] ))
                    |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.SaveContact { name = "Ana Nueva", firstName = Nothing }))
                    |> Expect.all
                        [ expectView [ Selector.text "Ana Nueva" ]
                        , \run -> FakeWhatsApp.keyRequests run.world.server |> Expect.equal [ [ "BAUG" ] ]
                        ]
        ]



-- THE WORLD


type alias World =
    { db : Dict.Dict String String
    , server : FakeWhatsApp.Server
    , handled : Int
    , fetched : Int
    }


type alias Run =
    { world : World
    , test : ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
    }


fresh : Run
fresh =
    start Dict.empty FakeWhatsApp.new (FakeWhatsApp.config FakeWhatsApp.new)


{-| Linked by QR and logged in.
-}
linked : Run
linked =
    fresh
        |> clickButton "Link WhatsApp"
        |> scanQr


start : Dict.Dict String String -> FakeWhatsApp.Server -> { url : String, root : Bytes.Bytes } -> Run
start db server config =
    { world = { db = db, server = server, handled = 0, fetched = 0 }
    , test =
        ProgramTest.createApplication
            { init = Main.init config
            , update = Main.update
            , view = Main.view
            , onUrlRequest = Main.ClickedLink
            , onUrlChange = Main.UrlChanged
            }
            |> ProgramTest.withBaseUrl "http://localhost:5173/"
            |> ProgramTest.withSimulatedEffects simulateEffects
            |> ProgramTest.withSimulatedSubscriptions (\_ -> SimulatedEffect.Ports.subscribe "interopToElm" Json.Decode.value Main.fromJs)
            |> ProgramTest.start flags
    }
        |> pump


{-| The page reloads: a new app with the same database and server.
-}
reload : Run -> Run
reload run =
    start run.world.db (FakeWhatsApp.disconnect run.world.server) (FakeWhatsApp.config run.world.server)


simulateEffects : Main.Effect -> ProgramTest.SimulatedEffect Main.Msg
simulateEffects effect =
    case effect of
        Main.NoEffect ->
            SimulatedEffect.Cmd.none

        Main.Batch effects ->
            SimulatedEffect.Cmd.batch (List.map simulateEffects effects)

        Main.SendToJs message ->
            SimulatedEffect.Ports.send "interopFromElm" (InteropPorts.encode message)

        Main.PushUrl url ->
            SimulatedEffect.Navigation.pushUrl url

        Main.Load url ->
            SimulatedEffect.Navigation.load url

        Main.Fetch request ->
            -- Also on a made-up port, so `pump` can see what to answer.
            SimulatedEffect.Cmd.batch
                [ SimulatedEffect.Http.request
                    { method = request.method
                    , headers = []
                    , url = request.url
                    , body = SimulatedEffect.Http.stringBody "application/octet-stream" (Base64.fromBytes request.body)
                    , expect = SimulatedEffect.Http.expectStringResponse (Main.Fetched request.transfer) (fromBase64 >> Main.fromResponse)
                    , timeout = Nothing
                    , tracker = Nothing
                    }
                , SimulatedEffect.Ports.send "http"
                    (Json.Encode.object
                        [ ( "method", Json.Encode.string request.method )
                        , ( "url", Json.Encode.string request.url )
                        , ( "body", Json.Encode.string (Base64.fromBytes request.body) )
                        ]
                    )
                ]

        Main.SelectFile ->
            SimulatedEffect.Cmd.none

        Main.ReadFile _ ->
            SimulatedEffect.Cmd.none

        Main.ListOllamaModels ->
            SimulatedEffect.Cmd.none

        Main.SelectImages ->
            SimulatedEffect.Cmd.none

        Main.ReadImages _ ->
            SimulatedEffect.Cmd.none

        Main.Decide _ ->
            SimulatedEffect.Cmd.none

        Main.Delay ms msg ->
            SimulatedEffect.Process.sleep ms |> SimulatedEffect.Task.perform (\_ -> msg)


fromBase64 : Http.Response String -> Http.Response Bytes.Bytes
fromBase64 response =
    let
        decode body =
            Base64.toBytes body |> Maybe.withDefault (Bytes.Encode.encode (Bytes.Encode.sequence []))
    in
    case response of
        Http.GoodStatus_ metadata body ->
            Http.GoodStatus_ metadata (decode body)

        Http.BadStatus_ metadata body ->
            Http.BadStatus_ metadata (decode body)

        Http.BadUrl_ url ->
            Http.BadUrl_ url

        Http.Timeout_ ->
            Http.Timeout_

        Http.NetworkError_ ->
            Http.NetworkError_


flags : Json.Encode.Value
flags =
    Json.Encode.object
        [ ( "scheme", Json.Encode.string "Light" )
        , ( "seed", Json.Encode.string "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4vMDEyMzQ1Njc4OTo7PD0+Pw==" )
        ]


untrustedRoot : Bytes.Bytes
untrustedRoot =
    Base64.toBytesUnsafe "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="


{-| Linked, Ana wrote, and the phone shared the app-state key.
-}
synced : Run
synced =
    linked
        |> contactSends "hola!"
        |> fromServer FakeWhatsApp.phoneSharesKey



-- PLAYING JAVASCRIPT


{-| Answers everything the app sent since last time, until it stops sending.
-}
pump : Run -> Run
pump run =
    -- getOutgoingPortValues lists the newest first
    case ( ProgramTest.getOutgoingPortValues "interopFromElm" run.test |> Result.map List.reverse, ProgramTest.getOutgoingPortValues "http" run.test |> Result.map List.reverse ) of
        ( Ok values, Ok requests ) ->
            let
                new =
                    List.drop run.world.handled values

                newRequests =
                    List.drop run.world.fetched requests

                world =
                    run.world
            in
            if List.isEmpty new && List.isEmpty newRequests then
                run

            else
                List.foldl handle { run | world = { world | handled = List.length values, fetched = List.length requests } } new
                    |> (\r -> List.foldl answer r newRequests)
                    |> pump

        ( Err failed, _ ) ->
            { run | test = failed }

        ( _, Err failed ) ->
            { run | test = failed }


{-| The fake CDN answers an HTTP request.
-}
answer : Json.Decode.Value -> Run -> Run
answer value run =
    let
        field name =
            Json.Decode.decodeValue (Json.Decode.field name Json.Decode.string) value |> Result.withDefault ""

        world =
            run.world

        ( server, response ) =
            FakeWhatsApp.http
                { method = field "method"
                , url = field "url"
                , body = Base64.toBytes (field "body") |> Maybe.withDefault (Bytes.Encode.encode (Bytes.Encode.sequence []))
                }
                world.server
    in
    { run
        | world = { world | server = server }
        , test =
            ProgramTest.simulateHttpResponseAdvanced (field "method")
                (field "url")
                1
                (Test.Http.httpResponse { statusCode = response.status, headers = [], body = Base64.fromBytes response.body })
                run.test
    }


handle : Json.Decode.Value -> Run -> Run
handle value run =
    let
        tag =
            Json.Decode.decodeValue (Json.Decode.field "tag" Json.Decode.string) value |> Result.withDefault ""

        data decoder =
            Json.Decode.decodeValue (Json.Decode.field "data" decoder) value

        world =
            run.world
    in
    case tag of
        "ReadLocalStorage" ->
            case data (Json.Decode.field "key" Json.Decode.string) of
                Ok key ->
                    toElm "LocalStorageReadOk" [ ( "key", Json.Encode.string key ), ( "value", Json.Encode.null ) ] run

                Err _ ->
                    run

        "WriteLocalStorage" ->
            case data (Json.Decode.field "key" Json.Decode.string) of
                Ok key ->
                    toElm "LocalStorageWriteOk" [ ( "key", Json.Encode.string key ) ] run

                Err _ ->
                    run

        "OpenDatabase" ->
            toElm "DatabaseOpenOk" [ ( "db", Json.Encode.string "IDBDatabase" ) ] run

        "ReadDatabase" ->
            toElm "DatabaseReadOk"
                [ ( "entries"
                  , Json.Encode.list
                        (\( key, v ) -> Json.Encode.object [ ( "key", Json.Encode.string key ), ( "value", Json.Encode.string v ) ])
                        (Dict.toList world.db)
                  )
                ]
                run

        "WriteDatabase" ->
            case data (Json.Decode.field "entries" (Json.Decode.list (Json.Decode.map2 Tuple.pair (Json.Decode.field "key" Json.Decode.string) (Json.Decode.field "value" (Json.Decode.nullable Json.Decode.string))))) of
                Ok entries ->
                    { run
                        | world =
                            { world
                                | db =
                                    List.foldl
                                        (\( key, v ) db ->
                                            case v of
                                                Just s ->
                                                    Dict.insert key s db

                                                Nothing ->
                                                    Dict.remove key db
                                        )
                                        world.db
                                        entries
                            }
                    }
                        |> toElm "DatabaseWriteOk" []

                Err _ ->
                    run

        "OpenSocket" ->
            { run | world = { world | server = FakeWhatsApp.connect world.server } }
                |> toElm "SocketOpenOk" [ ( "socket", Json.Encode.string "WebSocket" ) ]

        "SendSocket" ->
            case data (Json.Decode.field "frames" (Json.Decode.list Json.Decode.string)) of
                Ok frames ->
                    List.foldl
                        (\frame r ->
                            case Base64.toBytes frame of
                                Just bytes ->
                                    let
                                        w =
                                            r.world

                                        ( server, outputs ) =
                                            FakeWhatsApp.receive bytes w.server
                                    in
                                    deliver outputs { r | world = { w | server = server } }

                                Nothing ->
                                    r
                        )
                        run
                        frames
                        |> toElm "SocketSendOk" []

                Err _ ->
                    run

        "CloseSocket" ->
            { run | world = { world | server = FakeWhatsApp.disconnect world.server } }
                |> toElm "SocketCloseOk" []

        _ ->
            run


{-| What the server sent arrives on the socket.
-}
deliver : List FakeWhatsApp.Output -> Run -> Run
deliver outputs run =
    List.foldl
        (\output r ->
            case output of
                FakeWhatsApp.Reply bytes ->
                    toElm "SocketMessage" [ ( "data", Json.Encode.string (Base64.fromBytes bytes) ) ] r

                FakeWhatsApp.Hangup ->
                    let
                        world =
                            r.world
                    in
                    { r | world = { world | server = FakeWhatsApp.disconnect world.server } }
                        |> toElm "SocketClosed" [ ( "code", Json.Encode.int 1000 ), ( "reason", Json.Encode.string "" ) ]
        )
        run
        outputs


toElm : String -> List ( String, Json.Encode.Value ) -> Run -> Run
toElm name fields run =
    { run | test = ProgramTest.simulateIncomingPort "interopToElm" (Json.Encode.object (( "tag", Json.Encode.string name ) :: fields)) run.test }



-- STEPS


clickButton : String -> Run -> Run
clickButton label run =
    pump { run | test = ProgramTest.clickButton label run.test }


elapse : Client.Timer -> Run -> Run
elapse which run =
    pump { run | test = ProgramTest.update (Main.TimerElapsed which) run.test }


{-| The phone scans the QR code: it reads our identity key and ADV secret from
it (here, from the stored device, which holds the same keys).
-}
scanQr : Run -> Run
scanQr run =
    case storedDevice run of
        Just device ->
            let
                creds =
                    Device.creds device

                world =
                    run.world

                ( server, outputs ) =
                    FakeWhatsApp.scanQr { identity = creds.identity.public, advSecret = creds.advSecret } world.server
            in
            deliver outputs { run | world = { world | server = server } }
                |> pump

        Nothing ->
            { run | test = ProgramTest.fail "scanQr" "no device stored" run.test }


contactSends : String -> Run -> Run
contactSends text run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactSends text world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


{-| The server (or the phone through it) does something.
-}
fromServer : (FakeWhatsApp.Server -> ( FakeWhatsApp.Server, List FakeWhatsApp.Output )) -> Run -> Run
fromServer act run =
    let
        world =
            run.world

        ( server, outputs ) =
            act world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


contactSendsMedia : { kind : Message.Kind, content : Bytes.Bytes, mimetype : String, caption : Maybe String, name : Maybe String } -> Run -> Run
contactSendsMedia file =
    fromServer (FakeWhatsApp.contactSendsMedia file)


phoneSendsHistory : List { chat : String, name : String, messages : List { id : String, fromMe : Bool, text : String, timestamp : Int } } -> Run -> Run
phoneSendsHistory conversations =
    fromServer (FakeWhatsApp.phoneSendsHistory conversations)


{-| Two chats: Bob's, and a group with more messages than one import batch.
-}
history : List { chat : String, name : String, messages : List { id : String, fromMe : Bool, text : String, timestamp : Int } }
history =
    [ { chat = "4915550002@s.whatsapp.net"
      , name = "Bob"
      , messages =
            [ { id = "BOB2", fromMe = True, text = "on my way", timestamp = 1765600200 }
            , { id = "BOB1", fromMe = False, text = "are you coming?", timestamp = 1765600100 }
            ]
      }
    , { chat = "120363000000000000@g.us"
      , name = "Family"
      , messages = List.map (\n -> { id = "FAM" ++ String.fromInt n, fromMe = True, text = "message " ++ String.fromInt n, timestamp = 1765500000 + n }) (List.range 1 520)
      }
    ]


withServer : (FakeWhatsApp.Server -> FakeWhatsApp.Server) -> Run -> Run
withServer f run =
    let
        world =
            run.world
    in
    { run | world = { world | server = f world.server } }


{-| The user picks a file: what `File.toBytes` would give the app.
-}
pickFile : { name : String, mimetype : String, content : Bytes.Bytes } -> Run -> Run
pickFile file run =
    pump { run | test = ProgramTest.update (Main.LoadedFile file) run.test }


picture : Bytes.Bytes
picture =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 (List.range 0 99)))


openChat : String -> Run -> Run
openChat name run =
    pump { run | test = ProgramTest.clickButton name run.test }


{-| Opens a chat by its JID, whatever its button shows.
-}
openChatWith : String -> Run -> Run
openChatWith jid run =
    pump { run | test = ProgramTest.update (Main.SelectedChat jid) run.test }


{-| The server does something on its own (or on Ana's behalf).
-}
serverDoes : (FakeWhatsApp.Server -> ( FakeWhatsApp.Server, List FakeWhatsApp.Output )) -> Run -> Run
serverDoes action run =
    let
        world =
            run.world

        ( server, outputs ) =
            action world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


startChat : String -> Run -> Run
startChat jid run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "number" "Phone number" (String.split "@" jid |> List.head |> Maybe.withDefault "")
                    |> ProgramTest.clickButton "Chat"
        }


say : String -> Run -> Run
say text run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "draft" "Message" text
                    |> ProgramTest.clickButton "Send"
        }


requestCode : String -> Run -> Run
requestCode phone run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "phone" "Your phone number" phone
                    |> ProgramTest.clickButton "Link with phone number"
        }


{-| The code the device asked the phone for, as it keeps it.
-}
pairingCode : Run -> Maybe String
pairingCode run =
    storedDevice run |> Maybe.andThen (\device -> (Device.creds device).code) |> Maybe.map .text


{-| The code as the page shows it: `ABCD-EFGH`.
-}
codeShown : Run -> String
codeShown run =
    pairingCode run |> Maybe.map (\code -> String.left 4 code ++ "-" ++ String.dropLeft 4 code) |> Maybe.withDefault "no code"


{-| The user reads the code off the page and types it on the phone.
-}
typeCode : Run -> Run
typeCode run =
    case pairingCode run of
        Just code ->
            enterCode code run

        Nothing ->
            { run | test = ProgramTest.fail "typeCode" "no pairing code stored" run.test }


enterCode : String -> Run -> Run
enterCode code run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.enterCode code world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


contactOnline : Bool -> Run -> Run
contactOnline online run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactOnline online world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


contactTyping : Bool -> Run -> Run
contactTyping typing run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactTyping typing world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


typeDraft : String -> Run -> Run
typeDraft text run =
    pump { run | test = ProgramTest.fillIn "draft" "Message" text run.test }


wait : Int -> Run -> Run
wait ms run =
    pump { run | test = ProgramTest.advanceTime ms run.test }


setName : String -> Run -> Run
setName name run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "name" "Your name" name
                    |> ProgramTest.clickButton "Set name"
        }


visibility : Browser.Events.Visibility -> Run -> Run
visibility which run =
    pump { run | test = ProgramTest.update (Main.VisibilityChanged which) run.test }


{-| The stage and phone JID of every `link_code_companion_reg` the server got.
-}
companionReg : Run -> List ( String, String )
companionReg run =
    FakeWhatsApp.received run.world.server
        |> List.filterMap (BinaryNode.child "link_code_companion_reg")
        |> List.map (\reg -> ( BinaryNode.attr "stage" reg |> Maybe.withDefault "", BinaryNode.attr "jid" reg |> Maybe.withDefault "" ))


{-| The attributes of every `<presence>` the server got.
-}
presences : Run -> List (List ( String, String ))
presences run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "presence")
        |> List.map .attrs


{-| Who every `<chatstate>` the server got was for, and what it said.
-}
chatstates : Run -> List ( String, String )
chatstates run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "chatstate")
        |> List.map
            (\node ->
                ( BinaryNode.attr "to" node |> Maybe.withDefault ""
                , case node.content of
                    BinaryNode.Nodes (state :: _) ->
                        state.tag

                    _ ->
                        ""
                )
            )


accountName : Device.Device -> Maybe String
accountName device =
    case device of
        Device.Paired _ account ->
            account.name

        Device.Unpaired _ ->
            Nothing


{-| The `class` and `error` of every ack the server got, but for the
handshake-time ones of other stanzas.
-}
acks : Run -> List ( String, Maybe String )
acks run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "ack" && BinaryNode.attr "class" node == Just "message")
        |> List.map (\node -> ( "message", BinaryNode.attr "error" node ))


{-| The groups whose metadata the client asked for.
-}
metadataQueries : Run -> List String
metadataQueries run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "iq" && BinaryNode.attr "xmlns" node == Just "w:g2")
        |> List.filterMap (BinaryNode.attr "to")


{-| Every message the client sent to the group: the types of its own `<enc>`s,
who got our sender key over their 1:1 session, whether it carried our
identity, and its addressing mode.
-}
groupStanzas : Run -> List { encs : List String, to : List String, identity : Bool, addressing : Maybe String }
groupStanzas run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "message" && BinaryNode.attr "to" node == Just FakeWhatsApp.groupJid)
        |> List.map
            (\node ->
                { encs = List.filterMap (BinaryNode.attr "type") (BinaryNode.children "enc" node)
                , to =
                    BinaryNode.child "participants" node
                        |> Maybe.map (BinaryNode.children "to" >> List.filterMap (BinaryNode.attr "jid"))
                        |> Maybe.withDefault []
                , identity = not (List.isEmpty (BinaryNode.children "device-identity" node))
                , addressing = BinaryNode.attr "addressing_mode" node
                }
            )


expectView : List Selector.Selector -> Run -> Expect.Expectation
expectView selectors run =
    ProgramTest.expectViewHas selectors run.test


storedDevice : Run -> Maybe Device.Device
storedDevice run =
    Dict.get "device" run.world.db
        |> Maybe.andThen (Json.Decode.decodeString Device.decoder >> Result.toMaybe)


isPaired : Device.Device -> Bool
isPaired device =
    case device of
        Device.Paired _ _ ->
            True

        Device.Unpaired _ ->
            False


{-| The `type` and `to` of the receipts the server got.
-}
sentReceipts : Run -> List ( String, String )
sentReceipts run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "receipt")
        |> List.map (\node -> ( BinaryNode.attr "type" node |> Maybe.withDefault "", BinaryNode.attr "to" node |> Maybe.withDefault "" ))


{-| The `type` of each media message the server got, with the `mediatype` of
its `<enc>`s.
-}
sentMessageTypes : Run -> List ( String, List String )
sentMessageTypes run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "message" && BinaryNode.attr "type" node /= Just "text")
        |> List.map
            (\node ->
                ( BinaryNode.attr "type" node |> Maybe.withDefault ""
                , BinaryNode.child "participants" node
                    |> Maybe.map (BinaryNode.children "to" >> List.filterMap (BinaryNode.child "enc") >> List.filterMap (BinaryNode.attr "mediatype"))
                    |> Maybe.withDefault []
                )
            )


{-| Tags of the top-level nodes the server received and their first children.
-}
sentTags : Run -> List String
sentTags run =
    FakeWhatsApp.received run.world.server
        |> List.concatMap
            (\node ->
                node.tag
                    :: (case node.content of
                            BinaryNode.Nodes children ->
                                List.map .tag children

                            _ ->
                                []
                       )
            )


{-| The nodes with this tag the server got, oldest first, that have all of
these attributes.
-}
sentNodes : String -> List ( String, String ) -> Run -> List BinaryNode.Node
sentNodes tag attrs run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == tag && List.all (\( name, v ) -> BinaryNode.attr name node == Just v) attrs)


childNodes : BinaryNode.Node -> List BinaryNode.Node
childNodes node =
    case node.content of
        BinaryNode.Nodes children ->
            children

        _ ->
            []


nodeHex : BinaryNode.Node -> Maybe String
nodeHex node =
    case node.content of
        BinaryNode.Data data ->
            Just (Hex.fromBytes data)

        _ ->
            Nothing



-- MESSAGE CONTENT


{-| Our account's user JID, the chat Ana's messages to us are in on her side.
-}
ourUser : String
ourUser =
    "15551234567@s.whatsapp.net"


{-| Ana's own message `id`, as her phone keys it.
-}
anaKey : String -> Message.Key
anaKey id =
    { chat = ourUser, fromMe = True, id = id, participant = Nothing }


{-| Our message `id`, as Ana's phone keys it.
-}
ourKey : String -> Message.Key
ourKey id =
    { chat = ourUser, fromMe = False, id = id, participant = Nothing }


anaSends : Bytes.Bytes -> Run -> Run
anaSends message run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactSendsMessage message world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


{-| Ana reacts to the first message she sent.
-}
anaReacts : String -> Run -> Run
anaReacts emoji run =
    anaSends (Message.reaction { key = anaKey (firstReceivedId run), text = emoji, timestamp = 1765700100000 }).bytes run


{-| The id of the first message our client acked.
-}
firstReceivedId : Run -> String
firstReceivedId run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "ack" && BinaryNode.attr "class" node == Just "message")
        |> List.filterMap (BinaryNode.attr "id")
        |> List.head
        |> Maybe.withDefault ""


{-| The id of the first message our client sent.
-}
firstSentId : Run -> String
firstSentId run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "message")
        |> List.filterMap (BinaryNode.attr "id")
        |> List.head
        |> Maybe.withDefault ""


{-| The last message Ana decrypted from our client.
-}
lastFromUs : Run -> Maybe Message.Message
lastFromUs run =
    FakeWhatsApp.messages FakeWhatsApp.anaJid run.world.server |> List.reverse |> List.head


reactionOf : Message.Message -> Maybe ( Message.Key, String )
reactionOf message =
    case message.body of
        Message.Reaction r ->
            Just ( r.key, r.text )

        _ ->
            Nothing


{-| The further ids in a receipt's `<list>`.
-}
listed : BinaryNode.Node -> List String
listed node =
    BinaryNode.child "list" node
        |> Maybe.map (BinaryNode.children "item" >> List.filterMap (BinaryNode.attr "id"))
        |> Maybe.withDefault []


{-| The ids of the messages our client sent, oldest first.
-}
messageIds : Run -> List String
messageIds run =
    sentNodes "message" [] run |> List.filterMap (BinaryNode.attr "id")


firstId : Run -> String
firstId run =
    messageIds run |> List.head |> Maybe.withDefault ""


secondId : Run -> String
secondId run =
    messageIds run |> List.drop 1 |> List.head |> Maybe.withDefault ""


{-| Messages sent again to one device: their attributes, their `<enc>`'s
attributes and their children's tags.
-}
resent : Run -> List ( List ( String, String ), List ( String, String ), List String )
resent run =
    sentNodes "message" [] run
        |> List.filterMap
            (\node ->
                BinaryNode.child "enc" node
                    |> Maybe.map (\enc -> ( node.attrs, enc.attrs, List.map .tag (childNodes node) ))
            )


{-| The attributes of the first `<user>` of each key query.
-}
keyQueries : Run -> List (List ( String, String ))
keyQueries run =
    sentNodes "iq" [ ( "xmlns", "encrypt" ), ( "type", "get" ) ] run
        |> List.filterMap (BinaryNode.child "key" >> Maybe.andThen (BinaryNode.child "user") >> Maybe.map .attrs)


storedEntries : Run -> List Chat.Entry
storedEntries run =
    run.world.db
        |> Dict.toList
        |> List.filterMap
            (\( key, value ) ->
                if String.startsWith "message:" key then
                    Json.Decode.decodeString Chat.decoder value |> Result.toMaybe

                else
                    Nothing
            )


labelled : String -> Selector.Selector
labelled name =
    Selector.attribute (Html.Attributes.attribute "aria-label" name)


{-| How many of our messages show this status.
-}
ticks : String -> Int -> Run -> Expect.Expectation
ticks status count run =
    ProgramTest.expectView (Query.findAll [ labelled status ] >> Query.count (Expect.equal count)) run.test


{-| The attributes of the last `<message>` our client sent, but its `id` and
`to`, and the `decrypt-fail` of each of its `<enc>`.
-}
lastStanza : Run -> Maybe ( List ( String, String ), List (Maybe String) )
lastStanza run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "message")
        |> List.reverse
        |> List.head
        |> Maybe.map
            (\node ->
                ( List.filter (\( name, _ ) -> name /= "id" && name /= "to") node.attrs
                , BinaryNode.child "participants" node
                    |> Maybe.map (BinaryNode.children "to")
                    |> Maybe.withDefault []
                    |> List.map (BinaryNode.child "enc" >> Maybe.andThen (BinaryNode.attr "decrypt-fail"))
                )
            )


{-| The message that says `text`, in the open chat.
-}
messageSaying : String -> Query.Single msg -> Query.Single msg
messageSaying text =
    Query.find [ Selector.attribute (Html.Attributes.attribute "aria-label" "Messages") ]
        >> Query.find [ Selector.tag "li", Selector.containing [ Selector.text text ] ]


inMessage : String -> (ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect) -> Run -> Run
inMessage text action run =
    pump { run | test = ProgramTest.within (messageSaying text) action run.test }


expectInMessage : String -> List Selector.Selector -> Run -> Expect.Expectation
expectInMessage text selectors run =
    ProgramTest.expectView (messageSaying text >> Query.has selectors) run.test


expectNotInMessage : String -> List Selector.Selector -> Run -> Expect.Expectation
expectNotInMessage text selectors run =
    ProgramTest.expectView (messageSaying text >> Query.hasNot selectors) run.test


{-| A message's reactions row, holding what `selectors` select.
-}
reactions : List Selector.Selector -> Selector.Selector
reactions selectors =
    Selector.containing (Selector.attribute (Html.Attributes.attribute "aria-label" "Reactions") :: List.map (\s -> Selector.containing [ s ]) selectors)
