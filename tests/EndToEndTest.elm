module EndToEndTest exposing (suite)

{-| The whole app against `FakeWhatsApp`, with the JavaScript side (IndexedDB,
WebSocket, localStorage) simulated in Elm: every value the app sends out is
answered the way `main.ts` would, until the app goes quiet. HTTP requests go
to the fake's media CDN (bodies travel base64-encoded through
`SimulatedEffect.Http`, which only speaks strings).
-}

import Base64
import Browser.Dom
import Browser.Events
import Bytes
import Bytes.Encode
import Crypto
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
import Ogg
import Ollama.Client
import Ollama.Models
import Ollama.Speech
import ProgramTest
import Protobuf.Encode
import SimulatedEffect.Cmd
import SimulatedEffect.Http
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import SimulatedEffect.Process
import SimulatedEffect.Task
import Test
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Test.Http
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
import WhatsApp.Device as Device
import WhatsApp.Media as Media
import WhatsApp.MediaCrypto as MediaCrypto
import WhatsApp.Message as Message
import WhatsApp.Tools as Tools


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
                        [ expectView [ Selector.text "Online as +15551234567" ]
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
                        [ expectView [ Selector.text "Online as +15551234567" ]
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
                        , expectView [ Selector.text "a cat" ]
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
        , Test.test "a group from the history goes by the phone's name for it, then by its subject" <|
            \() ->
                let
                    imported =
                        linked |> phoneSendsHistory history

                    -- stored before the names in the history were kept
                    older =
                        let
                            world =
                                imported.world
                        in
                        { imported | world = { world | db = Dict.filter (\key _ -> not (String.startsWith "name:" key)) world.db } }

                    group name run =
                        ProgramTest.expectView (Query.find [ Selector.id "chats" ] >> Query.has [ Selector.exactText name ]) run.test
                in
                Expect.all
                    [ \() -> imported |> group "Family"
                    , \() -> older |> reload |> group "Family 2.0"
                    , \() -> older |> reload |> reload |> Expect.all [ group "Family 2.0", metadataQueries >> Expect.equal [ "@g.us" ] ]
                    ]
                    ()
        , Test.test "links with a pairing code typed on the phone instead of a QR" <|
            \() ->
                fresh
                    |> requestCode "+1 (555) 123-4567"
                    |> Expect.all
                        [ \run -> expectView [ Selector.text (codeShown run) ] run
                        , expectView [ Selector.text "Link with phone number instead" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.id "qr" ] run.test
                        , \run -> companionReg run |> Expect.equal [ ( "companion_hello", "15551234567@s.whatsapp.net" ) ]
                        ]
        , Test.test "the phone confirming the code links the device, logs in and uploads pre-keys" <|
            \() ->
                fresh
                    |> requestCode "+1 (555) 123-4567"
                    |> typeCode
                    |> Expect.all
                        [ expectView [ Selector.text "Online as +15551234567" ]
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
                        , expectView [ Selector.text "last seen today at 08:13" ]
                        ]
        , Test.test "a contact coming online and going away shows in the chat header" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> contactOnline True
                    |> Expect.all
                        [ expectView [ Selector.text "online" ]
                        , \run -> contactOnline False run |> expectView [ Selector.text "last seen today at 08:15" ]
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
        , chatting
        , tools
        , receipts
        , retries
        , keys
        , content
        , appState
        ]


tools : Test.Test
tools =
    Test.describe "Asking a model about WhatsApp"
        [ Test.test "a tool call is run, goes back to the model, and its answer shows" <|
            \() ->
                linked
                    |> contactSends "see you at 8:40"
                    |> asking "What's the last message on my WhatsApp?"
                    |> calls "1" "list_chats" """{"limit":1}"""
                    |> Expect.all
                        [ lookups
                            >> Expect.equal
                                [ Ok """{"chats":[{"chat":"Ana","number":"+4915550001","unread":1,"last":{"time":"2025-12-14 08:14","chat":"Ana","from":"Ana","text":"see you at 8:40"}}],"now":"2025-12-14 09:00","omitted":0}""" ]
                        , roles >> Expect.equal [ "system", "user", "assistant", "tool" ]
                        , expectView [ Selector.text "Looked at your chats" ]
                        , answers "2" "Ana wrote: see you at 8:40" >> expectView [ Selector.text "Ana wrote: see you at 8:40" ]
                        , sentReceipts >> List.member ( "read", FakeWhatsApp.anaJid ) >> Expect.equal False
                        ]
        , Test.test "messages are found by chat, text and time" <|
            \() ->
                let
                    run =
                        linked
                            |> contactSends "one fish"
                            |> contactSends "two fish"
                            |> contactSends "red"
                            |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "blue fish")

                    found arguments =
                        run |> asking "?" |> calls "1" "read_messages" arguments |> texts
                in
                List.map found
                    [ "{}"
                    , """{"chat":"ana","text":"FISH"}"""
                    , """{"chat":"+49 1555 0001","limit":1}"""
                    , """{"text":"fish","since":"2025-12-14 08:15"}"""
                    , """{"chat":"","until":"2025-12-14T08:14:00"}"""
                    , """{"since":"2025-12-15"}"""
                    ]
                    |> Expect.equal
                        [ Ok [ "one fish", "two fish", "red", "blue fish" ]
                        , Ok [ "one fish", "two fish" ]
                        , Ok [ "red" ]
                        , Ok [ "two fish", "blue fish" ]
                        , Ok [ "one fish" ]
                        , Ok []
                        ]
        , Test.test "a wrong call gets an error to act on" <|
            \() ->
                let
                    failed name arguments =
                        linked |> contactSends "hola!" |> asking "?" |> calls "1" name arguments |> errors
                in
                [ failed "read_messages" """{"chat":"Zoë"}""", failed "delete_chat" "{}", failed "send_message" """{"chat":"Ana"}""" ]
                    |> Expect.equal [ [ "There is no chat called Zoë. Use list_chats to see their names." ], [ "There is no tool called delete_chat" ], [ "A message needs text or files." ] ]
        , Test.test "an argument of the wrong type is an error too" <|
            \() -> linked |> asking "?" |> calls "1" "list_chats" """{"limit":"ten"}""" |> errors |> List.length |> Expect.equal 1
        , Test.test "without a linked account the model hears so" <|
            \() ->
                fresh
                    |> asking "Any news?"
                    |> calls "1" "list_chats" "{}"
                    |> errors
                    |> Expect.equal [ "No WhatsApp account is linked. The user can link theirs on the Chats page." ]
        , Test.test "a message the model writes waits for our approval" <|
            \() ->
                proposed
                    |> Expect.all
                        [ expectView [ Selector.text "Send this to Ana?" ]
                        , expectView [ Selector.text "+4915550001" ]
                        , expectView [ Selector.id "proposal", Selector.containing [ Selector.text "on my way" ] ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal []
                        , roles >> Expect.equal [ "system", "user" ]
                        ]
        , Test.test "once approved it reaches the contact, and the model hears so" <|
            \() ->
                proposed
                    |> clickButton "Send message"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Nothing, "on my way" ) ]
                        , lookups >> Expect.equal [ Ok """{"result":"Sent to Ana."}""" ]
                        , expectView [ Selector.text "Sent to Ana." ]
                        , follow "Chats" "/" >> openChat "Ana" >> expectInMessage "on my way" []
                        ]
        , Test.test "declined, it goes nowhere, and the model hears so" <|
            \() ->
                proposed
                    |> clickButton "Don't send"
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal []
                        , errors >> Expect.equal [ "Not sent: declined." ]
                        ]
        , Test.test "approved without a connection, it isn't sent, and the model hears so" <|
            \() ->
                proposed
                    |> toElm "SocketClosed" [ ( "code", Json.Encode.int 1006 ), ( "reason", Json.Encode.string "" ) ]
                    |> clickButton "Send message"
                    |> errors
                    |> Expect.equal [ "Not sent: WhatsApp isn't connected." ]
        , Test.test "a poll the model writes is shown with its options, and waits for our approval" <|
            \() ->
                polled
                    |> Expect.all
                        [ expectView [ Selector.text "Send this to Ana?" ]
                        , expectView [ Selector.id "proposal", Selector.containing [ Selector.text "Dinner?" ], Selector.containing [ Selector.text "Pizza" ], Selector.containing [ Selector.text "Sushi" ], Selector.containing [ Selector.text "Select one" ] ]
                        , anaPolls >> Expect.equal []
                        , clickButton "Don't send" >> Expect.all [ anaPolls >> Expect.equal [], errors >> Expect.equal [ "Not sent: declined." ], expectView [ Selector.text "Not sent: declined." ] ]
                        ]
        , Test.test "an approved poll reaches the contact, stays in the chat, and the model hears so" <|
            \() ->
                polled
                    |> clickButton "Send message"
                    |> Expect.all
                        [ anaPolls >> Expect.equal [ ( "Dinner?", [ "Pizza", "Sushi" ], 1 ) ]
                        , secrets >> List.map (Base64.toBytes >> Maybe.map Bytes.width) >> Expect.equal [ Just 32 ]
                        , sentNodes "message" [ ( "type", "poll" ) ] >> List.map (childNodes >> List.filter (.tag >> (==) "meta") >> List.map .attrs) >> Expect.equal [ [ [ ( "polltype", "creation" ) ] ] ]
                        , lookups >> Expect.equal [ Ok """{"result":"Sent to Ana."}""" ]
                        , expectView [ Selector.text "Sent to Ana." ]
                        , follow "Chats" "/" >> openChat "Ana" >> Expect.all [ expectInMessage "Dinner?" [ Selector.text "Pizza" ], expectInMessage "Dinner?" [ Selector.text "Select one" ] ]
                        , reload >> openChat "Ana" >> expectInMessage "Dinner?" [ Selector.text "Sushi" ]
                        ]
        , Test.test "votes show in the chat with who cast them; a new vote replaces the last, an empty one takes it back" <|
            \() ->
                let
                    sent =
                        polled |> clickButton "Send message" |> follow "Chats" "/" |> openChat "Ana"

                    votes options run =
                        run |> fromServer (FakeWhatsApp.contactSendsMessage (ballot FakeWhatsApp.anaJid FakeWhatsApp.anaJid options run))
                in
                sent
                    |> Expect.all
                        [ tallies >> Expect.equal [ ( "Pizza", [], "0" ), ( "Sushi", [], "0" ) ]
                        , votes [ "Sushi" ] >> tallies >> Expect.equal [ ( "Pizza", [], "0" ), ( "Sushi", [ "Ana" ], "1" ) ]
                        , votes [ "Sushi" ] >> votes [ "Pizza" ] >> tallies >> Expect.equal [ ( "Pizza", [ "Ana" ], "1" ), ( "Sushi", [], "0" ) ]
                        , votes [ "Sushi" ] >> votes [] >> tallies >> Expect.equal [ ( "Pizza", [], "0" ), ( "Sushi", [], "0" ) ]
                        , votes [ "Sushi" ] >> reload >> openChat "Ana" >> tallies >> Expect.equal [ ( "Pizza", [], "0" ), ( "Sushi", [ "Ana" ], "1" ) ]
                        , votes [ "Sushi" ] >> expectInMessage "Dinner?" [ Selector.attribute (Html.Attributes.attribute "aria-valuetext" "1"), Selector.containing [ Selector.text "Ana" ] ]
                        ]
        , Test.test "a vote sealed under the voter's LID counts too, and one of somebody else's doesn't" <|
            \() ->
                let
                    sent =
                        polled |> clickButton "Send message"
                in
                [ "111@lid", FakeWhatsApp.bobJid ]
                    |> List.map (\voter -> sent |> fromServer (FakeWhatsApp.sends FakeWhatsApp.anaJid [ ( "notify", "Ana" ), ( "sender_lid", "111@lid" ) ] (ballot voter FakeWhatsApp.anaJid [ "Sushi" ] sent)) |> tallies)
                    |> Expect.equal [ [ ( "Pizza", [], "0" ), ( "Sushi", [ "Ana" ], "1" ) ], [ ( "Pizza", [], "0" ), ( "Sushi", [], "0" ) ] ]
        , Test.test "a group's votes add up per option" <|
            \() ->
                let
                    sent =
                        linked
                            |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hi")
                            |> asking "?"
                            |> calls "1" "send_poll" ("""{"chat":\"""" ++ FakeWhatsApp.groupJid ++ """","question":"Which days?","options":["Sat","Sun"],"multiple":true}""")
                            |> clickButton "Send message"

                    votes member options run =
                        run |> fromServer (FakeWhatsApp.memberSendsMessage member (ballot member FakeWhatsApp.groupJid options run))
                in
                sent
                    |> votes FakeWhatsApp.anaJid [ "Sat", "Sun" ]
                    |> votes FakeWhatsApp.bobJid [ "Sun" ]
                    |> tallies
                    |> Expect.equal [ ( "Sat", [ "Ana" ], "1" ), ( "Sun", [ "Ana", "Bob" ], "2" ) ]
        , Test.test "a poll with several answers goes to a whole group" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hi")
                    |> asking "?"
                    |> calls "1" "send_poll" ("""{"chat":\"""" ++ FakeWhatsApp.groupJid ++ """","question":"Which days?","options":["Sat","Sun"],"multiple":true}""")
                    |> clickButton "Send message"
                    |> (\run -> List.map (\jid -> FakeWhatsApp.polls jid run.world.server |> List.map (\p -> ( p.question, p.options, p.selectable ))) [ FakeWhatsApp.anaJid, FakeWhatsApp.bobJid ])
                    |> Expect.equal [ [ ( "Which days?", [ "Sat", "Sun" ], 0 ) ], [ ( "Which days?", [ "Sat", "Sun" ], 0 ) ] ]
        , Test.test "a device that couldn't read a poll gets the same one again" <|
            \() ->
                let
                    sent =
                        polled |> clickButton "Send message"
                in
                sent
                    |> serverDoes (FakeWhatsApp.contactRetries { id = firstId sent, count = 1, keys = True })
                    |> Expect.all
                        [ anaPolls >> Expect.equal (List.repeat 2 ( "Dinner?", [ "Pizza", "Sushi" ], 1 ))
                        , secrets >> Expect.equal (secrets sent ++ secrets sent)
                        ]
        , Test.test "the model reads a poll back with its options" <|
            \() ->
                polled
                    |> clickButton "Send message"
                    |> calls "2" "read_messages" """{"chat":"Ana","limit":1}"""
                    |> asked
                    |> List.filterMap (Tuple.second >> Json.Decode.decodeString (Json.Decode.field "messages" (Json.Decode.index 0 (Json.Decode.map2 Tuple.pair (Json.Decode.field "poll" Json.Decode.string) (Json.Decode.field "options" Json.Decode.string)))) >> Result.toMaybe)
                    |> Expect.equal [ ( "Dinner?", "Pizza, Sushi" ) ]
        , Test.test "the model sees a poll's votes, and whose they are" <|
            \() ->
                let
                    sent =
                        polled |> clickButton "Send message"

                    option =
                        Json.Decode.map3 (\name count voters -> ( name, count, voters ))
                            (Json.Decode.field "option" Json.Decode.string)
                            (Json.Decode.field "count" Json.Decode.int)
                            (Json.Decode.field "voters" (Json.Decode.list Json.Decode.string))
                in
                sent
                    |> fromServer (FakeWhatsApp.contactSendsMessage (ballot FakeWhatsApp.anaJid FakeWhatsApp.anaJid [ "Sushi" ] sent))
                    |> calls "2" "read_messages" """{"chat":"Ana","limit":1}"""
                    |> asked
                    |> List.filterMap (Tuple.second >> Json.Decode.decodeString (Json.Decode.at [ "messages" ] (Json.Decode.index 0 (Json.Decode.field "votes" (Json.Decode.list option)))) >> Result.toMaybe)
                    |> Expect.equal [ [ ( "Pizza", 0, [] ), ( "Sushi", 1, [ "Ana" ] ) ] ]
        , Test.test "a poll that can't be sent gets an error to act on" <|
            \() ->
                [ """{"question":"Q?","options":["a","b"]}"""
                , """{"chat":"Ana","options":["a","b"]}"""
                , """{"chat":"Ana","question":"Q?"}"""
                , """{"chat":"Ana","question":"Q?","options":["a"," "]}"""
                , """{"chat":"Ana","question":"Q?","options":["1","2","3","4","5","6","7","8","9","10","11","12","13"]}"""
                , """{"chat":"Ana","question":"Q?","options":["a","b","a "]}"""
                ]
                    |> List.map (\arguments -> linked |> contactSends "hola!" |> asking "?" |> calls "1" "send_poll" arguments |> errors)
                    |> Expect.equal
                        [ [ "A poll needs chat: who it is for." ]
                        , [ "A poll needs a question." ]
                        , [ "A poll needs from 2 to 12 options." ]
                        , [ "A poll needs from 2 to 12 options." ]
                        , [ "A poll needs from 2 to 12 options." ]
                        , [ "The options of a poll have to be different." ]
                        ]
        , Test.test "a group the model prepares shows who will be in it, and waits for our approval" <|
            \() ->
                grouped [ "Ana", "+1 555 000 9999" ]
                    |> Expect.all
                        [ expectView [ Selector.text "Create the group Colegio?" ]
                        , expectView [ Selector.id "proposal", Selector.containing [ Selector.text "Ana" ], Selector.containing [ Selector.text "+4915550001" ], Selector.containing [ Selector.text "+15550009999" ] ]
                        , creations >> Expect.equal []
                        , clickButton "Don't create" >> Expect.all [ creations >> Expect.equal [], errors >> Expect.equal [ "Not created: declined." ] ]
                        ]
        , Test.test "an approved group is created, its chat appears, and the model can write in it" <|
            \() ->
                grouped [ "Ana", "ana", "+1 555 123 4567" ]
                    |> clickButton "Create group"
                    |> Expect.all
                        [ creations >> Expect.equal [ ( "Colegio", [ FakeWhatsApp.anaJid ] ) ]
                        , lookups >> Expect.equal [ Ok """{"result":"Created the group Colegio with Ana."}""" ]
                        , expectView [ Selector.text "Created the group Colegio with Ana." ]
                        , follow "Chats" "/" >> expectView [ Selector.text "You created the group “Colegio”" ]
                        , calls "2" "send_message" """{"chat":"Colegio","text":"hi all"}""" >> expectView [ Selector.text "Send this to Colegio?" ]
                        ]
        , Test.test "somebody who writes from a LID joins with their phone number" <|
            \() ->
                let
                    group run =
                        run |> asking "Make a group" |> calls "1" "create_group" """{"name":"Colegio","members":["Carla","+49 1555 0003"]}"""

                    known =
                        linked |> fromServer (carlaSends [ ( "sender_pn", FakeWhatsApp.carlaJid ) ])
                in
                Expect.all
                    [ \() ->
                        known
                            |> group
                            |> Expect.all
                                [ expectView [ Selector.id "proposal", Selector.containing [ Selector.text "+4915550003" ] ]
                                , clickButton "Create group" >> lookups >> Expect.equal [ Ok """{"result":"Created the group Colegio with Carla."}""" ]
                                ]
                    , \() -> known |> reload |> group |> clickButton "Create group" |> creations |> Expect.equal [ ( "Colegio", [ FakeWhatsApp.carlaLid ] ) ]
                    , \() ->
                        linked
                            |> fromServer (carlaSends [])
                            |> group
                            |> errors
                            |> Expect.equal [ "WhatsApp needs Carla's phone number to add them, and it isn't known here yet: it comes with the next message they send. The user can also give it, with its country code." ]
                    ]
                    ()
        , Test.test "contacts synced before their numbers were kept are read again, once" <|
            \() ->
                let
                    named =
                        synced |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.anaJid (AppState.SaveContact { name = "Ana López", firstName = Nothing }))

                    contacts run =
                        FakeWhatsApp.syncRequests run.world.server
                            |> List.reverse
                            |> List.concat
                            |> List.filter (List.member ( "name", "critical_unblock_low" ))
                            |> List.head
                            |> Maybe.map (List.drop 1)

                    older run =
                        let
                            world =
                                run.world
                        in
                        { run | world = { world | db = Dict.remove "contact-numbers" world.db } }
                in
                [ named |> reload, named |> older |> reload, named |> older |> reload |> reload ]
                    |> List.map contacts
                    |> Expect.equal
                        [ Just [ ( "version", "1" ), ( "return_snapshot", "false" ) ]
                        , Just [ ( "version", "0" ), ( "return_snapshot", "true" ) ]
                        , Just [ ( "version", "1" ), ( "return_snapshot", "false" ) ]
                        ]
        , Test.test "the model hears who WhatsApp didn't add" <|
            \() ->
                grouped [ "Ana", "+1 555 000 9999" ]
                    |> clickButton "Create group"
                    |> lookups
                    |> Expect.equal [ Ok """{"result":"Created the group Colegio with Ana. WhatsApp didn't let you add +15550009999: they may only join by invitation."}""" ]
        , Test.test "the model hears when WhatsApp refuses a group, or never answers" <|
            \() ->
                let
                    waiting =
                        grouped [ "Ana" ] |> serverDoes FakeWhatsApp.refuseNext |> clickButton "Create group"
                in
                Expect.all
                    [ \() -> ready |> calls "1" "create_group" ("{\"name\":\"" ++ String.repeat 101 "x" ++ "\",\"members\":[\"Ana\"]}") |> clickButton "Create group" |> errors |> Expect.equal [ "Not created: group metadata: error 406 not-acceptable" ]
                    , \() -> waiting |> expectView [ Selector.text "Creating the group…" ]
                    , \() -> waiting |> toElm "SocketClosed" [ ( "code", Json.Encode.int 1006 ), ( "reason", Json.Encode.string "" ) ] |> errors |> Expect.equal [ "The connection was lost before WhatsApp answered: the group may have been created." ]
                    , \() -> waiting |> clickButton "Stop" |> prompts "again" |> errors |> Expect.equal [ "Stopped before WhatsApp answered: the group may have been created." ]
                    ]
                    ()
        , Test.test "a group that can't be created gets an error to act on" <|
            \() ->
                [ """{"members":["Ana"]}"""
                , """{"name":"Colegio"}"""
                , """{"name":"Colegio","members":["Zoë"]}"""
                , """{"name":"Colegio","members":["Ana","Weekend plans"]}"""
                , """{"name":"Colegio","members":["+15551234567"]}"""
                ]
                    |> List.map (\arguments -> ready |> calls "1" "create_group" arguments |> errors)
                    |> Expect.equal
                        [ [ "A group needs a name." ]
                        , [ "A group needs members." ]
                        , [ "There is no chat called Zoë. Use list_chats to see their names." ]
                        , [ "Weekend plans is a group: only people can be members." ]
                        , [ "A group needs members besides the user." ]
                        ]
        , Test.test "who wrote to us is listed without groups, by what they last wrote even if we wrote after" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> startChat FakeWhatsApp.anaJid
                    |> say "hey"
                    |> startChat "15550009999@s.whatsapp.net"
                    |> say "anyone?"
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hi")
                    |> asking "?"
                    |> calls "1" "list_chats" """{"senders":true}"""
                    |> Expect.all
                        [ asked
                            >> List.filterMap (Tuple.second >> Json.Decode.decodeString (Json.Decode.field "chats" (Json.Decode.list (Json.Decode.map2 Tuple.pair (Json.Decode.field "chat" Json.Decode.string) (Json.Decode.at [ "last", "text" ] Json.Decode.string)))) >> Result.toMaybe)
                            >> Expect.equal [ [ ( "Ana", "hola!" ) ] ]
                        , expectView [ Selector.text "Looked at who wrote to you" ]
                        ]
        , Test.test "each of several messages needs its own approval" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> asking "?"
                    |> replies "1" """{"role":"assistant","content":"","tool_calls":[{"function":{"name":"send_message","arguments":{"chat":"Ana","text":"one"}}},{"function":{"name":"send_message","arguments":{"chat":"+1 (555) 000-9999","text":"two"}}}]}"""
                    |> clickButton "Send message"
                    |> Expect.all
                        [ expectView [ Selector.text "Send this to +15550009999?" ]
                        , roles >> Expect.equal [ "system", "user" ]
                        , clickButton "Don't send" >> roles >> Expect.equal [ "system", "user", "assistant", "tool", "tool" ]
                        , clickButton "Don't send" >> (\run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server) >> Expect.equal [ ( Nothing, "one" ) ]
                        ]
        , Test.test "a name that fits several people isn't guessed at; a whole word wins over part of one" <|
            \() ->
                let
                    run =
                        synced
                            |> fromServer (FakeWhatsApp.phoneChanges "15550000001@s.whatsapp.net" (AppState.SaveContact { name = "Zoë Marsh", firstName = Nothing }))
                            |> fromServer (FakeWhatsApp.phoneChanges "15550000002@s.whatsapp.net" (AppState.SaveContact { name = "Zoë Lind", firstName = Nothing }))
                            |> fromServer (FakeWhatsApp.phoneChanges "15550000003@s.whatsapp.net" (AppState.SaveContact { name = "Hana Novak", firstName = Nothing }))

                    to name =
                        run |> asking "?" |> calls "1" "send_message" ("""{"text":"hi","chat":\"""" ++ name ++ "\"}")
                in
                Expect.all
                    [ \() -> to "zoë" |> errors |> Expect.equal [ "Several chats match zoë. Use the number of one of them: Zoë Marsh (+15550000001), Zoë Lind (+15550000002)" ]
                    , \() -> to "marsh" |> expectView [ Selector.text "Send this to Zoë Marsh?" ]
                    , \() -> to "ana" |> expectView [ Selector.text "Send this to Ana?" ]
                    ]
                    ()
        , Test.test "once messages were looked up, the conversation can't move to a cloud model" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> asking "?"
                    |> calls "1" "list_chats" "{}"
                    |> answers "2" "hola!"
                    |> expectView [ Selector.tag "option", Selector.disabled True, Selector.text "gpt-oss:120b-cloud (cloud: needs a new chat)" ]
        , Test.test "attached files are listed to the model by number, and pictures shown to one that sees" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> askingWith [ photo, song ] [ sharp ] "What's this?"
                    |> Expect.all
                        [ asked >> List.filter (Tuple.first >> (==) "user") >> Expect.equal [ ( "user", "What's this?\n\n[Attached files: 1. cat.png (image/png), 2. song.mp3 (audio/mpeg)]" ) ]
                        , pictures >> Expect.equal [ Base64.fromBytes picture ]
                        , expectView [ Selector.text "What's this?" ]
                        , expectView [ Selector.tag "img", Selector.attribute (Html.Attributes.alt "cat.png") ]
                        , expectView [ Selector.text "song.mp3" ]
                        ]
        , Test.test "files go out once approved, the text as the caption of the first that can have one" <|
            \() ->
                let
                    proposal =
                        linked
                            |> contactSends "hola!"
                            |> askingWith [ song, photo, report ] [ sharp ] "Send Ana all this, say look!"
                            |> calls "1" "send_message" """{"chat":"Ana","text":"look!","files":[1,2,3]}"""
                in
                proposal
                    |> Expect.all
                        [ expectView [ Selector.text "Send this to Ana?" ]
                        , expectView [ Selector.id "proposal", Selector.containing [ Selector.text "look!" ] ]
                        , anaGot >> Expect.equal []
                        , clickButton "Send message"
                            >> Expect.all
                                [ anaGot
                                    >> List.sortBy (\( kind, _, _ ) -> kind)
                                    >> Expect.equal
                                        [ ( "audio", Nothing, Ok (Base64.fromBytes picture) )
                                        , ( "document", Nothing, Ok (Base64.fromBytes picture) )
                                        , ( "image", Just "look!", Ok (Base64.fromBytes picture) )
                                        ]
                                , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> List.filter (Tuple.second >> (==) "look!") |> List.length |> Expect.atMost 1
                                , lookups >> Expect.equal [ Ok """{"result":"On its way to Ana."}""" ]
                                ]
                        , clickButton "Don't send" >> anaGot >> Expect.equal []
                        ]
        , Test.test "text with only audio files goes in a message of its own" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> askingWith [ song ] [ sharp ] "Send Ana this song"
                    |> calls "1" "send_message" """{"chat":"Ana","text":"our song","files":[1]}"""
                    |> clickButton "Send message"
                    |> Expect.all
                        [ anaGot >> Expect.equal [ ( "audio", Nothing, Ok (Base64.fromBytes picture) ) ]
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> List.member ( Nothing, "our song" ) |> Expect.equal True
                        ]
        , Test.test "files keep their number in later prompts, until a new chat" <|
            \() ->
                let
                    later =
                        linked
                            |> contactSends "hola!"
                            |> askingWith [ song ] [ sharp ] "one"
                            |> answers "1" "ok"
                            |> attaches [ photo ]
                            |> prompts "two"

                    sends number =
                        calls "2" "send_message" ("""{"chat":"Ana","files":[""" ++ number ++ "]}")
                in
                later
                    |> Expect.all
                        [ asked >> List.filter (Tuple.first >> (==) "user") >> List.map Tuple.second >> Expect.equal [ "one\n\n[Attached files: 1. song.mp3 (audio/mpeg)]", "two\n\n[Attached files: 2. cat.png (image/png)]" ]
                        , sends "2" >> clickButton "Send message" >> anaGot >> Expect.equal [ ( "image", Nothing, Ok (Base64.fromBytes picture) ) ]
                        , sends "3" >> errors >> Expect.equal [ "There is no attached file number 3: the user attached 2." ]
                        , sends "0" >> errors >> Expect.equal [ "There is no attached file number 0: the user attached 2." ]
                        , answers "2" "ok" >> clickButton "New chat" >> prompts "three" >> calls "3" "send_message" """{"chat":"Ana","files":[1]}""" >> errors >> Expect.equal [ "There is no attached file number 1: the user attached 0." ]
                        ]
        , Test.test "any file can be attached for a model that can send it, only pictures for another" <|
            \() ->
                [ [ sharp ], [ { sharp | remote = True } ] ]
                    |> List.map
                        (\models ->
                            linked
                                |> askingAmong models "hi"
                                |> clickButton
                                    (if List.any .remote models then
                                        "Attach images"

                                     else
                                        "Attach files"
                                    )
                                |> (\run -> ProgramTest.getOutgoingPortValues "select" run.test |> Result.withDefault [] |> List.map (Json.Encode.encode 0))
                        )
                    |> Expect.equal [ [ "[]" ], [ """["image/*"]""" ] ]
        , Test.test "a voice message is spoken, can be heard first, and goes out as one once approved" <|
            \() ->
                let
                    recording =
                        linked |> contactSends "hola!" |> dictates [ sharp, voice ]

                    heard =
                        recording |> speaks |> records [ "AQID", "BAUG" ]
                in
                Expect.all
                    [ \() -> recording |> expectView [ Selector.text "Recording the voice message…" ]
                    , \() -> recording |> toSpeak |> Expect.equal [ """{"model":"phonon","input":"On my way","response_format":"pcm"}""" ]
                    , \() -> heard |> expectView [ Selector.tag "audio" ]
                    , \() -> heard |> expectView [ Selector.text "“On my way”" ]
                    , \() -> heard |> anaGot |> Expect.equal []
                    , \() ->
                        heard
                            |> clickButton "Send message"
                            |> Expect.all
                                [ anaGot >> Expect.equal [ ( "audio", Nothing, Ok (Base64.fromBytes (Ogg.opus (List.map Hex.toBytes [ "010203", "040506" ]))) ) ]
                                , \run ->
                                    FakeWhatsApp.media FakeWhatsApp.anaJid run.world.server
                                        |> List.map (\m -> ( m.mimetype, Maybe.map (\said -> ( said.seconds, Hex.fromBytes said.waveform )) m.voice ))
                                        |> Expect.equal [ ( Just "audio/ogg; codecs=opus", Just ( 1, "003264" ) ) ]
                                , \run -> sentMessageTypes run |> List.concatMap Tuple.second |> List.all ((==) "ptt") |> Expect.equal True
                                , lookups >> Expect.equal [ Ok """{"result":"On its way to Ana."}""" ]
                                ]
                    ]
                    ()
        , Test.test "a voice message that can't be recorded is an error, and nothing goes out" <|
            \() ->
                let
                    recording =
                        linked |> contactSends "hola!" |> dictates [ sharp, voice ]
                in
                Expect.all
                    [ \() -> linked |> contactSends "hola!" |> dictates [ sharp, { voice | remote = True } ] |> errors |> Expect.equal [ "Not sent: there is no speech model on the user's Ollama. They could install one, such as phonon:multilingual." ]
                    , \() -> recording |> spoke (Err (Ollama.Client.BadStatus { status = 400, message = "no speakable text" })) |> errors |> Expect.equal [ "Not sent, it couldn't be recorded: HTTP 400: no speakable text" ]
                    , \() -> recording |> speaks |> (\run -> toElm "VoiceEncodeErr" [ ( "id", Json.Encode.int (speaking run) ), ( "error", Json.Encode.string "no Opus" ) ] run) |> errors |> Expect.equal [ "Not sent, it couldn't be recorded: the browser can't encode it: no Opus" ]
                    , \() -> recording |> speaks |> records [] |> errors |> Expect.equal [ "Not sent, it couldn't be recorded: the speech model made no sound." ]
                    , \() -> linked |> contactSends "hola!" |> askingWith [ song ] [ sharp, voice ] "?" |> calls "1" "send_message" """{"chat":"Ana","text":"hi","voice":true,"files":[1]}""" |> errors |> Expect.equal [ "A voice message can't bring files. Send them in a message of their own, without voice." ]
                    ]
                    ()
        , Test.test "a recording that was stopped never stands in for the next one" <|
            \() ->
                let
                    first =
                        linked |> contactSends "hola!" |> dictates [ sharp, voice ]

                    next =
                        first |> clickButton "Stop" |> prompts "again" |> calls "2" "send_message" """{"chat":"Ana","text":"Something else","voice":true}"""
                in
                next
                    |> toElm "VoiceEncodeOk" [ ( "id", Json.Encode.int (speaking first) ), ( "packets", Json.Encode.list Json.Encode.string [ "AQID" ] ), ( "waveform", Json.Encode.string "" ) ]
                    |> Expect.all
                        [ expectView [ Selector.text "Recording the voice message…" ]
                        , speaks >> records [ "AQID" ] >> expectView [ Selector.text "“Something else”" ]
                        ]
        , Test.test "messages are found by the kind of file they bring" <|
            \() ->
                let
                    run =
                        linked
                            |> contactSends "no file"
                            |> contactSendsMedia (attached Message.Image)
                            |> contactSendsMedia (attached Message.Audio)

                    found kind =
                        run |> asking "?" |> calls "1" "read_messages" ("""{"file":\"""" ++ kind ++ "\"}") |> ids |> List.length
                in
                List.map found [ "photo", "audio", "any", "video" ]
                    |> Expect.equal [ 1, 1, 2, 0 ]
        , Test.test "a photo is downloaded and goes to a model that sees" <|
            \() ->
                opening [ sharp ] Message.Image
                    |> Expect.all
                        [ lookups >> List.drop 1 >> Expect.equal [ Ok """{"images":"Attached: the picture"}""" ]
                        , pictures >> Expect.equal [ Base64.fromBytes picture ]
                        , expectView [ Selector.tag "img", Selector.attribute (Html.Attributes.alt "What the model saw") ]
                        ]
        , Test.test "a model that can't see hears so, and gets no picture" <|
            \() ->
                opening [ { sharp | capabilities = [ Ollama.Models.Completion, Ollama.Models.Tools ] } ] Message.Image
                    |> Expect.all
                        [ lookups >> List.drop 1 >> Expect.equal [ Ok """{"note":"You can't see pictures. The user could pick a model with vision."}""" ]
                        , pictures >> Expect.equal []
                        ]
        , Test.test "an audio is decoded, and transcribed by the local model that listens, never a cloud one" <|
            \() ->
                opening [ sharp, { ears | name = "cloud", remote = True }, ears ] Message.Audio
                    |> Expect.all
                        [ expectView [ Selector.text "Opening the file…" ]
                        , toDecode >> Expect.equal [ ( False, Base64.fromBytes picture ) ]
                        , decodes { seconds = 4.2, frames = [], audio = Just "UklGRg==" }
                            >> Expect.all
                                [ expectView [ Selector.text "Listening…" ]
                                , toTranscribe >> List.map (List.drop 1) >> Expect.equal [ [ "gemma4", "UklGRg==" ] ]
                                , transcribes (Ok "see you at 8:40")
                                    >> Expect.all
                                        [ lookups >> List.drop 1 >> Expect.equal [ Ok """{"seconds":4,"transcript":"see you at 8:40"}""" ]
                                        , expectView [ Selector.text "“see you at 8:40”" ]
                                        ]
                                , transcribes (Err Ollama.Client.Timeout)
                                    >> notes
                                    >> Expect.equal [ "Its sound couldn't be transcribed: The request timed out." ]
                                ]
                        ]
        , Test.test "without a local model that listens, the model hears what is missing" <|
            \() ->
                opening [ sharp, { ears | remote = True } ] Message.Audio
                    |> decodes { seconds = 4, frames = [], audio = Just "UklGRg==" }
                    |> Expect.all
                        [ toTranscribe >> Expect.equal []
                        , notes >> Expect.equal [ "Its sound couldn't be transcribed: none of the user's local models can listen. They could install one that takes audio, such as gemma4." ]
                        ]
        , Test.test "a video becomes stills and a transcript" <|
            \() ->
                opening [ sharp, ears ] Message.Video
                    |> decodes { seconds = 2, frames = [ "AAAA", "BBBB" ], audio = Just "UklGRg==" }
                    |> transcribes (Ok "look!")
                    |> Expect.all
                        [ toDecode >> Expect.equal [ ( True, Base64.fromBytes picture ) ]
                        , lookups >> List.drop 1 >> Expect.equal [ Ok """{"images":"Attached: 2 stills of the video, in order and evenly spread","seconds":2,"transcript":"look!"}""" ]
                        , pictures >> Expect.equal [ "AAAA", "BBBB" ]
                        ]
        , Test.test "a silent video isn't transcribed" <|
            \() ->
                opening [ sharp, ears ] Message.Video
                    |> decodes { seconds = 1, frames = [ "AAAA" ], audio = Nothing }
                    |> Expect.all
                        [ toTranscribe >> Expect.equal []
                        , notes >> Expect.equal [ "There is nothing to hear in it." ]
                        ]
        , Test.test "a file the browser can't play, one that is gone, a document and a made-up id are errors" <|
            \() ->
                Expect.all
                    [ \() ->
                        opening [ sharp, ears ] Message.Audio
                            |> (\run -> run |> toElm "MediaDecodeErr" [ ( "key", Json.Encode.string (decoding run) ), ( "error", Json.Encode.string "EncodingError" ) ])
                            |> errors
                            |> Expect.equal [ "The browser can't play this file: EncodingError" ]
                    , \() ->
                        linked
                            |> contactSendsMedia (attached Message.Audio)
                            |> withServer FakeWhatsApp.forgetMedia
                            |> opens [ sharp, ears ]
                            |> errors
                            |> Expect.equal [ "The file couldn't be downloaded: HTTP 404. WhatsApp doesn't keep old files forever." ]
                    , \() -> opening [ sharp ] Message.Document |> errors |> Expect.equal [ "Documents can't be opened here. The user can download it from the chat." ]
                    , \() -> linked |> asking "?" |> calls "1" "open_file" """{"id":"nope"}""" |> errors |> Expect.equal [ "There is no file with the id nope. read_messages gives the ids." ]
                    ]
                    ()
        , Test.test "stopped while it listens, what comes later is ignored and the next prompt goes out" <|
            \() ->
                opening [ sharp, ears ] Message.Audio
                    |> decodes { seconds = 4, frames = [], audio = Just "UklGRg==" }
                    |> clickButton "Stop"
                    |> transcribes (Ok "too late")
                    |> (\run -> { run | test = run.test |> ProgramTest.fillIn "prompt" "Message" "never mind" |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "prompt" ]) (keydown { key = "Enter", shift = False, composing = False }) })
                    |> pump
                    |> Expect.all
                        [ errors >> Expect.equal [ "Stopped by the user." ]
                        , roles >> Expect.equal [ "system", "user", "assistant", "tool", "assistant", "tool", "user" ]
                        ]
        ]


photo : Tools.Attached
photo =
    { name = "cat.png", mimetype = "image/png", content = picture }


song : Tools.Attached
song =
    { name = "song.mp3", mimetype = "audio/mpeg", content = picture }


report : Tools.Attached
report =
    { name = "report.pdf", mimetype = "application/pdf", content = picture }


voice : Ollama.Models.Model
voice =
    { name = "phonon", size = 1, capabilities = [ Ollama.Models.Speech ], remote = False }


attaches : List Tools.Attached -> Run -> Run
attaches files run =
    { run | test = ProgramTest.update (Main.LoadedAttachments files) run.test }


askingWith : List Tools.Attached -> List Ollama.Models.Model -> String -> Run -> Run
askingWith files models prompt =
    attaches files >> askingAmong models prompt


{-| What Ana got in files: kind, caption, and the content once decrypted.
-}
anaGot : Run -> List ( String, Maybe String, Result String String )
anaGot run =
    FakeWhatsApp.media FakeWhatsApp.anaJid run.world.server
        |> List.map
            (\m ->
                ( Message.kindToString m.kind
                , m.caption
                , m.reference
                    |> Maybe.andThen (\r -> FakeWhatsApp.download r run.world.server |> Maybe.map (MediaCrypto.decrypt (Media.cryptoKind m.kind) r))
                    |> Result.fromMaybe "not on the CDN"
                    |> Result.andThen (Result.mapError MediaCrypto.errorToString)
                    |> Result.map Base64.fromBytes
                )
            )


{-| The model wants to say "On my way" to Ana.
-}
dictates : List Ollama.Models.Model -> Run -> Run
dictates models =
    askingAmong models "Tell Ana I'm on my way, in a voice message"
        >> calls "1" "send_message" """{"chat":"Ana","text":"On my way","voice":true}"""


speaks : Run -> Run
speaks =
    spoke (Ok picture)


spoke : Result Ollama.Client.Error Bytes.Bytes -> Run -> Run
spoke result run =
    { run | test = ProgramTest.update (Main.Spoke (speaking run) result) run.test } |> pump


{-| The browser's answer to the latest speech it was given.
-}
records : List String -> Run -> Run
records packets run =
    run
        |> toElm "VoiceEncodeOk"
            [ ( "id", Json.Encode.int (speaking run) )
            , ( "packets", Json.Encode.list Json.Encode.string packets )
            , ( "waveform", Json.Encode.string "ADJk" )
            ]


speaking : Run -> Int
speaking run =
    ProgramTest.getOutgoingPortValues "speak" run.test
        |> Result.withDefault []
        |> List.filterMap (Json.Decode.decodeValue (Json.Decode.index 0 Json.Decode.int) >> Result.toMaybe)
        |> List.head
        |> Maybe.withDefault -1


toSpeak : Run -> List String
toSpeak run =
    ProgramTest.getOutgoingPortValues "speak" run.test
        |> Result.withDefault []
        |> List.filterMap (Json.Decode.decodeValue (Json.Decode.index 1 Json.Decode.value) >> Result.toMaybe)
        |> List.map (Json.Encode.encode 0)


{-| A local model that sees but can't listen.
-}
sharp : Ollama.Models.Model
sharp =
    { name = "qwen4", size = 1, capabilities = [ Ollama.Models.Completion, Ollama.Models.Vision, Ollama.Models.Tools ], remote = False }


ears : Ollama.Models.Model
ears =
    { name = "gemma4", size = 1, capabilities = [ Ollama.Models.Completion, Ollama.Models.Audio ], remote = False }


attached : Message.Kind -> { kind : Message.Kind, content : Bytes.Bytes, mimetype : String, caption : Maybe String, name : Maybe String }
attached kind =
    { kind = kind, content = picture, mimetype = "application/octet-stream", caption = Nothing, name = Nothing }


{-| Ana sent a file, and the model found it and opens it.
-}
opening : List Ollama.Models.Model -> Message.Kind -> Run
opening models kind =
    linked |> contactSendsMedia (attached kind) |> opens models


opens : List Ollama.Models.Model -> Run -> Run
opens models run =
    let
        reading =
            run |> askingAmong models "What did Ana send?" |> calls "1" "read_messages" "{}"
    in
    reading |> calls "2" "open_file" ("""{"id":\"""" ++ String.concat (ids reading) ++ "\"}")


{-| The browser's answer to the latest file it was given.
-}
decodes : { seconds : Float, frames : List String, audio : Maybe String } -> Run -> Run
decodes media run =
    run
        |> toElm "MediaDecodeOk"
            [ ( "key", Json.Encode.string (decoding run) )
            , ( "seconds", Json.Encode.float media.seconds )
            , ( "frames", Json.Encode.list Json.Encode.string media.frames )
            , ( "audio", media.audio |> Maybe.map Json.Encode.string |> Maybe.withDefault Json.Encode.null )
            ]


transcribes : Result Ollama.Client.Error String -> Run -> Run
transcribes result run =
    { run | test = ProgramTest.update (Main.Transcribed (decoding run) result) run.test } |> pump


decoding : Run -> String
decoding =
    sentMedia (Json.Decode.field "key" Json.Decode.string) >> List.head >> Maybe.withDefault ""


toDecode : Run -> List ( Bool, String )
toDecode =
    sentMedia (Json.Decode.map2 Tuple.pair (Json.Decode.field "video" Json.Decode.bool) (Json.Decode.field "data" Json.Decode.string))


sentMedia : Json.Decode.Decoder a -> Run -> List a
sentMedia decoder run =
    ProgramTest.getOutgoingPortValues "interopFromElm" run.test
        |> Result.withDefault []
        |> List.filterMap
            (Json.Decode.decodeValue
                (Json.Decode.field "tag" Json.Decode.string
                    |> Json.Decode.andThen
                        (\tag ->
                            if tag == "DecodeMedia" then
                                Json.Decode.field "data" decoder

                            else
                                Json.Decode.fail tag
                        )
                )
                >> Result.toMaybe
            )


{-| The attachment's key, the model and the sound of each transcription asked for.
-}
toTranscribe : Run -> List (List String)
toTranscribe run =
    ProgramTest.getOutgoingPortValues "transcribe" run.test
        |> Result.withDefault []
        |> List.filterMap (Json.Decode.decodeValue (Json.Decode.list Json.Decode.string) >> Result.toMaybe)


ids : Run -> List String
ids =
    asked
        >> List.filter (Tuple.first >> (==) "tool")
        >> List.filterMap (Tuple.second >> Json.Decode.decodeString (Json.Decode.field "messages" (Json.Decode.list (Json.Decode.maybe (Json.Decode.field "id" Json.Decode.string)))) >> Result.toMaybe)
        >> List.concat
        >> List.filterMap identity


notes : Run -> List String
notes =
    asked >> List.filterMap (Tuple.second >> Json.Decode.decodeString (Json.Decode.field "note" Json.Decode.string) >> Result.toMaybe)


{-| The images that go with what tools returned, in the latest request.
-}
pictures : Run -> List String
pictures run =
    ProgramTest.getOutgoingPortValues "interopFromElm" run.test
        |> Result.withDefault []
        |> List.filterMap
            (Json.Decode.decodeValue
                (Json.Decode.at [ "data", "message", "body", "messages" ]
                    (Json.Decode.list (Json.Decode.oneOf [ Json.Decode.field "images" (Json.Decode.list Json.Decode.string), Json.Decode.succeed [] ]))
                )
                >> Result.toMaybe
            )
        |> List.head
        |> Maybe.withDefault []
        |> List.concat


{-| Ana wrote, and the model has a message for her.
-}
proposed : Run
proposed =
    linked
        |> contactSends "hola!"
        |> asking "Tell Ana I'm on my way"
        |> calls "1" "send_message" """{"chat":"Ana","text":"on my way"}"""


{-| Ana wrote, and so did Bob in a group.
-}
ready : Run
ready =
    linked
        |> contactSends "hola!"
        |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hi")
        |> asking "Make a group"


grouped : List String -> Run
grouped members =
    ready |> calls "1" "create_group" (Json.Encode.encode 0 (Json.Encode.object [ ( "name", Json.Encode.string "Colegio" ), ( "members", Json.Encode.list Json.Encode.string members ) ]))


carlaSends : List ( String, String ) -> FakeWhatsApp.Server -> ( FakeWhatsApp.Server, List FakeWhatsApp.Output )
carlaSends numbers =
    FakeWhatsApp.sends FakeWhatsApp.carlaLid (( "notify", "Carla" ) :: numbers) (Message.text "hola")


{-| The groups our client asked for: their name and members.
-}
creations : Run -> List ( String, List String )
creations run =
    sentNodes "iq" [ ( "xmlns", "w:g2" ) ] run
        |> List.filterMap (BinaryNode.child "create")
        |> List.map (\node -> ( BinaryNode.attr "subject" node |> Maybe.withDefault "", BinaryNode.children "participant" node |> List.filterMap (BinaryNode.attr "jid") ))


{-| Ana wrote, and the model has a poll for her.
-}
polled : Run
polled =
    linked
        |> contactSends "hola!"
        |> asking "Ask Ana what she wants for dinner"
        |> calls "1" "send_poll" """{"chat":"Ana","question":"Dinner?","options":["Pizza","Sushi"]}"""


anaPolls : Run -> List ( String, List String, Int )
anaPolls run =
    FakeWhatsApp.polls FakeWhatsApp.anaJid run.world.server |> List.map (\p -> ( p.question, p.options, p.selectable ))


{-| A vote in the only poll Ana got, sealed as `voter` would.
-}
ballot : String -> String -> List String -> Run -> Bytes.Bytes
ballot voter chat options run =
    let
        utf8 =
            Bytes.Encode.string >> Bytes.Encode.encode

        id =
            firstId run

        secret =
            secrets run |> List.head |> Maybe.andThen Base64.toBytes |> Maybe.withDefault (utf8 "")

        iv =
            utf8 "twelve bytes"
    in
    Crypto.aesGcmEncrypt
        { key = Crypto.hkdf { salt = utf8 "", info = utf8 (id ++ "15551234567@s.whatsapp.net" ++ voter ++ "Poll Vote"), length = 32 } secret
        , iv = iv
        , aad = utf8 (id ++ "\u{0000}" ++ voter)
        }
        (Protobuf.Encode.encode (Protobuf.Encode.message (List.map (\option -> ( 1, Protobuf.Encode.bytes (Crypto.sha256 (utf8 option)) )) options)))
        |> Maybe.map
            (\payload ->
                Protobuf.Encode.encode
                    (Protobuf.Encode.message
                        [ ( 50
                          , Protobuf.Encode.message
                                [ ( 1, Protobuf.Encode.message [ ( 1, Protobuf.Encode.string chat ), ( 3, Protobuf.Encode.string id ) ] )
                                , ( 2, Protobuf.Encode.message [ ( 1, Protobuf.Encode.bytes payload ), ( 2, Protobuf.Encode.bytes iv ) ] )
                                ]
                          )
                        ]
                    )
            )
        |> Maybe.withDefault (utf8 "")


{-| The options of the stored poll, with the names and number of who picked each.
-}
tallies : Run -> List ( String, List String, String )
tallies run =
    storedEntries run
        |> List.concatMap
            (\entry ->
                case entry.kind of
                    Chat.Poll poll votes ->
                        List.map
                            (\option ->
                                let
                                    voters =
                                        Dict.values votes |> List.filter (.options >> List.member option) |> List.filterMap .name
                                in
                                ( option, voters, String.fromInt (List.length voters) )
                            )
                            poll.options

                    _ ->
                        []
            )


secrets : Run -> List String
secrets run =
    FakeWhatsApp.polls FakeWhatsApp.anaJid run.world.server |> List.filterMap .secret


{-| On the Ollama page, with a local and a cloud model, the prompt sent.
-}
asking : String -> Run -> Run
asking =
    askingAmong
        [ { name = "qwen4", size = 1, capabilities = [ Ollama.Models.Completion, Ollama.Models.Tools ], remote = False }
        , { name = "gpt-oss:120b-cloud", size = 1, capabilities = [ Ollama.Models.Completion, Ollama.Models.Tools ], remote = True }
        ]


askingAmong : List Ollama.Models.Model -> String -> Run -> Run
askingAmong models prompt run =
    { run
        | test =
            run.test
                |> ProgramTest.clickLink "Ollama" "/chat"
                |> ProgramTest.update (Main.GotOllamaModels (Ok models))
    }
        |> prompts prompt


prompts : String -> Run -> Run
prompts prompt run =
    { run
        | test =
            run.test
                |> ProgramTest.fillIn "prompt" "Message" prompt
                |> ProgramTest.simulateDomEvent (Query.find [ Selector.id "prompt" ]) (keydown { key = "Enter", shift = False, composing = False })
    }
        |> pump


{-| The model's reply in stream `id` is a tool call.
-}
calls : String -> String -> String -> Run -> Run
calls id name arguments =
    replies id ("""{"role":"assistant","content":"","tool_calls":[{"function":{"name":\"""" ++ name ++ """","arguments":""" ++ arguments ++ "}}]}")


answers : String -> String -> Run -> Run
answers id text =
    replies id ("""{"role":"assistant","content":\"""" ++ text ++ "\"}")


replies : String -> String -> Run -> Run
replies id reply =
    let
        event name fields =
            toElm "OllamaEvent" [ ( "event", Json.Encode.object (( "tag", Json.Encode.string name ) :: ( "id", Json.Encode.string id ) :: fields) ) ]

        line json =
            event "Line" [ ( "line", Json.Encode.string json ) ]
    in
    event "Started" [ ( "controller", Json.Encode.string "AbortController" ) ]
        >> line ("""{"message":""" ++ reply ++ ""","done":false}""")
        >> line """{"message":{"role":"assistant","content":""},"done":true,"done_reason":"stop"}"""
        >> event "Ended" []
        >> pump


{-| What the latest request tells the model that its tools returned.
-}
lookups : Run -> List (Result Json.Decode.Error String)
lookups =
    asked
        >> List.filter (Tuple.first >> (==) "tool")
        >> List.map (Tuple.second >> Json.Decode.decodeString (Json.Decode.dict Json.Decode.value) >> Result.map (Json.Encode.dict identity identity >> Json.Encode.encode 0))


texts : Run -> Result String (List String)
texts =
    asked
        >> List.filter (Tuple.first >> (==) "tool")
        >> List.map Tuple.second
        >> String.concat
        >> Json.Decode.decodeString (Json.Decode.field "messages" (Json.Decode.list (Json.Decode.field "text" Json.Decode.string)))
        >> Result.mapError Json.Decode.errorToString


errors : Run -> List String
errors =
    asked >> List.filterMap (Tuple.second >> Json.Decode.decodeString (Json.Decode.field "error" Json.Decode.string) >> Result.toMaybe)


roles : Run -> List String
roles =
    asked >> List.map Tuple.first


{-| The role and content of the messages in the latest request to Ollama.
-}
asked : Run -> List ( String, String )
asked run =
    ProgramTest.getOutgoingPortValues "interopFromElm" run.test
        |> Result.withDefault []
        |> List.filterMap
            (Json.Decode.decodeValue
                (Json.Decode.at [ "data", "message", "body", "messages" ]
                    (Json.Decode.list (Json.Decode.map2 Tuple.pair (Json.Decode.field "role" Json.Decode.string) (Json.Decode.field "content" Json.Decode.string)))
                )
                >> Result.toMaybe
            )
        |> List.head
        |> Maybe.withDefault []


chatting : Test.Test
chatting =
    Test.describe "The page"
        [ Test.test "the send button sends too" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> typeDraft "hi Ana"
                    |> (\run -> pump { run | test = ProgramTest.simulateDomEvent (Query.find [ Selector.tag "form", Selector.containing [ Selector.id "draft" ] ]) Event.submit run.test })
                    |> Expect.all
                        [ \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal [ ( Nothing, "hi Ana" ) ]
                        , expectDraft ""
                        ]
        , Test.test "Shift+Enter and an input method's Enter don't send" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> Expect.all
                        (List.map
                            (\pressed run ->
                                run.test
                                    |> ProgramTest.expectView
                                        (Query.find [ Selector.id "draft" ]
                                            >> Event.simulate (keydown pressed |> (\( name, value ) -> Event.custom name value))
                                            >> Event.toResult
                                            >> Expect.err
                                        )
                            )
                            [ { key = "Enter", shift = True, composing = False }, { key = "Enter", shift = False, composing = True } ]
                        )
        , Test.test "each chat keeps its own draft, and the list shows it" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> typeDraft "for Ana"
                    |> startChat "15550009999@s.whatsapp.net"
                    |> Expect.all
                        [ expectDraft ""
                        , expectChats [ Selector.text "for Ana" ]
                        , openChat "Ana" >> expectDraft "for Ana"
                        ]
        , Test.test "editing a message leaves the draft alone" <|
            \() ->
                linked
                    |> startChat FakeWhatsApp.anaJid
                    |> say "see you at 5"
                    |> typeDraft "half a thought"
                    |> inMessage "see you at 5" (ProgramTest.clickButton "Edit")
                    |> Expect.all
                        [ expectDraft "see you at 5"
                        , (\run -> pump { run | test = press "Escape" run.test }) >> expectDraft "half a thought"
                        ]
        , Test.test "while the connection is down the chats stay, and what we send waits in the composer" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> toElm "SocketClosed" [ ( "code", Json.Encode.int 1006 ), ( "reason", Json.Encode.string "" ) ]
                    |> say "are you there?"
                    |> Expect.all
                        [ expectChats [ Selector.text "hola!" ]
                        , expectView [ Selector.text "Reconnecting…" ]
                        , expectDraft "are you there?"
                        , \run -> FakeWhatsApp.inbox FakeWhatsApp.anaJid run.world.server |> Expect.equal []
                        ]
        , Test.test "a contact isn't online or typing while we aren't connected" <|
            \() ->
                linked
                    |> contactSends "hola!"
                    |> openChat "Ana"
                    |> fromServer (FakeWhatsApp.contactTyping True)
                    |> Expect.all
                        [ expectView [ Selector.text "typing…" ]
                        , toElm "SocketClosed" [ ( "code", Json.Encode.int 1006 ), ( "reason", Json.Encode.string "" ) ]
                            >> (\run -> ProgramTest.expectViewHasNot [ Selector.text "typing…" ] run.test)
                        ]
        , Test.test "what arrives in the open chat while on another page is unread until we are back" <|
            \() ->
                let
                    away =
                        linked
                            |> contactSends "one"
                            |> openChat "Ana"
                            |> follow "Ollama" "/chat"
                            |> contactSends "two"
                in
                away
                    |> Expect.all
                        [ expectView [ labelled "Unread messages" ]
                        , follow "Chats" "/" >> (\run -> ProgramTest.expectViewHasNot [ labelled "Unread messages" ] run.test)
                        ]
        , Test.test "the Unread filter shows only chats with something new" <|
            \() ->
                linked
                    |> startChat "15550009999@s.whatsapp.net"
                    |> say "hi there"
                    |> contactSends "hola!"
                    |> clickButton "Unread (1)"
                    |> Expect.all
                        [ expectChats [ Selector.text "Ana" ]
                        , \run -> ProgramTest.expectView (Query.find [ Selector.id "chats" ] >> Query.hasNot [ Selector.text "hi there" ]) run.test
                        ]
        , Test.test "searching finds saved contacts without a chat yet" <|
            \() ->
                synced
                    |> fromServer (FakeWhatsApp.phoneChanges "15550009999@s.whatsapp.net" (AppState.SaveContact { name = "Zoë Marsh", firstName = Nothing }))
                    |> searchFor "zoë"
                    |> Expect.all
                        [ \run -> ProgramTest.expectView (Query.find [ Selector.id "chats" ] >> Query.hasNot [ Selector.text "hola!" ]) run.test
                        , openChat "Zoë Marsh" >> say "hi Zoë" >> expectInMessage "hi Zoë" []
                        ]
        , Test.test "somebody who writes from a LID goes by the name we saved their number under, everywhere" <|
            \() ->
                let
                    saved =
                        linked
                            |> fromServer (carlaSends [ ( "sender_pn", FakeWhatsApp.carlaJid ) ])
                            |> fromServer FakeWhatsApp.phoneSharesKey
                            |> fromServer (FakeWhatsApp.phoneChanges FakeWhatsApp.carlaJid (AppState.SaveContact { name = "Carla Ruiz", firstName = Nothing }))

                    hasNot text run =
                        ProgramTest.expectViewHasNot [ Selector.containing [ Selector.text text ] ] run.test
                in
                Expect.all
                    [ \() -> saved |> expectView [ Selector.id "chats", Selector.containing [ Selector.text "Carla Ruiz" ] ]
                    , \() -> saved |> searchFor "carla" |> hasNot "Contacts"
                    , \() -> saved |> searchFor "15550003" |> expectView [ Selector.id "chats", Selector.containing [ Selector.text "Carla Ruiz" ] ]
                    , \() ->
                        saved
                            |> openChat "Carla Ruiz"
                            |> clickButton "Chat details"
                            |> Expect.all [ expectView [ Selector.text "+4915550003" ], hasNot "55501" ]
                    , \() ->
                        saved
                            |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "ask @55501, not @777")
                            |> openChat "Weekend plans"
                            |> Expect.all [ expectView [ Selector.text "ask @Carla Ruiz, not @777" ], hasNot "@55501" ]
                    , \() ->
                        saved
                            |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hi")
                            |> fromServer (FakeWhatsApp.addMember FakeWhatsApp.carlaLid)
                            |> openChat "Weekend plans"
                            |> expectView [ Selector.text "Ana added Carla Ruiz" ]
                    , \() -> saved |> asking "?" |> calls "1" "send_message" """{"chat":"Carla Ruiz","text":"hi"}""" |> expectView [ Selector.text "Send this to Carla Ruiz?" ]
                    , \() -> saved |> asking "?" |> calls "1" "read_messages" """{"chat":"+4915550003"}""" |> texts |> Expect.equal (Ok [ "hola" ])
                    ]
                    ()
        , Test.test "a notice from before we knew somebody's name shows it once we do" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hi")
                    |> fromServer (FakeWhatsApp.addMember FakeWhatsApp.carlaLid)
                    |> fromServer (carlaSends [])
                    |> Expect.all
                        [ openChat "Weekend plans" >> expectView [ Selector.text "Ana added Carla" ]
                        , reload >> openChat "Weekend plans" >> expectView [ Selector.text "Ana added Carla" ]
                        ]
        , Test.test "a search with no matches says so" <|
            \() -> synced |> searchFor "nobody" |> expectView [ Selector.text "Nothing matches “nobody”" ]
        , Test.test "a long chat opens at its latest messages, with the earlier ones a click away" <|
            \() ->
                linked
                    |> phoneSendsHistory history
                    |> openChatWith "120363000000000000@g.us"
                    |> Expect.all
                        [ expectView [ Selector.text "message 520" ]
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "message 419" ] run.test
                        , clickButton "Show earlier messages (420)" >> expectView [ Selector.text "message 419" ]
                        ]
        , Test.test "a web address in a message is a link, without the sentence's full stop" <|
            \() ->
                linked
                    |> contactSends "look: https://elm-lang.org/docs. nice"
                    |> openChat "Ana"
                    |> expectView [ Selector.tag "a", Selector.attribute (Html.Attributes.href "https://elm-lang.org/docs"), Selector.exactText "https://elm-lang.org/docs" ]
        , Test.test "a group's details list its members, us among them" <|
            \() ->
                linked
                    |> fromServer (FakeWhatsApp.memberSends FakeWhatsApp.bobJid "hola grupo")
                    |> openChat "Weekend plans"
                    |> clickButton "Chat details"
                    |> (\run ->
                            ProgramTest.expectView
                                (Query.find [ labelled "Chat details", Selector.tag "aside" ]
                                    >> Query.has [ Selector.text "Members", Selector.text "Bob", Selector.text "You" ]
                                )
                                run.test
                       )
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
                        , \run -> ProgramTest.expectViewHasNot [ Selector.text "Replying to Ana" ] run.test
                        ]
        , Test.test "the quoted message shows above the composer until the reply is cancelled" <|
            \() ->
                linked
                    |> contactSends "lunch?"
                    |> openChat "Ana"
                    |> inMessage "lunch?" (ProgramTest.clickButton "Reply")
                    |> Expect.all
                        [ expectView [ Selector.text "Replying to Ana" ]
                        , clickButton "Cancel" >> .test >> ProgramTest.expectViewHasNot [ Selector.text "Replying to Ana" ]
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
                    |> (\run -> pump { run | test = run.test |> ProgramTest.fillIn "draft" "Message" "see you at 6" |> press "Enter" })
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
                        , expectView [ labelled "Unpin" ]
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

        Main.SelectAttachments types ->
            SimulatedEffect.Ports.send "select" (Json.Encode.list Json.Encode.string types)

        Main.ReadAttachments _ ->
            SimulatedEffect.Cmd.none

        Main.ScrollToEnd _ ->
            SimulatedEffect.Cmd.none

        Main.MeasureTranscript ->
            SimulatedEffect.Cmd.none

        Main.MarkPlace _ ->
            SimulatedEffect.Task.perform (\_ -> Main.Marked (Err (Browser.Dom.NotFound "nothing is laid out here"))) (SimulatedEffect.Task.succeed ())

        Main.RestorePlace _ ->
            SimulatedEffect.Cmd.none

        Main.Focus _ ->
            SimulatedEffect.Cmd.none

        Main.Decide _ ->
            SimulatedEffect.Cmd.none

        Main.Speak { id, request } ->
            SimulatedEffect.Ports.send "speak" (Json.Encode.list identity [ Json.Encode.int id, Ollama.Speech.encode request ])

        Main.Transcribe { key, request } ->
            SimulatedEffect.Ports.send "transcribe" (Json.Encode.list Json.Encode.string [ key, request.model, Base64.fromBytes request.audio ])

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
        , ( "now", Json.Encode.int 1765702800000 ) -- 2025-12-14 09:00 UTC
        , ( "zone", Json.Encode.object [ ( "offset", Json.Encode.int 0 ), ( "eras", Json.Encode.list identity [] ) ] )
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
                    |> ProgramTest.fillIn "search" "Search or start a chat" (String.split "@" jid |> List.head |> Maybe.withDefault "")
                    |> ProgramTest.clickButton "Message +"
        }


say : String -> Run -> Run
say text run =
    pump
        { run
            | test =
                run.test
                    |> ProgramTest.fillIn "draft" "Message" text
                    |> press "Enter"
        }


{-| A key in the composer, on its own.
-}
press : String -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect -> ProgramTest.ProgramTest Main.Model Main.Msg Main.Effect
press key =
    ProgramTest.simulateDomEvent (Query.find [ Selector.id "draft" ]) (keydown { key = key, shift = False, composing = False })


keydown : { key : String, shift : Bool, composing : Bool } -> ( String, Json.Encode.Value )
keydown { key, shift, composing } =
    ( "keydown"
    , Json.Encode.object [ ( "key", Json.Encode.string key ), ( "shiftKey", Json.Encode.bool shift ), ( "isComposing", Json.Encode.bool composing ) ]
    )


follow : String -> String -> Run -> Run
follow label url run =
    pump { run | test = ProgramTest.clickLink label url run.test }


{-| What waits in the composer.
-}
expectDraft : String -> Run -> Expect.Expectation
expectDraft text run =
    ProgramTest.expectView (Query.find [ Selector.id "draft" ] >> Query.has [ Selector.attribute (Html.Attributes.value text) ]) run.test


{-| What the chat list shows.
-}
expectChats : List Selector.Selector -> Run -> Expect.Expectation
expectChats selectors run =
    ProgramTest.expectView (Query.find [ Selector.id "chats" ] >> Query.has selectors) run.test


searchFor : String -> Run -> Run
searchFor text run =
    pump { run | test = ProgramTest.fillIn "search" "Search or start a chat" text run.test }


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
        >> Query.find [ Selector.attribute (Html.Attributes.attribute "data-slot" "message-scroller-item"), Selector.containing [ Selector.text text ] ]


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
