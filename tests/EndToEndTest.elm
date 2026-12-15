module EndToEndTest exposing (suite)

{-| The whole app against `FakeWhatsApp`, with the JavaScript side (IndexedDB,
WebSocket, localStorage) simulated in Elm: every value the app sends out is
answered the way `main.ts` would, until the app goes quiet. HTTP requests go
to the fake's media CDN (bodies travel base64-encoded through
`SimulatedEffect.Http`, which only speaks strings).
-}

import Base64
import Bytes
import Bytes.Encode
import Dict
import Expect
import FakeWhatsApp
import Html.Attributes
import Http
import InteropPorts
import Json.Decode
import Json.Encode
import Main
import ProgramTest
import SimulatedEffect.Cmd
import SimulatedEffect.Http
import SimulatedEffect.Navigation
import SimulatedEffect.Ports
import SimulatedEffect.Task
import Test
import Test.Html.Selector as Selector
import Test.Http
import WhatsApp.BinaryNode as BinaryNode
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
        , Test.test "a server whose certificates don't lead to the root key is refused" <|
            \() ->
                start Dict.empty FakeWhatsApp.new { url = "wss://whatsapp.test/ws/chat", root = untrustedRoot }
                    |> clickButton "Link WhatsApp"
                    |> expectView [ Selector.text "The secure handshake failed." ]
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

        Main.Defer msg ->
            SimulatedEffect.Task.perform identity (SimulatedEffect.Task.succeed msg)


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


contactSendsMedia : { kind : Message.Kind, content : Bytes.Bytes, mimetype : String, caption : Maybe String, name : Maybe String } -> Run -> Run
contactSendsMedia file run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.contactSendsMedia file world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


phoneSendsHistory : List { chat : String, name : String, messages : List { id : String, fromMe : Bool, text : String, timestamp : Int } } -> Run -> Run
phoneSendsHistory conversations run =
    let
        world =
            run.world

        ( server, outputs ) =
            FakeWhatsApp.phoneSendsHistory conversations world.server
    in
    deliver outputs { run | world = { world | server = server } }
        |> pump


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


{-| The `class` and `error` of every ack the server got, but for the
handshake-time ones of other stanzas.
-}
acks : Run -> List ( String, Maybe String )
acks run =
    FakeWhatsApp.received run.world.server
        |> List.filter (\node -> node.tag == "ack" && BinaryNode.attr "class" node == Just "message")
        |> List.map (\node -> ( "message", BinaryNode.attr "error" node ))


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
