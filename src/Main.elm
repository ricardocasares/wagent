module Main exposing (Effect(..), Model, Msg(..), fromJs, fromResponse, init, main, update, view)

import Base64
import Browser
import Browser.Events
import Browser.Navigation as Nav
import Bytes
import Dict
import File
import File.Select
import Html exposing (Html, a, audio, button, code, details, div, form, h1, h2, img, input, label, li, nav, option, p, pre, select, span, summary, text, ul, video)
import Html.Attributes exposing (alt, attribute, checked, class, classList, controls, disabled, download, href, id, placeholder, selected, src, style, type_, value)
import Html.Events exposing (onCheck, onClick, onInput, onSubmit)
import Http
import InteropDefinitions
import InteropPorts
import Json.Decode
import Json.Encode
import Ollama.Chat
import Ollama.Client
import Ollama.Decision
import Ollama.Models
import Ollama.Stream
import Process
import QRCode
import Route
import Scenario
import Svg
import Svg.Attributes
import Task
import Theme
import Time
import Url
import WhatsApp.AppState as AppState
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
import WhatsApp.Jid as Jid
import WhatsApp.Media as Media
import WhatsApp.Message as Message
import WhatsApp.Presence as Presence
import WhatsApp.Sync as Sync



-- MODEL


{-| The app either booted with valid flags, or it didn't. There is no
half-initialised state with placeholder values.
-}
type Model
    = Running App
    | FailedToBoot Json.Decode.Error


type alias App =
    { route : Route.Route
    , scheme : Theme.ColorScheme
    , theme : Theme.Preference
    , error : Maybe Error
    , whatsapp : WhatsApp
    , chat : Maybe String
    , draft : String
    , mode : Mode
    , number : String
    , archived : Bool
    , phone : String
    , name : String
    , edits : Int
    , ollama : OllamaChat
    , decide : Deciding
    }


{-| The decision page: the scenario on show, the model it asks, whether the
request shows, and how each sample fared in the latest pass. `pass` numbers
the passes, so answers to an abandoned one are dropped.
-}
type alias Deciding =
    { scenario : Scenario.Id
    , model : String
    , code : Bool
    , pass : Int
    , outcomes : List Outcome
    }


{-| A sample is asked once the one before it is answered, so each timing is
one request on its own. A pass stops at its first failure.
-}
type Outcome
    = Queued
    | Asking
    | Answered { result : Scenario.Result, ms : Int }
    | Unanswered Ollama.Client.Error


{-| The Ollama page: a chat with a model on the local server. `sent` counts
the prompts sent, to give each reply's stream its own id.
-}
type alias OllamaChat =
    { models : OllamaModels
    , history : List Ollama.Chat.Message
    , prompt : String
    , images : List Bytes.Bytes
    , think : Bool
    , sent : Int
    , turn : Turn
    }


{-| The server's chat models, listed when the page first opens.
-}
type OllamaModels
    = NotListed
    | Listing
    | Listed { all : List Ollama.Models.Model, selected : Ollama.Models.Model }
    | NoModels
    | Unreachable Ollama.Client.Error


{-| The reply in progress: asked for (until TS hands over the stream's
`AbortController`), then arriving. Events for any other stream id are from
streams this page already finished with.
-}
type Turn
    = Idle
    | Starting String
    | Arriving { id : String, controller : Json.Decode.Value, partial : Ollama.Chat.Answer }


{-| What sending the draft does: a new message, a reply to the message with
that id, or new text for our message with that id.
-}
type Mode
    = Writing
    | Replying String
    | Editing String


{-| The WhatsApp client and the JS resources it runs on: the IndexedDB
database it persists to and the `WebSocket` it talks over. Both are the JS
instances themselves, kept opaque and handed back to TypeScript.
-}
type WhatsApp
    = OpeningDatabase Client.Server Bytes.Bytes
    | ReadingDatabase Client.Server Bytes.Bytes Json.Decode.Value
    | Ready { db : Json.Decode.Value, client : Client.Client, socket : Socket }
    | Unavailable String


{-| A client can only send while its socket is open.
-}
type Socket
    = NoSocket
    | Connecting
    | Connected Json.Decode.Value


{-| Something TypeScript reported (or sent) that the user should know about.
-}
type Error
    = ReadFailed { key : String, reason : String }
    | WriteFailed { key : String, reason : String }
    | BadMessage Json.Decode.Error
    | SocketFailed String
    | DatabaseFailed String
    | OllamaFailed Ollama.Client.Error


{-| The real navigation key stays out of the model, so `init` and `update` can
run in elm-program-test, which has no key to give.
-}
main : Program Json.Decode.Value ( Nav.Key, Model ) Msg
main =
    Browser.application
        { init = \flags url key -> init Client.whatsApp flags url () |> Tuple.mapBoth (Tuple.pair key) (perform key)
        , update = \msg ( key, model ) -> update msg model |> Tuple.mapBoth (Tuple.pair key) (perform key)
        , view = Tuple.second >> view
        , subscriptions = Tuple.second >> subscriptions
        , onUrlRequest = ClickedLink
        , onUrlChange = UrlChanged
        }



-- EFFECTS


{-| Everything `update` asks the outside world to do, as data, so tests can
inspect and simulate it.
-}
type Effect
    = NoEffect
    | Batch (List Effect)
    | SendToJs InteropDefinitions.FromElm
    | PushUrl String
    | Load String
    | Fetch Client.Request
    | SelectFile
    | ReadFile File.File
    | Delay Float Msg -- `Delay 0` lets the browser render before `msg`
    | ListOllamaModels
    | SelectImages
    | ReadImages (List File.File)
    | Decide { pass : Int, index : Int, request : Ollama.Decision.Request Scenario.Result }


perform : Nav.Key -> Effect -> Cmd Msg
perform key effect =
    case effect of
        NoEffect ->
            Cmd.none

        Batch effects ->
            -- Elm's runtime hands a batch's port commands to the port in
            -- reverse (it conses them while walking the batch), so reverse
            -- here to deliver them in the order `update` lists them.
            Cmd.batch (List.map (perform key) (List.reverse effects))

        SendToJs message ->
            InteropPorts.fromElm message

        PushUrl url ->
            Nav.pushUrl key url

        Load url ->
            Nav.load url

        Fetch request ->
            Http.request
                { method = request.method
                , headers = []
                , url = request.url
                , body =
                    if request.method == "GET" then
                        Http.emptyBody

                    else
                        Http.bytesBody "application/octet-stream" request.body
                , expect = Http.expectBytesResponse (Fetched request.transfer) fromResponse
                , timeout = Nothing
                , tracker = Nothing
                }

        SelectFile ->
            File.Select.file [] PickedFile

        ReadFile file ->
            File.toBytes file |> Task.perform (\content -> LoadedFile { name = File.name file, mimetype = File.mime file, content = content })

        Delay ms msg ->
            Task.perform (\_ -> msg) (Process.sleep ms)

        ListOllamaModels ->
            Ollama.Models.list ollamaServer GotOllamaModels

        SelectImages ->
            File.Select.files [ "image/*" ] PickedImages

        ReadImages files ->
            Task.sequence (List.map File.toBytes files) |> Task.perform LoadedImages

        Decide { pass, index, request } ->
            -- A task rather than `Decision.send`, to time the request.
            Time.now
                |> Task.andThen
                    (\start ->
                        Http.task
                            { method = "POST"
                            , headers = List.map (\( name, header ) -> Http.header name header) (Ollama.Client.headers ollamaServer)
                            , url = ollamaServer.url ++ "/v1/systemone"
                            , body = Http.jsonBody (Ollama.Decision.encode request)
                            , resolver = Http.stringResolver (Ollama.Client.fromResponse (Ollama.Decision.decoder request.questions))
                            , timeout = Nothing
                            }
                            |> Task.andThen
                                (\response ->
                                    Time.now |> Task.map (\end -> { response = response, ms = Time.posixToMillis end - Time.posixToMillis start })
                                )
                    )
                |> Task.attempt (Decided pass index)


{-| A CDN response as the client takes it: the body of a 2xx, else why not.
-}
fromResponse : Http.Response Bytes.Bytes -> Result String Bytes.Bytes
fromResponse response =
    case response of
        Http.GoodStatus_ _ body ->
            Ok body

        Http.BadStatus_ metadata _ ->
            Err ("HTTP " ++ String.fromInt metadata.statusCode)

        Http.BadUrl_ url ->
            Err ("bad URL " ++ url)

        Http.Timeout_ ->
            Err "timed out"

        Http.NetworkError_ ->
            Err "network error"


{-| What arrives on the `interopToElm` port.
-}
fromJs : Json.Decode.Value -> Msg
fromJs value =
    case InteropPorts.decode value of
        Ok message ->
            GotToElm message

        Err error ->
            GotBadMessage error


{-| `server` is where WhatsApp lives: `Client.whatsApp`, or a fake in tests.
-}
init : Client.Server -> Json.Decode.Value -> Url.Url -> () -> ( Model, Effect )
init server flagsJson url () =
    case InteropPorts.decodeFlags flagsJson of
        Ok flags ->
            let
                ( app, listing ) =
                    entered (initApp server flags url)
            in
            ( Running app
            , Batch
                [ SendToJs (InteropDefinitions.ReadLocalStorage themeStorageKey)
                , SendToJs (InteropDefinitions.OpenDatabase { name = "ollapp.whatsapp" })
                , listing
                ]
            )

        Err error ->
            ( FailedToBoot error, NoEffect )


themeStorageKey : String
themeStorageKey =
    "ollapp.theme"


initApp : Client.Server -> InteropDefinitions.Flags -> Url.Url -> App
initApp server flags url =
    { route = Route.fromUrl url
    , scheme = flags.scheme
    , theme = Theme.System
    , error = Nothing
    , whatsapp = OpeningDatabase server flags.seed
    , chat = Nothing
    , draft = ""
    , mode = Writing
    , number = ""
    , archived = False
    , phone = ""
    , name = ""
    , edits = 0
    , ollama =
        { models = NotListed
        , history = []
        , prompt = ""
        , images = []
        , think = True
        , sent = 0
        , turn = Idle
        }
    , decide =
        { scenario = Scenario.Inbox
        , model = "clef"
        , code = False
        , pass = 0
        , outcomes = List.map (\_ -> Queued) (Scenario.get Scenario.Inbox).samples
        }
    }



-- UPDATE


type Msg
    = ClickedLink Browser.UrlRequest
    | UrlChanged Url.Url
    | GotToElm InteropDefinitions.ToElm
    | GotBadMessage Json.Decode.Error
    | PickedTheme Theme.Preference
    | DismissedError
    | ClickedLinkWhatsApp
    | TimerElapsed Client.Timer
    | SelectedChat String
    | ChangedDraft String
    | SentDraft
    | ChangedNumber String
    | StartedChat
    | ClickedReply String
    | ClickedReaction String String
    | ClickedEdit String
    | ClickedDelete String
    | ClickedCancel
    | Fetched Client.Transfer (Result String Bytes.Bytes)
    | Resumed
    | ClickedAttach
    | PickedFile File.File
    | LoadedFile { name : String, mimetype : String, content : Bytes.Bytes }
    | ClickedDownload Chat.Entry
    | ToggledArchived
    | ModifiedChat String AppState.Modification
    | ChangedPhone String
    | RequestedCode
    | ChangedName String
    | SavedName
    | StoppedTyping Int
    | VisibilityChanged Browser.Events.Visibility
    | GotOllamaModels (Result Ollama.Client.Error (List Ollama.Models.Model))
    | ClickedRetryModels
    | PickedModel String
    | ToggledThink Bool
    | ChangedPrompt String
    | ClickedAttachImages
    | PickedImages File.File (List File.File)
    | LoadedImages (List Bytes.Bytes)
    | ClickedRemoveImage Int
    | SentPrompt
    | ClickedStop
    | ClickedNewChat
    | PickedScenario Scenario.Id
    | PickedDecisionModel String
    | ClickedRunAgain
    | ToggledCode
    | Decided Int Int (Result Ollama.Client.Error { response : Ollama.Decision.Response Scenario.Result, ms : Int })


update : Msg -> Model -> ( Model, Effect )
update msg model =
    case model of
        Running app ->
            updateApp msg app
                |> Tuple.mapFirst Running

        FailedToBoot _ ->
            ( model, NoEffect )


updateApp : Msg -> App -> ( App, Effect )
updateApp msg app =
    case msg of
        ClickedLink (Browser.Internal url) ->
            ( app, PushUrl (Url.toString url) )

        ClickedLink (Browser.External href) ->
            ( app, Load href )

        UrlChanged url ->
            entered { app | route = Route.fromUrl url }

        PickedScenario id ->
            let
                deciding =
                    app.decide
            in
            if id == deciding.scenario then
                ( app, NoEffect )

            else
                decideAll { app | decide = { deciding | scenario = id, code = False } }

        PickedDecisionModel model ->
            let
                deciding =
                    app.decide
            in
            decideAll { app | decide = { deciding | model = model } }

        ClickedRunAgain ->
            decideAll app

        ToggledCode ->
            let
                deciding =
                    app.decide
            in
            ( { app | decide = { deciding | code = not deciding.code } }, NoEffect )

        Decided pass index result ->
            let
                deciding =
                    app.decide

                answered outcome =
                    { app
                        | decide =
                            { deciding
                                | outcomes =
                                    List.indexedMap
                                        (\at old ->
                                            if at == index then
                                                outcome

                                            else
                                                old
                                        )
                                        deciding.outcomes
                            }
                    }
            in
            if pass /= deciding.pass then
                ( app, NoEffect )

            else
                case result of
                    Ok { response, ms } ->
                        decideSample (index + 1) (answered (Answered { result = response.answers, ms = ms }))

                    Err error ->
                        ( answered (Unanswered error), NoEffect )

        GotToElm (InteropDefinitions.OllamaEvent event) ->
            ( streamed event app, NoEffect )

        GotOllamaModels result ->
            let
                chat =
                    app.ollama

                models =
                    case result of
                        Ok all ->
                            -- Servers that don't report capabilities list none.
                            case List.filter (\model -> List.isEmpty model.capabilities || List.member Ollama.Models.Completion model.capabilities) all of
                                first :: rest ->
                                    Listed { all = first :: rest, selected = first }

                                [] ->
                                    NoModels

                        Err error ->
                            Unreachable error
            in
            ( { app | ollama = { chat | models = models } }, NoEffect )

        ClickedRetryModels ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | models = Listing } }, ListOllamaModels )

        PickedModel name ->
            let
                chat =
                    app.ollama
            in
            case chat.models of
                Listed listed ->
                    case List.filter (\model -> model.name == name) listed.all of
                        model :: _ ->
                            ( { app | ollama = { chat | models = Listed { listed | selected = model } } }, NoEffect )

                        [] ->
                            ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        ToggledThink think ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | think = think } }, NoEffect )

        ChangedPrompt prompt ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | prompt = prompt } }, NoEffect )

        ClickedAttachImages ->
            ( app, SelectImages )

        PickedImages file files ->
            ( app, ReadImages (file :: files) )

        LoadedImages images ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | images = chat.images ++ images } }, NoEffect )

        ClickedRemoveImage index ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | images = List.take index chat.images ++ List.drop (index + 1) chat.images } }, NoEffect )

        SentPrompt ->
            let
                chat =
                    app.ollama
            in
            case ( chat.models, chat.turn ) of
                ( Listed { selected }, Idle ) ->
                    if String.isEmpty (String.trim chat.prompt) then
                        ( app, NoEffect )

                    else
                        let
                            history =
                                chat.history
                                    ++ [ Ollama.Chat.User
                                            { content = chat.prompt
                                            , images =
                                                if List.member Ollama.Models.Vision selected.capabilities then
                                                    chat.images

                                                else
                                                    []
                                            }
                                       ]

                            id =
                                String.fromInt (chat.sent + 1)

                            request =
                                Ollama.Chat.request selected.name history
                        in
                        ( { app | ollama = { chat | history = history, prompt = "", images = [], sent = chat.sent + 1, turn = Starting id } }
                        , Ollama.Chat.stream (InteropDefinitions.StreamOllama >> SendToJs)
                            ollamaServer
                            id
                            { request
                                | think =
                                    if List.member Ollama.Models.Thinking selected.capabilities then
                                        Just
                                            (if chat.think then
                                                Ollama.Chat.On

                                             else
                                                Ollama.Chat.Off
                                            )

                                    else
                                        Nothing
                            }
                        )

                _ ->
                    ( app, NoEffect )

        ClickedStop ->
            case app.ollama.turn of
                Arriving { id, controller } ->
                    ( app, Ollama.Stream.abort (InteropDefinitions.StreamOllama >> SendToJs) { id = id, controller = controller } )

                _ ->
                    ( app, NoEffect )

        ClickedNewChat ->
            let
                chat =
                    app.ollama
            in
            case chat.turn of
                Idle ->
                    ( { app | ollama = { chat | history = [], prompt = "", images = [] } }, NoEffect )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.LocalStorageReadOk { key, value }) ->
            if key == themeStorageKey then
                ( { app
                    | theme =
                        value
                            |> Maybe.andThen Theme.fromString
                            |> Maybe.withDefault app.theme
                  }
                , NoEffect
                )

            else
                ( app, NoEffect )

        GotToElm (InteropDefinitions.LocalStorageReadErr { key, error }) ->
            ( { app | error = Just (ReadFailed { key = key, reason = error }) }, NoEffect )

        GotToElm (InteropDefinitions.LocalStorageWriteOk _) ->
            ( app, NoEffect )

        GotToElm (InteropDefinitions.LocalStorageWriteErr { key, error }) ->
            ( { app | error = Just (WriteFailed { key = key, reason = error }) }, NoEffect )

        GotToElm (InteropDefinitions.DatabaseOpenOk { db }) ->
            case app.whatsapp of
                OpeningDatabase server seed ->
                    ( { app | whatsapp = ReadingDatabase server seed db }, SendToJs (InteropDefinitions.ReadDatabase db) )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.DatabaseOpenErr { error }) ->
            ( { app | whatsapp = Unavailable error }, NoEffect )

        GotToElm (InteropDefinitions.DatabaseReadOk { entries }) ->
            case app.whatsapp of
                ReadingDatabase server seed db ->
                    case Client.load server seed (Dict.fromList (List.map (\e -> ( e.key, e.value )) entries)) of
                        Ok ( client, outs ) ->
                            run outs { db = db, client = client, socket = NoSocket } app

                        Err reason ->
                            ( { app | whatsapp = Unavailable reason }, NoEffect )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.DatabaseReadErr { error }) ->
            ( { app | whatsapp = Unavailable error }, NoEffect )

        GotToElm InteropDefinitions.DatabaseWriteOk ->
            ( app, NoEffect )

        GotToElm (InteropDefinitions.DatabaseWriteErr { error }) ->
            ( { app | error = Just (DatabaseFailed error) }, NoEffect )

        GotToElm (InteropDefinitions.SocketOpenOk { socket }) ->
            case app.whatsapp of
                Ready ready ->
                    case ready.socket of
                        Connecting ->
                            step Client.opened { ready | socket = Connected socket } app

                        _ ->
                            ( app, SendToJs (InteropDefinitions.CloseSocket socket) )

                _ ->
                    ( app, SendToJs (InteropDefinitions.CloseSocket socket) )

        GotToElm (InteropDefinitions.SocketOpenErr { error }) ->
            ( { app | error = Just (SocketFailed error) }, NoEffect )

        GotToElm InteropDefinitions.SocketSendOk ->
            ( app, NoEffect )

        GotToElm (InteropDefinitions.SocketSendErr { error }) ->
            ( { app | error = Just (SocketFailed error) }, NoEffect )

        GotToElm InteropDefinitions.SocketCloseOk ->
            ( app, NoEffect )

        GotToElm (InteropDefinitions.SocketCloseErr { error }) ->
            ( { app | error = Just (SocketFailed error) }, NoEffect )

        GotToElm (InteropDefinitions.SocketMessage data) ->
            case app.whatsapp of
                Ready ready ->
                    -- What arrives in the open chat is read straight away.
                    step (Client.received data >> readOpen app.chat) ready app

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.SocketClosed reason) ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.closed reason) { ready | socket = NoSocket } app

                _ ->
                    ( app, NoEffect )

        ClickedLinkWhatsApp ->
            case app.whatsapp of
                Ready ready ->
                    step Client.link ready app

                _ ->
                    ( app, NoEffect )

        SelectedChat jid ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.pause >> andThen (Client.read jid) >> andThen (Client.subscribe jid)) ready ({ app | chat = Just jid } |> compose)

                _ ->
                    ( { app | chat = Just jid } |> compose, NoEffect )

        ChangedDraft draft ->
            case ( app.whatsapp, app.chat, String.trim draft ) of
                ( Ready ready, Just chat, typed ) ->
                    if typed == "" then
                        step Client.pause ready { app | draft = draft }

                    else
                        -- "typing…" until 5 s pass without a keystroke
                        step (Client.compose chat) ready { app | draft = draft, edits = app.edits + 1 }
                            |> Tuple.mapSecond (\effect -> Batch [ effect, Delay 5000 (StoppedTyping (app.edits + 1)) ])

                _ ->
                    ( { app | draft = draft }, NoEffect )

        StoppedTyping edits ->
            case app.whatsapp of
                Ready ready ->
                    if edits == app.edits then
                        step Client.pause ready app

                    else
                        ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        ChangedPhone phone ->
            ( { app | phone = phone }, NoEffect )

        RequestedCode ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.linkWithCode app.phone) ready app

                _ ->
                    ( app, NoEffect )

        ChangedName name ->
            ( { app | name = name }, NoEffect )

        SavedName ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.setName app.name) ready { app | name = "" }

                _ ->
                    ( app, NoEffect )

        VisibilityChanged visibility ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.setVisible (visibility == Browser.Events.Visible)) ready app

                _ ->
                    ( app, NoEffect )

        SentDraft ->
            case ( app.whatsapp, app.chat, String.trim app.draft ) of
                ( Ready ready, Just chat, draft ) ->
                    if draft == "" then
                        ( app, NoEffect )

                    else
                        step
                            ((case app.mode of
                                Writing ->
                                    Client.sendText { chat = chat, text = draft }

                                Replying id ->
                                    Client.sendReply { chat = chat, id = id, text = draft }

                                Editing id ->
                                    Client.edit { chat = chat, id = id, text = draft }
                             )
                                >> andThen Client.pause
                            )
                            ready
                            { app | draft = "", mode = Writing }

                _ ->
                    ( app, NoEffect )

        ClickedReply id ->
            ( { app | mode = Replying id }, NoEffect )

        ClickedReaction id emoji ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just chat ) ->
                    step (Client.react { chat = chat, id = id, emoji = emoji }) ready app

                _ ->
                    ( app, NoEffect )

        ClickedEdit id ->
            case ( app.whatsapp, app.chat ) of
                ( Ready { client }, Just chat ) ->
                    case Chat.messages chat (Client.chats client) |> List.filter (\e -> e.id == id) of
                        entry :: _ ->
                            ( { app | mode = Editing id, draft = entry.text }, NoEffect )

                        [] ->
                            ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        ClickedDelete id ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just chat ) ->
                    step (Client.revoke { chat = chat, id = id })
                        ready
                        (if app.mode == Replying id || app.mode == Editing id then
                            compose app

                         else
                            app
                        )

                _ ->
                    ( app, NoEffect )

        ClickedCancel ->
            ( compose app, NoEffect )

        ChangedNumber number ->
            ( { app | number = number }, NoEffect )

        StartedChat ->
            case String.filter Char.isDigit app.number of
                "" ->
                    ( app, NoEffect )

                digits ->
                    let
                        jid =
                            digits ++ "@s.whatsapp.net"

                        opened =
                            { app | chat = Just jid, number = "" } |> compose
                    in
                    case app.whatsapp of
                        Ready ready ->
                            step (Client.pause >> andThen (Client.subscribe jid)) ready opened

                        _ ->
                            ( opened, NoEffect )

        Fetched transfer result ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.fetched transfer result) ready app

                _ ->
                    ( app, NoEffect )

        Resumed ->
            case app.whatsapp of
                Ready ready ->
                    step Client.resume ready app

                _ ->
                    ( app, NoEffect )

        ClickedAttach ->
            ( app, SelectFile )

        PickedFile file ->
            ( app, ReadFile file )

        LoadedFile file ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just chat ) ->
                    step (Client.sendMedia { chat = chat, name = file.name, mimetype = file.mimetype, content = file.content }) ready app

                _ ->
                    ( app, NoEffect )

        ClickedDownload entry ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.download entry) ready app

                _ ->
                    ( app, NoEffect )

        ToggledArchived ->
            ( { app | archived = not app.archived }, NoEffect )

        ModifiedChat jid modification ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.modify jid modification) ready app

                _ ->
                    ( app, NoEffect )

        TimerElapsed which ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.elapsed which) ready app

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.SystemColorSchemeChanged scheme) ->
            ( { app | scheme = scheme }, NoEffect )

        GotBadMessage error ->
            ( { app | error = Just (BadMessage error) }, NoEffect )

        DismissedError ->
            ( { app | error = Nothing }, NoEffect )

        PickedTheme preference ->
            ( { app | theme = preference }
            , SendToJs
                (InteropDefinitions.WriteLocalStorage
                    { key = themeStorageKey
                    , value = Theme.toString preference
                    }
                )
            )


{-| The page's own origin: Vite proxies `/api/tags` and `/api/chat` to the
local Ollama (vite.config.ts), so the page also works through a tunnel.
-}
ollamaServer : Ollama.Client.Config
ollamaServer =
    { url = "", key = Nothing }


{-| Opening the Ollama page lists the server's models, and the decision page
runs its scenario, the first time.
-}
entered : App -> ( App, Effect )
entered app =
    let
        chat =
            app.ollama
    in
    case ( app.route, chat.models ) of
        ( Route.Ollama, NotListed ) ->
            ( { app | ollama = { chat | models = Listing } }, ListOllamaModels )

        ( Route.Decide, _ ) ->
            if app.decide.pass == 0 then
                decideAll app

            else
                ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| Start a new pass over the scenario, from its first sample.
-}
decideAll : App -> ( App, Effect )
decideAll app =
    let
        deciding =
            app.decide
    in
    decideSample 0
        { app
            | decide =
                { deciding
                    | pass = deciding.pass + 1
                    , outcomes = List.map (\_ -> Queued) (Scenario.get deciding.scenario).samples
                }
        }


decideSample : Int -> App -> ( App, Effect )
decideSample index app =
    let
        deciding =
            app.decide

        scenario =
            Scenario.get deciding.scenario
    in
    case List.drop index scenario.samples of
        sample :: _ ->
            ( { app
                | decide =
                    { deciding
                        | outcomes =
                            List.indexedMap
                                (\at old ->
                                    if at == index then
                                        Asking

                                    else
                                        old
                                )
                                deciding.outcomes
                    }
              }
            , Decide { pass = deciding.pass, index = index, request = decisionRequest deciding.model scenario sample }
            )

        [] ->
            ( app, NoEffect )


decisionRequest : String -> Scenario.Scenario -> Scenario.Sample -> Ollama.Decision.Request Scenario.Result
decisionRequest model scenario sample =
    { model = model
    , state = Scenario.state sample
    , questions = scenario.questions
    , images = []
    , keepAlive = Nothing
    }


{-| Fold an event of the reply's stream in. A finished reply joins the
history; so does what arrived of a stopped or failed one.
-}
streamed : Ollama.Stream.Event -> App -> App
streamed event app =
    let
        chat =
            app.ollama

        finish answer error =
            { app
                | ollama =
                    { chat
                        | history =
                            if String.isEmpty answer.content && String.isEmpty answer.thinking then
                                chat.history

                            else
                                chat.history ++ [ Ollama.Chat.Assistant answer ]
                        , turn = Idle
                    }
                , error =
                    case error of
                        Just failure ->
                            Just (OllamaFailed failure)

                        Nothing ->
                            app.error
            }

        progressed replying progress =
            case progress of
                Ollama.Chat.Streaming partial ->
                    { app | ollama = { chat | turn = Arriving { replying | partial = partial } } }

                Ollama.Chat.Finished reply ->
                    finish reply.message Nothing

                Ollama.Chat.Failed failed ->
                    finish failed.partial (Just failed.error)
    in
    case ( event, chat.turn ) of
        ( Ollama.Stream.Started { id, controller }, Starting current ) ->
            if id == current then
                { app | ollama = { chat | turn = Arriving { id = id, controller = controller, partial = nothing } } }

            else
                app

        ( Ollama.Stream.Line { id, line }, Arriving replying ) ->
            if id == replying.id then
                progressed replying (Ollama.Chat.step line (Ollama.Chat.Streaming replying.partial))

            else
                app

        ( Ollama.Stream.Ended { id }, Arriving replying ) ->
            if id == replying.id then
                progressed replying (Ollama.Chat.end (Ollama.Chat.Streaming replying.partial))

            else
                app

        ( Ollama.Stream.Aborted { id }, Arriving replying ) ->
            if id == replying.id then
                finish replying.partial Nothing

            else
                app

        ( Ollama.Stream.Failed { id, error }, Starting current ) ->
            if id == current then
                finish nothing (Just error)

            else
                app

        ( Ollama.Stream.Failed { id, error }, Arriving replying ) ->
            if id == replying.id then
                finish replying.partial (Just error)

            else
                app

        _ ->
            app


nothing : Ollama.Chat.Answer
nothing =
    { content = "", thinking = "", calls = [] }


{-| Back to writing a new message; the text of an abandoned edit goes too.
-}
compose : App -> App
compose app =
    case app.mode of
        Editing _ ->
            { app | mode = Writing, draft = "" }

        _ ->
            { app | mode = Writing }


{-| Feeds an input to the client and carries out what it asks for.
-}
step : (Client.Client -> ( Client.Client, List Client.Out )) -> { db : Json.Decode.Value, client : Client.Client, socket : Socket } -> App -> ( App, Effect )
step input ready app =
    let
        ( client, outs ) =
            input ready.client
    in
    run outs { ready | client = client } app


{-| Then reads the chat the user has open, if any.
-}
readOpen : Maybe String -> ( Client.Client, List Client.Out ) -> ( Client.Client, List Client.Out )
readOpen chat ( client, outs ) =
    case chat of
        Just jid ->
            Client.read jid client |> Tuple.mapSecond ((++) outs)

        Nothing ->
            ( client, outs )


andThen : (Client.Client -> ( Client.Client, List Client.Out )) -> ( Client.Client, List Client.Out ) -> ( Client.Client, List Client.Out )
andThen input ( client, outs ) =
    input client |> Tuple.mapSecond ((++) outs)


{-| Socket commands go to the socket the client currently has (a send with no
open socket is dropped: the client only sends once it is open), writes go to
the database. Frames sent in a row travel as one `SendSocket`, and all writes
as one `WriteDatabase`, so their order can't change on the way to TypeScript.
-}
run : List Client.Out -> { db : Json.Decode.Value, client : Client.Client, socket : Socket } -> App -> ( App, Effect )
run outs ready app =
    let
        carryOut out ( r, messages, entries ) =
            case ( out, r.socket ) of
                ( Client.Open url, Connected socket ) ->
                    ( { r | socket = Connecting }
                    , InteropDefinitions.OpenSocket { url = url } :: InteropDefinitions.CloseSocket socket :: messages
                    , entries
                    )

                ( Client.Open url, _ ) ->
                    ( { r | socket = Connecting }, InteropDefinitions.OpenSocket { url = url } :: messages, entries )

                ( Client.Send frame, Connected socket ) ->
                    case messages of
                        (InteropDefinitions.SendSocket send) :: rest ->
                            ( r, InteropDefinitions.SendSocket { send | frames = send.frames ++ [ frame ] } :: rest, entries )

                        _ ->
                            ( r, InteropDefinitions.SendSocket { socket = socket, frames = [ frame ] } :: messages, entries )

                ( Client.Send _, _ ) ->
                    ( r, messages, entries )

                ( Client.Close, Connected socket ) ->
                    ( { r | socket = NoSocket }, InteropDefinitions.CloseSocket socket :: messages, entries )

                ( Client.Close, _ ) ->
                    ( { r | socket = NoSocket }, messages, entries )

                ( Client.Save more, _ ) ->
                    ( r, messages, entries ++ List.map (\( key, value ) -> { key = key, value = value }) more )

                ( Client.Fetch _, _ ) ->
                    ( r, messages, entries )

                ( Client.Later, _ ) ->
                    ( r, messages, entries )

        ( final, sent, written ) =
            List.foldl carryOut ( ready, [], [] ) outs

        write =
            if List.isEmpty written then
                []

            else
                [ InteropDefinitions.WriteDatabase { db = final.db, entries = written } ]

        others =
            List.filterMap
                (\out ->
                    case out of
                        Client.Fetch request ->
                            Just (Fetch request)

                        Client.Later ->
                            Just (Delay 0 Resumed)

                        _ ->
                            Nothing
                )
                outs
    in
    ( { app | whatsapp = Ready final }, Batch (List.map SendToJs (List.reverse sent ++ write) ++ others) )


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Running app ->
            Sub.batch
                [ InteropPorts.toElm fromJs
                , Browser.Events.onVisibilityChange VisibilityChanged
                , case app.whatsapp of
                    Ready { client } ->
                        -- Only the timer the client needs, so messages only
                        -- happen when something is due.
                        case Client.timer client of
                            Just { every, timer } ->
                                Time.every every (\_ -> TimerElapsed timer)

                            Nothing ->
                                Sub.none

                    _ ->
                        Sub.none
                ]

        FailedToBoot _ ->
            Sub.none



-- VIEW


view : Model -> Browser.Document Msg
view model =
    case model of
        Running app ->
            { title = "ollapp"
            , body = [ viewApp app ]
            }

        FailedToBoot error ->
            { title = "ollapp – failed to start"
            , body = [ viewBootError error ]
            }


viewApp : App -> Html Msg
viewApp app =
    div
        [ classList [ ( "dark", Theme.resolve app.scheme app.theme == Theme.Dark ) ] ]
        [ div [ class "min-h-screen bg-canvas text-stone-950 antialiased dark:bg-stone-950 dark:text-stone-100" ]
            [ div [ class "mx-auto grid w-[min(84rem,calc(100vw-3rem))] content-start gap-8 py-8" ]
                [ viewNav app.route app.theme
                , viewPage app
                ]
            ]
        , app.error
            |> Maybe.map viewError
            |> Maybe.withDefault (text "")
        ]


viewError : Error -> Html Msg
viewError error =
    let
        ( summary, details ) =
            case error of
                ReadFailed { key, reason } ->
                    ( "Couldn't read \"" ++ key ++ "\" from local storage.", reason )

                WriteFailed { key, reason } ->
                    ( "Couldn't save \"" ++ key ++ "\" to local storage. It will reset on reload.", reason )

                BadMessage decodeError ->
                    ( "Received an unexpected message from the page.", Json.Decode.errorToString decodeError )

                SocketFailed reason ->
                    ( "The WhatsApp connection failed.", reason )

                DatabaseFailed reason ->
                    ( "Couldn't save WhatsApp data. It may be lost on reload.", reason )

                OllamaFailed failure ->
                    ( "Ollama couldn't answer.", ollamaError failure )
    in
    div
        [ attribute "role" "alert"
        , class "fixed inset-x-4 bottom-4 mx-auto flex max-w-lg items-start gap-4 rounded-[1.5rem] bg-stone-950 p-5 text-white shadow-xl dark:ring-1 dark:ring-stone-700"
        ]
        [ span [ class "mt-1.5 h-2.5 w-2.5 shrink-0 rounded-full bg-blush-deep" ] []
        , div [ class "grid flex-1 gap-1" ]
            [ p [ class "font-medium" ] [ text summary ]
            , p [ class "break-words text-sm text-stone-400" ] [ text details ]
            ]
        , button
            [ onClick DismissedError
            , class "rounded-full bg-white/10 px-3 py-1 text-sm hover:bg-white/20"
            ]
            [ text "Dismiss" ]
        ]


viewNav : Route.Route -> Theme.Preference -> Html Msg
viewNav current theme =
    let
        link route label =
            a
                [ Route.href route
                , attribute "aria-current"
                    (if route == current then
                        "page"

                     else
                        "false"
                    )
                , class "rounded-full px-4 py-1.5 text-stone-600 hover:bg-panel aria-[current=page]:bg-stone-950 aria-[current=page]:text-white dark:text-stone-300 dark:hover:bg-stone-800 dark:aria-[current=page]:bg-chartreuse dark:aria-[current=page]:text-stone-950"
                ]
                [ text label ]
    in
    nav [ class "flex flex-wrap items-center justify-between gap-4" ]
        [ div [ class "flex items-center gap-3" ]
            [ span [ class "rounded-full bg-chartreuse px-3 py-1 text-sm font-medium text-stone-950" ] [ text "ollapp" ]
            , div [ class "flex gap-1 rounded-full bg-white p-1.5 text-sm shadow-sm dark:bg-stone-900" ]
                [ link Route.Home "Home"
                , link Route.Ollama "Ollama"
                , link Route.Decide "Decide"
                , link Route.About "About"
                ]
            ]
        , viewThemePicker theme
        ]


viewThemePicker : Theme.Preference -> Html Msg
viewThemePicker current =
    div [ class "flex gap-1 rounded-full bg-white p-1.5 text-sm shadow-sm dark:bg-stone-900" ]
        (List.map (viewThemeOption current) Theme.all)


viewThemeOption : Theme.Preference -> Theme.Preference -> Html Msg
viewThemeOption current preference =
    button
        [ onClick (PickedTheme preference)
        , attribute "aria-pressed"
            (if preference == current then
                "true"

             else
                "false"
            )
        , class "rounded-full px-4 py-1.5 text-stone-600 hover:bg-panel aria-pressed:bg-chartreuse aria-pressed:text-stone-950 dark:text-stone-300 dark:hover:bg-stone-800 dark:aria-pressed:text-stone-950"
        ]
        [ text (Theme.toString preference) ]


viewPage : App -> Html Msg
viewPage app =
    case app.route of
        Route.Home ->
            div [ class "grid gap-6" ]
                [ viewHeading "WhatsApp" "Your chats, through a WhatsApp Web client written in Elm."
                , viewWhatsApp app
                ]

        Route.About ->
            div [ class "grid max-w-2xl gap-3 rounded-[1.75rem] bg-white p-8 dark:bg-stone-900" ]
                [ span [ class "justify-self-start rounded-full bg-mint px-3 py-1 text-sm font-medium text-stone-950" ] [ text "About" ]
                , h1 [ class "text-3xl font-medium tracking-tight" ] [ text "ollapp" ]
                , p [ class "text-lg text-stone-600 dark:text-stone-400" ] [ text "Elm + Vite + elm-ts-interop + Tailwind, run with Bun." ]
                ]

        Route.Ollama ->
            viewOllama app.ollama

        Route.Decide ->
            viewDecide app.decide

        Route.NotFound ->
            div [ class "grid max-w-2xl gap-3 rounded-[1.75rem] bg-white p-8 dark:bg-stone-900" ]
                [ span [ class "justify-self-start rounded-full bg-blush px-3 py-1 text-sm font-medium text-stone-950" ] [ text "404" ]
                , h1 [ class "text-3xl font-medium tracking-tight" ] [ text "Page not found" ]
                , a [ Route.href Route.Home, class "justify-self-start rounded-full bg-chartreuse px-5 py-2 font-medium text-stone-950 hover:bg-chartreuse-deep" ] [ text "Back home" ]
                ]


{-| A page's title and what it is for.
-}
viewHeading : String -> String -> Html Msg
viewHeading title subtitle =
    div []
        [ h1 [ class "text-2xl font-medium tracking-tight" ] [ text title ]
        , p [ class "text-stone-500 dark:text-stone-400" ] [ text subtitle ]
        ]


viewOllama : OllamaChat -> Html Msg
viewOllama chat =
    div [ class "mx-auto grid w-full max-w-3xl gap-6" ]
        [ viewHeading "Chat" "Talk to a model on your local Ollama, with thinking and images."
        , case chat.models of
            NotListed ->
                text ""

            Listing ->
                p [ class "animate-pulse rounded-[1.75rem] bg-white p-8 text-stone-500 dark:bg-stone-900" ] [ text "Loading models…" ]

            Unreachable error ->
                div [ class "grid justify-items-start gap-4 rounded-[1.75rem] bg-white p-8 dark:bg-stone-900" ]
                    [ p [ class "text-lg text-stone-600 dark:text-stone-400" ] [ text (ollamaError error) ]
                    , button [ onClick ClickedRetryModels, class "rounded-full bg-chartreuse px-5 py-2 font-medium text-stone-950 hover:bg-chartreuse-deep" ] [ text "Retry" ]
                    ]

            NoModels ->
                p [ class "rounded-[1.75rem] bg-white p-8 text-lg text-stone-600 dark:bg-stone-900 dark:text-stone-400" ]
                    [ text "No chat models yet. Pull one with "
                    , code [ class "rounded-lg bg-panel px-2 py-0.5 font-mono text-base dark:bg-stone-800" ] [ text "ollama pull gemma4" ]
                    , text "."
                    ]

            Listed models ->
                viewConversation chat models
        ]


viewConversation : OllamaChat -> { all : List Ollama.Models.Model, selected : Ollama.Models.Model } -> Html Msg
viewConversation chat models =
    let
        has capability =
            List.member capability models.selected.capabilities

        idle =
            chat.turn == Idle
    in
    div [ class "grid gap-4" ]
        [ div [ class "flex flex-wrap items-center gap-2 text-sm" ]
            [ select
                [ attribute "aria-label" "Model"
                , onInput PickedModel
                , class "rounded-full bg-white px-4 py-2 font-mono shadow-sm dark:bg-stone-900"
                ]
                (List.map
                    (\model -> option [ value model.name, selected (model.name == models.selected.name) ] [ text model.name ])
                    models.all
                )
            , if has Ollama.Models.Thinking then
                label [ class "flex cursor-pointer items-center gap-2 rounded-full bg-white px-4 py-2 shadow-sm dark:bg-stone-900" ]
                    [ input [ type_ "checkbox", checked chat.think, onCheck ToggledThink, class "accent-stone-950 dark:accent-chartreuse" ] []
                    , text "Think"
                    ]

              else
                text ""
            , button
                [ onClick ClickedNewChat
                , disabled (not idle || List.isEmpty chat.history)
                , class "ml-auto rounded-full bg-white px-4 py-2 shadow-sm hover:shadow-md disabled:opacity-50 disabled:hover:shadow-sm dark:bg-stone-900"
                ]
                [ text "New chat" ]
            ]

        -- `flex-col-reverse` keeps the view scrolled to the newest message.
        , div [ class "flex h-[60vh] flex-col-reverse overflow-y-auto rounded-[1.75rem] bg-white p-6 dark:bg-stone-900" ]
            [ div [ class "grid gap-4" ]
                (if List.isEmpty chat.history then
                    [ p [ class "text-center text-lg text-stone-500" ] [ text ("Ask " ++ models.selected.name ++ " anything.") ] ]

                 else
                    List.filterMap viewOllamaMessage chat.history
                        ++ (case chat.turn of
                                Idle ->
                                    []

                                Starting _ ->
                                    [ viewAnswer True nothing ]

                                Arriving { partial } ->
                                    [ viewAnswer True partial ]
                           )
                )
            ]
        , if List.isEmpty chat.images || not (has Ollama.Models.Vision) then
            text ""

          else
            div [ class "flex flex-wrap gap-2" ]
                (List.indexedMap
                    (\index image ->
                        div [ class "relative" ]
                            [ img [ src (imageUrl image), alt "Attached image", class "h-16 w-16 rounded-2xl object-cover" ] []
                            , button
                                [ onClick (ClickedRemoveImage index)
                                , attribute "aria-label" "Remove image"
                                , class "absolute -right-2 -top-2 h-6 w-6 rounded-full bg-stone-950 text-xs text-white dark:bg-chartreuse dark:text-stone-950"
                                ]
                                [ text "×" ]
                            ]
                    )
                    chat.images
                )
        , form [ onSubmit SentPrompt, class "flex gap-2 rounded-full bg-white p-2 shadow-sm dark:bg-stone-900" ]
            [ if has Ollama.Models.Vision then
                button [ type_ "button", onClick ClickedAttachImages, class "rounded-full bg-panel px-4 py-2 hover:bg-stone-200 dark:bg-stone-800 dark:hover:bg-stone-700" ] [ text "Attach" ]

              else
                text ""
            , input
                [ attribute "aria-label" "Message"
                , placeholder "Message"
                , value chat.prompt
                , onInput ChangedPrompt
                , class "min-w-0 flex-1 bg-transparent px-3 text-lg placeholder:text-stone-400 focus:outline-none"
                ]
                []
            , case chat.turn of
                Arriving _ ->
                    button [ type_ "button", onClick ClickedStop, class "rounded-full bg-stone-950 px-6 py-2 font-medium text-white dark:bg-white dark:text-stone-950" ] [ text "Stop" ]

                _ ->
                    button [ disabled (not idle), class "rounded-full bg-chartreuse px-6 py-2 font-medium text-stone-950 hover:bg-chartreuse-deep disabled:opacity-50" ] [ text "Send" ]
            ]
        ]


viewOllamaMessage : Ollama.Chat.Message -> Maybe (Html Msg)
viewOllamaMessage message =
    case message of
        Ollama.Chat.User user ->
            Just
                (div [ class "grid max-w-[80%] justify-items-end gap-2 justify-self-end" ]
                    [ if List.isEmpty user.images then
                        text ""

                      else
                        div [ class "flex flex-wrap justify-end gap-2" ]
                            (List.map (\image -> img [ src (imageUrl image), alt "Sent image", class "h-24 rounded-2xl object-cover" ] []) user.images)
                    , p [ class "whitespace-pre-wrap rounded-3xl rounded-br-lg bg-stone-950 px-5 py-3 text-lg text-white dark:bg-chartreuse dark:text-stone-950" ] [ text user.content ]
                    ]
                )

        Ollama.Chat.Assistant answer ->
            Just (viewAnswer False answer)

        _ ->
            Nothing


{-| The model's answer, with its thinking folded away. While it's still
arriving, the thinking shows until the answer itself starts.
-}
viewAnswer : Bool -> Ollama.Chat.Answer -> Html Msg
viewAnswer arriving answer =
    div [ class "grid max-w-[80%] gap-2 justify-self-start" ]
        [ if String.isEmpty answer.thinking then
            text ""

          else
            details
                (if arriving && String.isEmpty answer.content then
                    [ attribute "open" "" ]

                 else
                    []
                )
                [ summary [ class "cursor-pointer text-sm text-stone-500" ]
                    [ text
                        (if arriving && String.isEmpty answer.content then
                            "Thinking…"

                         else
                            "Thinking"
                        )
                    ]
                , p [ class "mt-2 whitespace-pre-wrap border-l-2 border-iris pl-3 text-sm text-stone-500 dark:text-stone-400" ] [ text answer.thinking ]
                ]
        , if String.isEmpty answer.content && not (arriving && String.isEmpty answer.thinking) then
            text ""

          else
            p [ class "whitespace-pre-wrap rounded-3xl rounded-bl-lg bg-panel px-5 py-3 text-lg dark:bg-stone-800" ]
                [ text
                    (if arriving then
                        answer.content ++ "▍"

                     else
                        answer.content
                    )
                ]
        ]


viewDecide : Deciding -> Html Msg
viewDecide deciding =
    let
        scenario =
            Scenario.get deciding.scenario
    in
    div [ class "grid gap-8" ]
        [ div [ class "grid gap-4 md:grid-cols-2 xl:grid-cols-4" ] (List.map (viewScenarioCard deciding.scenario) Scenario.all)
        , div [ class "grid items-start gap-6 lg:grid-cols-[minmax(0,1fr)_26rem]" ]
            [ div [ class "grid gap-4" ]
                [ div [ class "flex flex-wrap items-center gap-3" ]
                    [ div [ class "mr-auto" ]
                        [ h1 [ class "text-2xl font-medium tracking-tight" ] [ text scenario.title ]
                        , p [ class "text-stone-500" ] [ text (String.fromInt (List.length scenario.samples) ++ " sample " ++ scenario.noun) ]
                        ]
                    , button
                        [ onClick ToggledCode
                        , attribute "aria-pressed" (boolString deciding.code)
                        , class "flex items-center gap-2 rounded-2xl bg-white px-5 py-3 text-lg shadow-sm ring-stone-950 hover:shadow-md aria-pressed:ring-2 dark:bg-stone-900 dark:ring-stone-100"
                        ]
                        [ icon codeIcon, text "Code" ]
                    , button
                        [ onClick ClickedRunAgain
                        , class "flex items-center gap-2 rounded-2xl bg-chartreuse px-5 py-3 text-lg font-medium text-stone-950 shadow-sm hover:bg-chartreuse-deep"
                        ]
                        [ icon runIcon, text "Run again" ]
                    ]
                , if deciding.code then
                    viewDecisionRequest deciding.model scenario

                  else
                    text ""
                , div [ class "grid gap-4" ] (List.map2 (viewSample deciding.model) scenario.samples deciding.outcomes)
                ]
            , viewTimings deciding scenario
            ]
        ]


viewScenarioCard : Scenario.Id -> Scenario.Id -> Html Msg
viewScenarioCard current id =
    let
        scenario =
            Scenario.get id

        active =
            id == current

        ( tag, glyph ) =
            case id of
                Scenario.Inbox ->
                    ( "bg-chartreuse text-stone-950", mailIcon )

                Scenario.Community ->
                    ( "bg-periwinkle text-white", commentIcon )

                Scenario.Sales ->
                    ( "bg-iris text-white", targetIcon )

                Scenario.Support ->
                    ( "bg-mint text-stone-950", ticketIcon )
    in
    button
        [ onClick (PickedScenario id)
        , attribute "aria-pressed" (boolString active)
        , class "grid min-h-56 content-between gap-6 rounded-[1.75rem] p-7 text-left transition"
        , classList
            [ ( "bg-stone-950 text-white shadow-xl dark:ring-1 dark:ring-stone-700", active )
            , ( "bg-white hover:shadow-md dark:bg-stone-900", not active )
            ]
        ]
        [ span [ class "grid gap-4" ]
            [ span [ class "flex items-start justify-between" ]
                [ span [ class ("rounded-full px-3 py-1 text-sm font-medium " ++ tag) ] [ text scenario.tag ]
                , span
                    [ class "grid h-10 w-10 place-items-center rounded-full"
                    , classList
                        [ ( "bg-chartreuse text-stone-950", active )
                        , ( "bg-panel text-stone-700 dark:bg-stone-800 dark:text-stone-300", not active )
                        ]
                    ]
                    [ icon glyph ]
                ]
            , span [ class "text-xl font-medium tracking-tight" ] [ text scenario.title ]
            , span [ classList [ ( "text-stone-300", active ), ( "text-stone-500 dark:text-stone-400", not active ) ] ] [ text scenario.description ]
            ]
        , span [ class "flex items-center gap-2 text-sm", classList [ ( "text-chartreuse", active ), ( "text-stone-500 dark:text-stone-400", not active ) ] ]
            [ text (String.fromInt scenario.count ++ " questions · " ++ String.fromInt (List.length scenario.samples) ++ " samples")
            , icon arrowIcon
            ]
        ]


{-| What the page sends for the first sample.
-}
viewDecisionRequest : String -> Scenario.Scenario -> Html Msg
viewDecisionRequest model scenario =
    case scenario.samples of
        sample :: _ ->
            pre [ class "whitespace-pre-wrap break-words rounded-[1.75rem] bg-stone-950 p-6 font-mono text-sm leading-relaxed text-stone-100 dark:ring-1 dark:ring-stone-800" ]
                [ text ("POST /v1/systemone\n\n" ++ Json.Encode.encode 2 (Ollama.Decision.encode (decisionRequest model scenario sample))) ]

        [] ->
            text ""


viewSample : String -> Scenario.Sample -> Outcome -> Html Msg
viewSample model sample outcome =
    div [ class "overflow-hidden rounded-[1.75rem] bg-white dark:bg-stone-900" ]
        [ div [ class "grid gap-4 border-b border-stone-100 p-7 dark:border-stone-800" ]
            [ div [ class "flex flex-wrap items-center gap-3" ]
                [ span [ class "text-lg font-medium" ] [ text sample.title ]
                , span [ class "text-sm text-stone-500" ] [ text ("from " ++ sample.from) ]
                , case outcome of
                    Answered { result } ->
                        span [ class "ml-auto rounded-full bg-iris px-4 py-1.5 text-white" ] [ text result.summary ]

                    _ ->
                        text ""
                ]
            , p [ class "text-lg leading-relaxed text-stone-600 dark:text-stone-400" ] [ text sample.body ]
            ]
        , div [ class "grid gap-3 p-4" ]
            (case outcome of
                Queued ->
                    [ p [ class "px-3 py-2 text-sm text-stone-500" ] [ text "Not asked yet." ] ]

                Asking ->
                    [ p [ class "animate-pulse px-3 py-2 text-sm text-stone-500" ] [ text (model ++ " is deciding…") ] ]

                Answered { result } ->
                    List.map viewDecision result.answers

                Unanswered error ->
                    [ p [ class "rounded-2xl bg-blush px-4 py-3 text-sm text-stone-950" ] [ text (decisionError model error) ] ]
            )
        ]


viewDecision : Scenario.Answer -> Html Msg
viewDecision answer =
    let
        ( pill, fill ) =
            case answer.kind of
                Scenario.Choice ->
                    ( "bg-periwinkle text-white", \_ -> "bg-periwinkle" )

                Scenario.Score ->
                    ( "bg-iris text-white"
                    , \label ->
                        if label == answer.picked then
                            "bg-iris"

                        else
                            "bg-stone-950 dark:bg-stone-200"
                    )

                Scenario.Noul ->
                    ( if answer.picked == "yes" then
                        "bg-mint text-stone-950"

                      else
                        "bg-blush text-stone-950"
                    , \label ->
                        if label == "yes" then
                            "bg-mint-deep"

                        else
                            "bg-blush-deep"
                    )
    in
    div [ class "grid gap-3 rounded-2xl bg-panel p-5 dark:bg-stone-800" ]
        [ div [ class "flex flex-wrap items-center gap-x-4 gap-y-2" ]
            [ span [ class "w-40 shrink-0 text-stone-600 dark:text-stone-400" ] [ text answer.question ]
            , span [ class ("rounded-full px-4 py-1.5 text-lg " ++ pill) ] [ text (Scenario.title answer.picked) ]
            , span [ class "ml-auto font-mono text-sm text-stone-500 dark:text-stone-400" ] [ text answer.note ]
            ]
        , div [ class "grid gap-2" ]
            (List.map
                (\( label, probability ) ->
                    div [ class "grid grid-cols-[10rem_minmax(0,1fr)_3.5rem] items-center gap-4" ]
                        [ span [ class "truncate text-stone-600 dark:text-stone-400" ] [ text label ]
                        , span [ class "h-2.5 overflow-hidden rounded-full bg-stone-200 dark:bg-stone-700" ]
                            [ span [ class ("block h-full rounded-full " ++ fill label), style "width" (String.fromFloat (100 * probability) ++ "%") ] [] ]
                        , span [ class "text-right font-mono text-sm" ] [ text (String.fromInt (round (100 * probability)) ++ "%") ]
                        ]
                )
                answer.bars
            )
        ]


{-| Each sample's request time, the first one including the model's warm-up.
-}
viewTimings : Deciding -> Scenario.Scenario -> Html Msg
viewTimings deciding scenario =
    let
        timed =
            List.map2
                (\sample outcome ->
                    case outcome of
                        Answered { ms } ->
                            Just ( sample.title, ms )

                        _ ->
                            Nothing
                )
                scenario.samples
                deciding.outcomes

        times =
            List.filterMap identity timed

        warm =
            case times of
                _ :: ((_ :: _) as rest) ->
                    rest

                _ ->
                    times

        average =
            if List.isEmpty warm then
                Nothing

            else
                Just (toFloat (List.sum (List.map Tuple.second warm)) / toFloat (List.length warm))

        sorted =
            List.sortBy Tuple.second times

        highest =
            List.maximum (List.map Tuple.second times) |> Maybe.withDefault 1

        stat label value detail =
            div [ class "grid gap-1 rounded-2xl bg-stone-900 p-4" ]
                [ span [ class "text-sm text-stone-400" ] [ text label ]
                , span [ class "text-2xl font-medium tabular-nums" ] [ text (Maybe.withDefault "—" value) ]
                , span [ class "truncate text-sm text-stone-500" ] [ text detail ]
                ]

        milliseconds ms =
            String.fromInt ms ++ " ms"
    in
    div [ class "grid gap-6 rounded-[2rem] bg-stone-950 p-7 text-white lg:sticky lg:top-8 dark:ring-1 dark:ring-stone-800" ]
        [ div [ class "flex items-start justify-between gap-4" ]
            [ div []
                [ h2 [ class "text-3xl font-medium tracking-tight" ] [ text "Timings" ]
                , p [ class "text-stone-400" ]
                    [ text (String.fromInt (List.length scenario.samples) ++ " states · " ++ String.fromInt scenario.count ++ " questions each") ]
                ]
            , select
                [ attribute "aria-label" "Decision model"
                , onInput PickedDecisionModel
                , class "rounded-full border border-stone-700 bg-stone-950 px-4 py-2 font-mono text-sm"
                ]
                (List.map (\model -> option [ value model, selected (model == deciding.model) ] [ text model ]) [ "clef", "clef-flash", "clef:cloud" ])
            ]
        , div [ class "flex flex-wrap items-baseline gap-3" ]
            [ span [ class "text-7xl font-medium tabular-nums tracking-tight" ]
                [ text
                    (if List.isEmpty times then
                        "—"

                     else
                        Scenario.fixed (toFloat (List.sum (List.map Tuple.second times)) / 1000) ++ " s"
                    )
                ]
            , span [ class "text-stone-400" ] [ text "total wall-clock" ]
            ]
        , div [ class "grid grid-cols-5 items-end gap-3 pt-10" ]
            (List.indexedMap
                (\index timing ->
                    div [ class "group relative grid justify-items-center gap-3" ]
                        [ case timing of
                            Just ( name, ms ) ->
                                span [ class "pointer-events-none absolute -top-10 left-1/2 z-10 hidden -translate-x-1/2 whitespace-nowrap rounded-full bg-white px-4 py-1.5 text-sm text-stone-950 group-hover:block" ]
                                    [ text (name ++ " · " ++ milliseconds ms) ]

                            Nothing ->
                                text ""
                        , div [ class "flex h-40 w-full items-end" ]
                            [ div
                                [ class "w-full rounded-t-lg bg-periwinkle-soft group-hover:bg-periwinkle"
                                , classList [ ( "opacity-20", timing == Nothing ) ]
                                , style "height"
                                    (case timing of
                                        Just ( _, ms ) ->
                                            String.fromFloat (max 3 (100 * toFloat ms / toFloat highest)) ++ "%"

                                        Nothing ->
                                            "3%"
                                    )
                                ]
                                []
                            ]
                        , span [ class "text-sm text-stone-400" ] [ text (String.fromInt (index + 1)) ]
                        ]
                )
                timed
            )
        , div [ class "grid grid-cols-2 gap-3" ]
            [ stat "Avg per state" (Maybe.map (round >> milliseconds) average) "excl. warm-up"
            , stat "Decisions / s"
                (Maybe.map (\ms -> String.fromFloat (toFloat (round (toFloat scenario.count * 10000 / ms)) / 10)) average)
                (String.fromInt scenario.count ++ " per pass")
            , stat "Fastest" (List.head sorted |> Maybe.map (Tuple.second >> milliseconds)) (List.head sorted |> Maybe.map Tuple.first |> Maybe.withDefault "")
            , stat "Slowest"
                (List.head (List.reverse sorted) |> Maybe.map (Tuple.second >> milliseconds))
                (List.head (List.reverse sorted) |> Maybe.map Tuple.first |> Maybe.withDefault "")
            ]
        ]


decisionError : String -> Ollama.Client.Error -> String
decisionError model error =
    case error of
        Ollama.Client.BadStatus { status } ->
            if status == 404 then
                ollamaError error ++ ". Pull it with “ollama pull " ++ model ++ "”."

            else
                ollamaError error

        _ ->
            ollamaError error


boolString : Bool -> String
boolString bool =
    if bool then
        "true"

    else
        "false"


icon : List (Svg.Svg Msg) -> Html Msg
icon paths =
    Svg.svg
        [ Svg.Attributes.viewBox "0 0 24 24"
        , Svg.Attributes.class "h-5 w-5"
        , Svg.Attributes.fill "none"
        , Svg.Attributes.stroke "currentColor"
        , Svg.Attributes.strokeWidth "2"
        , Svg.Attributes.strokeLinecap "round"
        , Svg.Attributes.strokeLinejoin "round"
        ]
        paths


mailIcon : List (Svg.Svg msg)
mailIcon =
    [ Svg.rect [ Svg.Attributes.x "2", Svg.Attributes.y "4", Svg.Attributes.width "20", Svg.Attributes.height "16", Svg.Attributes.rx "2" ] []
    , Svg.path [ Svg.Attributes.d "m22 7-8.97 5.7a1.94 1.94 0 0 1-2.06 0L2 7" ] []
    ]


commentIcon : List (Svg.Svg msg)
commentIcon =
    [ Svg.path [ Svg.Attributes.d "M21 15a2 2 0 0 1-2 2H7l-4 4V5a2 2 0 0 1 2-2h14a2 2 0 0 1 2 2z" ] []
    , Svg.path [ Svg.Attributes.d "M12 7v2" ] []
    , Svg.path [ Svg.Attributes.d "M12 13h.01" ] []
    ]


targetIcon : List (Svg.Svg msg)
targetIcon =
    [ Svg.circle [ Svg.Attributes.cx "12", Svg.Attributes.cy "12", Svg.Attributes.r "10" ] []
    , Svg.circle [ Svg.Attributes.cx "12", Svg.Attributes.cy "12", Svg.Attributes.r "6" ] []
    , Svg.circle [ Svg.Attributes.cx "12", Svg.Attributes.cy "12", Svg.Attributes.r "2" ] []
    ]


ticketIcon : List (Svg.Svg msg)
ticketIcon =
    [ Svg.path [ Svg.Attributes.d "M2 9a3 3 0 0 1 0 6v2a2 2 0 0 0 2 2h16a2 2 0 0 0 2-2v-2a3 3 0 0 1 0-6V7a2 2 0 0 0-2-2H4a2 2 0 0 0-2 2Z" ] []
    , Svg.path [ Svg.Attributes.d "M13 5v2" ] []
    , Svg.path [ Svg.Attributes.d "M13 17v2" ] []
    , Svg.path [ Svg.Attributes.d "M13 11v2" ] []
    ]


arrowIcon : List (Svg.Svg msg)
arrowIcon =
    [ Svg.path [ Svg.Attributes.d "M5 12h14" ] []
    , Svg.path [ Svg.Attributes.d "m12 5 7 7-7 7" ] []
    ]


codeIcon : List (Svg.Svg msg)
codeIcon =
    [ Svg.polyline [ Svg.Attributes.points "16 18 22 12 16 6" ] []
    , Svg.polyline [ Svg.Attributes.points "8 6 2 12 8 18" ] []
    ]


runIcon : List (Svg.Svg msg)
runIcon =
    [ Svg.path [ Svg.Attributes.d "M3 12a9 9 0 1 0 9-9 9.75 9.75 0 0 0-6.74 2.74L3 8" ] []
    , Svg.path [ Svg.Attributes.d "M3 3v5h5" ] []
    ]


{-| Browsers sniff an image's real type, so any `image/` type shows it.
-}
imageUrl : Bytes.Bytes -> String
imageUrl image =
    "data:image/png;base64," ++ Base64.fromBytes image


ollamaError : Ollama.Client.Error -> String
ollamaError error =
    case error of
        Ollama.Client.BadUrl url ->
            "Bad URL: " ++ url

        Ollama.Client.Timeout ->
            "The request timed out."

        Ollama.Client.NetworkError ->
            "Couldn't reach Ollama. Is it running?"

        Ollama.Client.BadStatus { status, message } ->
            "HTTP " ++ String.fromInt status ++ ": " ++ message

        Ollama.Client.BadBody message ->
            "Unexpected response: " ++ message

        Ollama.Client.Interrupted message ->
            "The reply broke off: " ++ message


viewWhatsApp : App -> Html Msg
viewWhatsApp app =
    case app.whatsapp of
        OpeningDatabase _ _ ->
            p [ class "animate-pulse rounded-[1.75rem] bg-white dark:bg-stone-900 p-8 text-stone-500" ] [ text "Loading…" ]

        ReadingDatabase _ _ _ ->
            p [ class "animate-pulse rounded-[1.75rem] bg-white dark:bg-stone-900 p-8 text-stone-500" ] [ text "Loading…" ]

        Unavailable reason ->
            p [ class "rounded-[1.75rem] bg-blush p-8 text-lg text-stone-950" ] [ text ("WhatsApp is unavailable: " ++ reason) ]

        Ready { client } ->
            case Client.status client of
                Client.Online { jid, name } ->
                    viewChats app client jid (Maybe.withDefault jid name)

                Client.Unlinked ->
                    viewLinking
                        [ linkButton "Link WhatsApp"
                        , codeForm app.phone
                        ]

                Client.Busy label ->
                    p [ class "animate-pulse rounded-[1.75rem] bg-white dark:bg-stone-900 p-8 text-stone-500" ] [ text label ]

                Client.ShowQr data ->
                    viewLinking
                        [ case QRCode.fromString data of
                            Ok qr ->
                                div [ class "rounded-3xl bg-white p-4 ring-1 ring-stone-200 [&_svg]:size-64" ] [ QRCode.toSvg [] qr ]

                            Err _ ->
                                p [] [ text "Couldn't draw the QR code." ]
                        , p [ class "text-stone-500 dark:text-stone-400" ] [ text "WhatsApp → Settings → Linked devices → Link a device" ]
                        ]

                Client.ShowCode code ->
                    viewLinking
                        [ p [ id "pairing-code", class "rounded-3xl bg-stone-950 px-8 py-5 font-mono text-5xl tracking-widest text-chartreuse" ] [ text (String.left 4 code ++ "-" ++ String.dropLeft 4 code) ]
                        , p [ class "max-w-md text-stone-500 dark:text-stone-400" ] [ text "Enter this code on your phone: WhatsApp → Settings → Linked devices → Link a device → Link with phone number instead" ]
                        ]

                Client.Failed reason ->
                    viewLinking
                        [ p [ class "rounded-full bg-blush px-4 py-1.5 text-stone-950" ] [ text reason ]
                        , linkButton "Try again"
                        , codeForm app.phone
                        ]


{-| Linking a phone: one card, centred.
-}
viewLinking : List (Html Msg) -> Html Msg
viewLinking content =
    div [ class "grid justify-items-center gap-5 rounded-[1.75rem] bg-white dark:bg-stone-900 px-8 py-12 text-center" ]
        (span [ class "rounded-full bg-mint px-3 py-1 text-sm font-medium text-stone-950" ] [ text "Link a device" ] :: content)


viewChats : App -> Client.Client -> String -> String -> Html Msg
viewChats app client account me =
    let
        chats =
            Client.chats client

        sync =
            Client.appState client

        ( archived, inbox ) =
            Chat.summaries chats
                |> List.partition (\summary -> (Sync.settings summary.jid sync).archived)

        ( pinned, rest ) =
            List.partition (\summary -> (Sync.settings summary.jid sync).pinned /= Nothing) inbox

        shown =
            if app.archived then
                archived

            else
                List.sortBy (\summary -> negate (Maybe.withDefault 0 (Sync.settings summary.jid sync).pinned)) pinned ++ rest
    in
    div [ class "grid gap-4" ]
        [ div [ class "flex flex-wrap items-center justify-between gap-3" ]
            [ p [ class "flex items-center gap-2 rounded-full bg-mint px-4 py-1.5 text-sm font-medium text-stone-950" ]
                [ span [ class "h-2 w-2 rounded-full bg-stone-950" ] [], text ("Online as " ++ me) ]
            , form [ onSubmit SavedName, class "flex gap-1 rounded-full bg-white p-1.5 text-sm shadow-sm dark:bg-stone-900" ]
                [ input [ id "name", attribute "aria-label" "Your name", placeholder "Your name", value app.name, onInput ChangedName, class "w-36 rounded-full bg-panel px-4 py-2 placeholder:text-stone-400 focus:outline-none focus:ring-2 focus:ring-stone-950 dark:bg-stone-800 dark:focus:ring-stone-100" ] []
                , button [ class "rounded-full bg-stone-950 px-4 py-2 text-white dark:bg-chartreuse dark:text-stone-950" ] [ text "Set name" ]
                ]
            ]
        , div [ class "grid min-h-[36rem] grid-cols-[18rem_minmax(0,1fr)] overflow-hidden rounded-[1.75rem] bg-white dark:bg-stone-900" ]
            [ div [ class "grid content-start gap-1 border-r border-stone-100 p-3 dark:border-stone-800" ]
                [ form [ onSubmit StartedChat, class "flex gap-1 pb-2 text-sm" ]
                    [ input [ id "number", attribute "aria-label" "Phone number", type_ "tel", placeholder "Phone number", value app.number, onInput ChangedNumber, class "min-w-0 flex-1 rounded-full bg-panel px-4 py-2 placeholder:text-stone-400 focus:outline-none focus:ring-2 focus:ring-stone-950 dark:bg-stone-800 dark:focus:ring-stone-100" ] []
                    , button [ class "rounded-full bg-stone-950 px-4 py-2 text-white dark:bg-chartreuse dark:text-stone-950" ] [ text "Chat" ]
                    ]
                , if app.archived || not (List.isEmpty archived) then
                    button [ onClick ToggledArchived, class "rounded-full px-3 py-1.5 text-left text-sm text-stone-500 hover:bg-panel dark:hover:bg-stone-800" ]
                        [ text
                            (if app.archived then
                                "← Chats"

                             else
                                "Archived (" ++ String.fromInt (List.length archived) ++ ")"
                            )
                        ]

                  else
                    text ""
                , ul [ id "chats", class "grid gap-1" ] (List.map (viewSummary client sync app.chat) shown)
                ]
            , case app.chat of
                Just jid ->
                    let
                        entries =
                            Chat.messages jid chats

                        textOf id =
                            entries |> List.filter (\e -> e.id == id) |> List.head |> Maybe.map .text
                    in
                    div [ class "grid grid-rows-[auto_auto_1fr_auto]" ]
                        [ viewHeader (chatName client sync jid (Chat.summaries chats |> List.filter (\s -> s.jid == jid) |> List.head |> Maybe.andThen .name)) (Client.presence jid client)
                        , case sync.own of
                            -- without an app-state key, changes can't be published
                            Just _ ->
                                viewChatActions jid chats (Sync.settings jid sync)

                            Nothing ->
                                div [] []
                        , ul [ attribute "aria-label" "Messages", class "grid content-end gap-2 p-5" ] (List.map (viewEntry client sync (Jid.isGroup jid) account textOf) entries)
                        , div [ class "grid border-t border-stone-100 dark:border-stone-800" ]
                            [ case app.mode of
                                Writing ->
                                    text ""

                                Replying id ->
                                    viewComposing ("Replying to: " ++ Maybe.withDefault "…" (textOf id))

                                Editing _ ->
                                    viewComposing "Editing message"
                            , form [ onSubmit SentDraft, class "flex gap-2 p-3" ]
                                [ button [ type_ "button", onClick ClickedAttach, class "rounded-full bg-panel px-4 py-2 hover:bg-stone-200 dark:bg-stone-800 dark:hover:bg-stone-700" ] [ text "Attach" ]
                                , input [ id "draft", attribute "aria-label" "Message", placeholder "Message", value app.draft, onInput ChangedDraft, class "min-w-0 flex-1 rounded-full bg-panel px-4 py-2 placeholder:text-stone-400 focus:outline-none focus:ring-2 focus:ring-stone-950 dark:bg-stone-800 dark:focus:ring-stone-100" ] []
                                , button [ class "rounded-full bg-chartreuse px-5 py-2 font-medium text-stone-950 hover:bg-chartreuse-deep" ]
                                    [ text
                                        (case app.mode of
                                            Editing _ ->
                                                "Save"

                                            _ ->
                                                "Send"
                                        )
                                    ]
                                ]
                            ]
                        ]

                Nothing ->
                    p [ class "grid place-content-center text-lg text-stone-500" ] [ text "Pick a chat" ]
            ]
        ]


{-| The open chat: who it is with and whether they are online, typing, or
when they were last seen.
-}
viewHeader : String -> Maybe Presence.Presence -> Html Msg
viewHeader name presence =
    div [ class "grid border-b border-stone-100 px-5 py-4 dark:border-stone-800" ]
        [ span [ class "text-lg font-medium" ] [ text name ]
        , span [ class "text-sm text-stone-500" ]
            [ text
                (case presence of
                    Just Presence.Available ->
                        "online"

                    Just Presence.Composing ->
                        "typing…"

                    Just (Presence.Unavailable (Just last)) ->
                        "last seen " ++ lastSeen last

                    _ ->
                        ""
                )
            ]
        ]


{-| A time in seconds since the epoch, as `2025-12-14 08:13 UTC`.
-}
lastSeen : Int -> String
lastSeen seconds =
    let
        time =
            Time.millisToPosix (seconds * 1000)

        two n =
            String.padLeft 2 '0' (String.fromInt n)

        month =
            case Time.toMonth Time.utc time of
                Time.Jan ->
                    1

                Time.Feb ->
                    2

                Time.Mar ->
                    3

                Time.Apr ->
                    4

                Time.May ->
                    5

                Time.Jun ->
                    6

                Time.Jul ->
                    7

                Time.Aug ->
                    8

                Time.Sep ->
                    9

                Time.Oct ->
                    10

                Time.Nov ->
                    11

                Time.Dec ->
                    12
    in
    String.fromInt (Time.toYear Time.utc time)
        ++ "-"
        ++ two month
        ++ "-"
        ++ two (Time.toDay Time.utc time)
        ++ " "
        ++ two (Time.toHour Time.utc time)
        ++ ":"
        ++ two (Time.toMinute Time.utc time)
        ++ " UTC"


{-| A chat in the list, with its pinned and muted badges, and the unread
count (or a dot when it was marked unread).
-}
viewSummary : Client.Client -> Sync.Sync -> Maybe String -> Chat.Summary -> Html Msg
viewSummary client sync selected summary =
    let
        settings =
            Sync.settings summary.jid sync

        badge label symbol on =
            if on then
                span [ attribute "aria-label" label, class "text-xs" ] [ text symbol ]

            else
                text ""
    in
    li []
        [ button
            [ onClick (SelectedChat summary.jid)
            , attribute "aria-current"
                (if selected == Just summary.jid then
                    "true"

                 else
                    "false"
                )
            , class "group grid w-full gap-0.5 rounded-2xl px-3 py-2.5 text-left hover:bg-panel aria-[current=true]:bg-stone-950 aria-[current=true]:text-white dark:hover:bg-stone-800 dark:aria-[current=true]:bg-chartreuse dark:aria-[current=true]:text-stone-950"
            ]
            [ span [ class "flex items-center gap-1 font-medium" ]
                [ span [ class "flex-1 truncate" ] [ text (chatName client sync summary.jid summary.name) ]
                , badge "Pinned" "📌" (settings.pinned /= Nothing)
                , badge "Muted" "🔇" (settings.muted /= Sync.Unmuted)
                , if summary.unread > 0 then
                    span [ attribute "aria-label" "Unread", class "rounded-full bg-chartreuse px-2 text-xs font-medium text-stone-950 dark:bg-stone-950 dark:text-chartreuse" ] [ text (String.fromInt summary.unread) ]

                  else
                    badge "Unread" "●" settings.unread
                ]
            , span [ class "truncate text-sm text-stone-500 group-aria-[current=true]:text-stone-400 dark:group-aria-[current=true]:text-stone-700" ] [ text summary.last.text ]
            ]
        ]


{-| What sending the draft will do, with a way back to a new message.
-}
viewComposing : String -> Html Msg
viewComposing label =
    div [ class "flex items-center gap-2 px-4 pt-3 text-sm" ]
        [ p [ class "min-w-0 flex-1 truncate border-l-4 border-chartreuse pl-3 text-stone-600 dark:text-stone-300" ] [ text label ]
        , button [ onClick ClickedCancel, class "rounded-full px-3 py-1 hover:bg-panel dark:hover:bg-stone-800" ] [ text "Cancel" ]
        ]


{-| A message: the one it quotes (its text, or ours when the reply didn't
carry it), who wrote it in a group, what it says, how far ours got, the
reactions to it and what we can do with it; or a line about the chat.
`account` is our JID; our reaction is under its user. A media message shows
its attachment above its text, and a starred one a star.
-}
viewEntry : Client.Client -> Sync.Sync -> Bool -> String -> (String -> Maybe String) -> Chat.Entry -> Html Msg
viewEntry client sync inGroup account textOf entry =
    let
        own =
            Jid.parse account |> Maybe.map Jid.user |> Maybe.withDefault account

        mine =
            Dict.get own entry.reactions

        counts =
            Dict.values entry.reactions
                |> List.foldl (\emoji -> Dict.update emoji (Maybe.withDefault 0 >> (+) 1 >> Just)) Dict.empty
                |> Dict.toList

        action label msg shown =
            button
                ([ onClick msg, class "rounded-full px-2 py-0.5 hover:bg-current/15" ]
                    ++ (if label == shown then
                            []

                        else
                            [ attribute "aria-label" label ]
                       )
                )
                [ text shown ]

        reactButton emoji =
            if mine == Just emoji then
                action ("Remove " ++ emoji) (ClickedReaction entry.id "") emoji

            else
                action ("React " ++ emoji) (ClickedReaction entry.id emoji) emoji
    in
    case ( entry.kind, entry.timer, entry.revision ) of
        ( Chat.Info, _, _ ) ->
            li [ class "justify-self-center rounded-full bg-panel px-3 py-1 text-xs text-stone-500 dark:bg-stone-800 dark:text-stone-400" ] [ text entry.text ]

        ( _, Just _, _ ) ->
            li [ class "justify-self-center rounded-full bg-periwinkle-soft px-3 py-1 text-xs text-stone-950" ] [ text entry.text ]

        ( _, Nothing, Chat.Deleted ) ->
            li
                [ classList
                    [ ( "max-w-[75%] rounded-3xl px-4 py-2 italic opacity-70", True )
                    , ( "justify-self-end rounded-br-lg bg-stone-950 text-white dark:bg-chartreuse dark:text-stone-950", entry.fromMe )
                    , ( "justify-self-start rounded-bl-lg bg-panel dark:bg-stone-800", not entry.fromMe )
                    ]
                ]
                [ text entry.text ]

        _ ->
            li
                [ classList
                    [ ( "group grid max-w-[75%] gap-1 rounded-3xl px-4 py-2", True )
                    , ( "justify-self-end rounded-br-lg bg-stone-950 text-white dark:bg-chartreuse dark:text-stone-950", entry.fromMe )
                    , ( "justify-self-start rounded-bl-lg bg-panel dark:bg-stone-800", not entry.fromMe )
                    ]
                ]
                [ case entry.quote of
                    Just quote ->
                        p [ class "truncate border-l-2 border-current/40 pl-2 text-sm opacity-80" ]
                            [ text (quote.text |> Maybe.withDefault (textOf quote.id |> Maybe.withDefault "…")) ]

                    Nothing ->
                        text ""
                , if inGroup && not entry.fromMe then
                    span [ class "block text-xs font-medium text-periwinkle" ]
                        [ text
                            (case ( entry.name, Jid.parse entry.sender ) of
                                ( Just name, _ ) ->
                                    name

                                ( Nothing, Just sender ) ->
                                    if sender.server == Jid.server then
                                        "+" ++ sender.user

                                    else
                                        sender.user

                                ( Nothing, Nothing ) ->
                                    entry.sender
                            )
                        ]

                  else
                    text ""
                , case Client.attachment entry client of
                    Just attachment ->
                        viewAttachment entry attachment

                    Nothing ->
                        text ""
                , span []
                    [ if Sync.starred entry sync then
                        span [ attribute "aria-label" "Starred" ] [ text "★ " ]

                      else
                        text ""
                    , text entry.text
                    , case entry.revision of
                        Chat.Edited ->
                            span [ class "ml-2 text-xs opacity-70" ] [ text "edited" ]

                        _ ->
                            text ""
                    , if entry.fromMe then
                        viewTicks entry.status

                      else
                        text ""
                    ]
                , if List.isEmpty counts then
                    text ""

                  else
                    div [ attribute "aria-label" "Reactions", class "flex gap-1 text-sm" ]
                        (List.map
                            (\( emoji, count ) ->
                                span [ class "rounded-full bg-current/15 px-2" ]
                                    [ text
                                        (if count == 1 then
                                            emoji

                                         else
                                            emoji ++ " " ++ String.fromInt count
                                        )
                                    ]
                            )
                            counts
                        )
                , div [ class "hidden gap-1 text-xs group-hover:flex group-focus-within:flex" ]
                    (action "Reply" (ClickedReply entry.id) "Reply"
                        :: List.map reactButton [ "👍", "❤️", "😂" ]
                        ++ (if entry.fromMe then
                                [ action "Edit" (ClickedEdit entry.id) "Edit"
                                , action "Delete for everyone" (ClickedDelete entry.id) "Delete"
                                ]

                            else
                                []
                           )
                    )
                ]


{-| ✓ sent, ✓✓ delivered, blue ✓✓ read (or played), ! refused by the server.
-}
viewTicks : Chat.Status -> Html Msg
viewTicks status =
    let
        ( label, ticks, color ) =
            case status of
                Chat.Pending ->
                    ( "Pending", "…", "opacity-60" )

                Chat.Sent ->
                    ( "Sent", "✓", "opacity-60" )

                Chat.Delivered ->
                    ( "Delivered", "✓✓", "opacity-60" )

                Chat.Read ->
                    ( "Read", "✓✓", "text-chartreuse dark:text-periwinkle" )

                Chat.Played ->
                    ( "Played", "✓✓", "text-chartreuse dark:text-periwinkle" )

                Chat.Failed ->
                    ( "Failed", "!", "text-blush-deep" )
    in
    span [ attribute "aria-label" label, class ("ml-2 text-xs " ++ color) ] [ text ticks ]


{-| The file once it is here (images and stickers inline, players for audio
and video, a download link for documents), else its thumbnail and a button
to fetch it.
-}
viewAttachment : Chat.Entry -> Media.Attachment -> Html Msg
viewAttachment entry attachment =
    let
        m =
            attachment.media

        mimetype =
            Maybe.withDefault
                (case m.kind of
                    Message.Image ->
                        "image/jpeg"

                    Message.Video ->
                        "video/mp4"

                    Message.Audio ->
                        "audio/ogg"

                    Message.Document ->
                        "application/octet-stream"

                    Message.Sticker ->
                        "image/webp"
                )
                m.mimetype

        dataUrl kind bytes =
            "data:" ++ kind ++ ";base64," ++ Base64.fromBytes bytes

        thumbnail =
            case m.thumbnail of
                Just bytes ->
                    img [ src (dataUrl "image/jpeg" bytes), alt "Thumbnail", class "max-w-64 rounded-2xl blur-sm" ] []

                Nothing ->
                    text ""

        fetch label =
            button [ onClick (ClickedDownload entry), class "justify-self-start rounded-full bg-current/15 px-3 py-1 text-sm" ] [ text label ]
    in
    div [ class "grid gap-1 py-1" ]
        (case attachment.content of
            Media.Ready bytes ->
                [ case m.kind of
                    Message.Image ->
                        img [ src (dataUrl mimetype bytes), alt entry.text, class "max-w-64 rounded-2xl" ] []

                    Message.Sticker ->
                        img [ src (dataUrl mimetype bytes), alt entry.text, class "size-32" ] []

                    Message.Video ->
                        video [ src (dataUrl mimetype bytes), controls True, class "max-w-64 rounded-2xl" ] []

                    Message.Audio ->
                        audio [ src (dataUrl mimetype bytes), controls True ] []

                    Message.Document ->
                        a [ href (dataUrl mimetype bytes), download (Maybe.withDefault "file" m.name), class "underline" ] [ text ("Save " ++ Maybe.withDefault "file" m.name) ]
                ]

            Media.Remote ->
                [ thumbnail, fetch "Download" ]

            Media.Downloading ->
                [ thumbnail, text "Downloading…" ]

            Media.Failed reason ->
                [ thumbnail, text ("Couldn't get the file: " ++ reason), fetch "Try again" ]
        )


{-| What a chat is called: its group's subject, else the contact's name from
app-state sync, else the other side's push name (`name`), else its JID.
-}
chatName : Client.Client -> Sync.Sync -> String -> Maybe String -> String
chatName client sync jid name =
    Client.subject jid client
        |> orElse (Sync.contact jid sync)
        |> orElse name
        |> Maybe.withDefault jid


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback


{-| Pin, archive, mute and mark read: changes the phone and every other
device see too.
-}
viewChatActions : String -> Chat.Chats -> Sync.Settings -> Html Msg
viewChatActions jid chats settings =
    let
        action label modification =
            button [ onClick (ModifiedChat jid modification), class "rounded-full bg-panel px-3 py-1 text-xs hover:bg-stone-200 dark:bg-stone-800 dark:hover:bg-stone-700" ] [ text label ]

        last =
            Sync.last jid chats
    in
    div [ class "flex flex-wrap gap-1 border-b border-stone-100 px-5 py-2 dark:border-stone-800" ]
        [ if settings.pinned == Nothing then
            action "Pin" (AppState.PinChat True)

          else
            action "Unpin" (AppState.PinChat False)
        , if settings.archived then
            action "Unarchive" (AppState.ArchiveChat { archived = False, last = last })

          else
            action "Archive" (AppState.ArchiveChat { archived = True, last = last })
        , if settings.muted == Sync.Unmuted then
            action "Mute" (AppState.MuteChat { muted = True, until = Nothing })

          else
            action "Unmute" (AppState.MuteChat { muted = False, until = Nothing })
        , if settings.unread then
            action "Mark read" (AppState.MarkChatRead { read = True, last = last })

          else
            action "Mark unread" (AppState.MarkChatRead { read = False, last = last })
        ]


codeForm : String -> Html Msg
codeForm phone =
    form [ onSubmit RequestedCode, class "flex flex-wrap justify-center gap-2" ]
        [ input [ id "phone", attribute "aria-label" "Your phone number", type_ "tel", placeholder "Your phone number", value phone, onInput ChangedPhone, class "rounded-full bg-panel px-4 py-2 placeholder:text-stone-400 focus:outline-none focus:ring-2 focus:ring-stone-950 dark:bg-stone-800 dark:focus:ring-stone-100" ] []
        , button [ class "rounded-full bg-panel px-4 py-2 hover:bg-stone-200 dark:bg-stone-800 dark:hover:bg-stone-700" ] [ text "Link with phone number" ]
        ]


linkButton : String -> Html Msg
linkButton label =
    button
        [ onClick ClickedLinkWhatsApp
        , class "rounded-full bg-chartreuse px-6 py-3 text-lg font-medium text-stone-950 hover:bg-chartreuse-deep"
        ]
        [ text label ]


viewBootError : Json.Decode.Error -> Html msg
viewBootError error =
    div [ class "grid min-h-screen place-content-center bg-canvas p-8 text-stone-950" ]
        [ div [ class "grid max-w-2xl gap-4 rounded-[1.75rem] bg-white p-8" ]
            [ span [ class "justify-self-start rounded-full bg-blush px-3 py-1 text-sm font-medium" ] [ text "Error" ]
            , h1 [ class "text-3xl font-medium tracking-tight" ] [ text "The app couldn't start" ]
            , pre [ class "whitespace-pre-wrap rounded-2xl bg-panel p-4 font-mono text-sm" ] [ text (Json.Decode.errorToString error) ]
            ]
        ]
