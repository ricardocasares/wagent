module Main exposing (Effect(..), Model, Msg(..), fromJs, fromResponse, init, main, update, view)

import Base64
import Browser
import Browser.Dom
import Browser.Events
import Browser.Navigation as Nav
import Bytes
import Dict
import File
import File.Select
import Html exposing (Attribute, Html, a, aside, audio, code, details, div, form, h1, h2, h3, header, img, label, li, main_, nav, ol, p, pre, section, span, summary, text, ul, video)
import Html.Attributes exposing (alt, attribute, autocomplete, checked, class, classList, controls, disabled, download, href, id, placeholder, rel, rows, selected, src, target, title, type_, value)
import Html.Events exposing (onCheck, onClick, onInput, onSubmit)
import Html.Keyed
import Html.Lazy
import Http
import InteropDefinitions
import InteropPorts
import Json.Decode
import Json.Encode
import Ogg
import Ollama.Audio
import Ollama.Chat
import Ollama.Client
import Ollama.Decision
import Ollama.Models
import Ollama.Speech
import Ollama.Stream
import Phosphor
import Process
import QRCode
import Route
import Scenario
import Set
import Svg.Attributes
import Task
import Theme
import Time
import UI.Alert as Alert
import UI.Attachment as Attachment
import UI.Avatar as Avatar
import UI.Badge as Badge
import UI.Button as Button
import UI.Card as Card
import UI.DropdownMenu as DropdownMenu
import UI.Empty as Empty
import UI.Input as Input
import UI.InputGroup as InputGroup
import UI.MessageScroller as MessageScroller
import UI.NativeSelect as NativeSelect
import UI.Popover as Popover
import UI.Progress as Progress
import UI.Separator as Separator
import UI.Spinner as Spinner
import UI.Switch as Switch
import UI.ToggleGroup as ToggleGroup
import Url
import WhatsApp.AppState as AppState
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
import WhatsApp.Group as Group
import WhatsApp.Jid as Jid
import WhatsApp.Media as Media
import WhatsApp.Message as Message
import WhatsApp.Name as Name
import WhatsApp.Presence as Presence
import WhatsApp.Sync as Sync
import WhatsApp.Tools as Tools
import When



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
    , clock : When.Clock
    , whatsapp : WhatsApp
    , chat : Maybe String
    , draft : String
    , drafts : Dict.Dict String String -- of the chats that aren't open
    , mode : Mode
    , search : String
    , filter : Filter
    , limit : Int -- how many of the open chat's messages show, from the latest
    , details : Bool
    , edges : Edges
    , phone : String
    , name : String
    , edits : Int
    , ollama : OllamaChat
    , decide : Deciding
    }


{-| Which chats the list shows.
-}
type Filter
    = All
    | Unread
    | Groups
    | Archived


{-| Which ways the transcript on the page can still scroll. At its end, it
follows what arrives.
-}
type alias Edges =
    { start : Bool, end : Bool }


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


{-| The Ollama page: a chat with a model on the local server. `attached` waits
for the next prompt; `files` are those that went with earlier ones, each `at`
its prompt's place in the history, and the model knows them by their number in
this list. `saved` is the model picked last, by name, also in earlier visits. `sent` counts the requests sent, to give each reply's stream its
own id.
-}
type alias OllamaChat =
    { models : OllamaModels
    , saved : Maybe String
    , history : List Ollama.Chat.Message
    , prompt : String
    , attached : List Tools.Attached
    , files : List { at : Int, file : Tools.Attached }
    , think : Bool
    , sent : Int
    , turn : Turn
    }


{-| The server's chat models, listed when the page first opens, and the one
that speaks, if there is one.
-}
type OllamaModels
    = NotListed
    | Listing
    | Listed { all : List Ollama.Models.Model, selected : Ollama.Models.Model, speaker : Maybe Ollama.Models.Model }
    | NoModels
    | Unreachable Ollama.Client.Error


{-| The reply in progress: asked for (until TS hands over the stream's
`AbortController`), then arriving. Events for any other stream id are from
streams this page already finished with. A message the model wants to send
waits for the user's word, a voice message for its sound before that, and a
file it wants to open for the file, with the calls that came after it. A group
waits for the user's word, and then for WhatsApp to create it. `id` tells a
recording from one that was stopped.
-}
type Turn
    = Idle
    | Starting String
    | Arriving { id : String, controller : Json.Decode.Value, partial : Ollama.Chat.Answer }
    | Confirming { message : Tools.Message, rest : List Ollama.Chat.Call }
    | Recording { id : Int, jid : String, name : String, text : String, rest : List Ollama.Chat.Call }
    | Opening { entry : Chat.Entry, stage : Stage, rest : List Ollama.Chat.Call }
    | Gathering { group : Tools.NewGroup, rest : List Ollama.Chat.Call }
    | Creating { group : Tools.NewGroup, rest : List Ollama.Chat.Call }


{-| What a file still needs before a model can take it in: to get here, to be
decoded by the browser (video and audio), and its sound transcribed.
-}
type Stage
    = Downloading
    | Decoding
    | Transcribing InteropDefinitions.Decoded


{-| What sending does: the draft goes out as a new message or as a reply to
the message with that id, or our message with that id gets new text (the draft
waits meanwhile).
-}
type Mode
    = Writing
    | Replying String
    | Editing { id : String, text : String }


{-| The WhatsApp client and the JS resources it runs on: the IndexedDB
database it persists to and the `WebSocket` it talks over. Both are the JS
instances themselves, kept opaque and handed back to TypeScript.

The client is behind a function because Elm's debugger walks the whole model on
every message, except functions: with all the chats in it, that froze the page
while a reply streamed in.

-}
type WhatsApp
    = OpeningDatabase Client.Server Bytes.Bytes
    | ReadingDatabase Client.Server Bytes.Bytes Json.Decode.Value
    | Ready { db : Json.Decode.Value, client : () -> Client.Client, socket : Socket }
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
    | SelectAttachments (List String) -- the MIME types to choose from; none for any
    | ReadAttachments (List File.File)
    | ScrollToEnd MessageScroller.Behavior
    | MeasureTranscript
    | MarkPlace String -- a row's id
    | RestorePlace MessageScroller.Place
    | Focus String
    | Decide { pass : Int, index : Int, request : Ollama.Decision.Request Scenario.Result }
    | Transcribe { key : String, request : Ollama.Audio.Request }
    | Speak { id : Int, request : Ollama.Speech.Request }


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
            readFile file |> Task.perform LoadedFile

        Delay ms msg ->
            Task.perform (\_ -> msg) (Process.sleep ms)

        ListOllamaModels ->
            Ollama.Models.list ollamaServer GotOllamaModels

        SelectAttachments types ->
            File.Select.files types PickedAttachments

        ReadAttachments files ->
            Task.sequence (List.map readFile files) |> Task.perform LoadedAttachments

        ScrollToEnd behavior ->
            MessageScroller.scrollToEnd behavior transcript |> Task.attempt Arrived

        MeasureTranscript ->
            Browser.Dom.getViewportOf transcript |> Task.attempt Measured

        MarkPlace row ->
            MessageScroller.markPlace { viewport = transcript, message = row } |> Task.attempt Marked

        RestorePlace place ->
            MessageScroller.restorePlace place |> Task.attempt Arrived

        Focus field ->
            Browser.Dom.focus field |> Task.attempt Arrived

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

        Transcribe transcription ->
            Ollama.Audio.transcribe ollamaServer transcription.request (Transcribed transcription.key)

        Speak speech ->
            Ollama.Speech.speak ollamaServer speech.request (Spoke speech.id)


{-| Browsers leave the type of files they don't know empty.
-}
readFile : File.File -> Task.Task Never Tools.Attached
readFile file =
    File.toBytes file
        |> Task.map
            (\content ->
                { name = File.name file
                , mimetype =
                    if File.mime file == "" then
                        "application/octet-stream"

                    else
                        File.mime file
                , content = content
                }
            )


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
                , SendToJs (InteropDefinitions.ReadLocalStorage modelStorageKey)
                , SendToJs (InteropDefinitions.OpenDatabase { name = "ollapp.whatsapp" })
                , listing
                ]
            )

        Err error ->
            ( FailedToBoot error, NoEffect )


{-| The scrolling element of the page's transcript: a chat's, or Ollama's.
-}
transcript : String
transcript =
    "transcript"


{-| A transcript opens at its end.
-}
resting : Edges
resting =
    { start = False, end = False }


{-| How many messages a chat opens with, and how many more each time.
-}
page : Int
page =
    100


themeStorageKey : String
themeStorageKey =
    "ollapp.theme"


modelStorageKey : String
modelStorageKey =
    "ollapp.model"


initApp : Client.Server -> InteropDefinitions.Flags -> Url.Url -> App
initApp server flags url =
    { route = Route.fromUrl url
    , scheme = flags.scheme
    , theme = Theme.System
    , error = Nothing
    , clock = flags.clock
    , whatsapp = OpeningDatabase server flags.seed
    , chat = Nothing
    , draft = ""
    , drafts = Dict.empty
    , mode = Writing
    , search = ""
    , filter = All
    , limit = page
    , details = False
    , edges = resting
    , phone = ""
    , name = ""
    , edits = 0
    , ollama =
        { models = NotListed
        , saved = Nothing
        , history = []
        , prompt = ""
        , attached = []
        , files = []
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
    | Ticked Time.Posix
    | Scrolled Edges
    | Measured (Result Browser.Dom.Error Browser.Dom.Viewport)
    | Arrived (Result Browser.Dom.Error ()) -- scrolled or focused; not there any more is fine
    | ClickedScrollToEnd
    | ClickedEarlier String -- the id of the first row now
    | Marked (Result Browser.Dom.Error MessageScroller.Place)
    | ChangedSearch String
    | PickedFilter Filter
    | ToggledDetails
    | SelectedChat String
    | ClosedChat
    | ChangedDraft String
    | SentDraft
    | ClickedReply String
    | ClickedReaction String String
    | ClickedEdit String
    | ClickedDelete String
    | ClickedCancel
    | Fetched Client.Transfer (Result String Bytes.Bytes)
    | Transcribed String (Result Ollama.Client.Error String)
    | Spoke Int (Result Ollama.Client.Error Bytes.Bytes)
    | Resumed
    | ClickedAttach
    | PickedFile File.File
    | LoadedFile Tools.Attached
    | ClickedDownload Chat.Entry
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
    | ClickedAttachToPrompt
    | PickedAttachments File.File (List File.File)
    | LoadedAttachments (List Tools.Attached)
    | ClickedRemoveAttachment Int
    | SentPrompt
    | ClickedStop
    | ApprovedMessage
    | DeclinedMessage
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
            entered { app | route = Route.fromUrl url, edges = resting }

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
            streamed event app |> Tuple.mapSecond (\effect -> Batch [ effect, MeasureTranscript ])

        GotOllamaModels result ->
            let
                chat =
                    app.ollama

                isSaved model =
                    Just model.name == chat.saved

                models =
                    case result of
                        Ok all ->
                            -- Servers that don't report capabilities list none.
                            case List.filter (\model -> List.isEmpty model.capabilities || List.member Ollama.Models.Completion model.capabilities) all of
                                first :: rest ->
                                    Listed
                                        { all = first :: rest
                                        , selected = first :: rest |> List.filter isSaved |> List.head |> Maybe.withDefault first
                                        , speaker = all |> List.filter (\model -> List.member Ollama.Models.Speech model.capabilities && not model.remote) |> List.head
                                        }

                                [] ->
                                    NoModels

                        Err error ->
                            Unreachable error
            in
            if chat.saved /= Nothing && Result.map (List.any isSaved) result == Ok False then
                ( { app | ollama = { chat | models = models, saved = Nothing } }
                , SendToJs (InteropDefinitions.WriteLocalStorage { key = modelStorageKey, value = Nothing })
                )

            else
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
            case ( chat.models, chat.turn ) of
                ( Listed listed, Idle ) ->
                    case List.filter (\model -> model.name == name) listed.all of
                        model :: _ ->
                            ( { app | ollama = { chat | models = Listed { listed | selected = model }, saved = Just name } }
                            , SendToJs (InteropDefinitions.WriteLocalStorage { key = modelStorageKey, value = Just name })
                            )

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
            ( { app | ollama = { chat | prompt = prompt } }, MeasureTranscript )

        ClickedAttachToPrompt ->
            ( app
            , SelectAttachments
                (if readsWhatsApp app.ollama.models then
                    []

                 else
                    [ "image/*" ]
                )
            )

        PickedAttachments file files ->
            ( app, ReadAttachments (file :: files) )

        LoadedAttachments files ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | attached = chat.attached ++ files } }, NoEffect )

        ClickedRemoveAttachment index ->
            let
                chat =
                    app.ollama
            in
            ( { app | ollama = { chat | attached = List.take index chat.attached ++ List.drop (index + 1) chat.attached } }, NoEffect )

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
                            files =
                                usable chat.models chat.attached
                        in
                        ask
                            { app
                                | ollama =
                                    { chat
                                        | history =
                                            chat.history
                                                ++ [ Ollama.Chat.User
                                                        { content = chat.prompt
                                                        , images =
                                                            if List.member Ollama.Models.Vision selected.capabilities then
                                                                List.filter isPicture files |> List.map .content

                                                            else
                                                                []
                                                        }
                                                   ]
                                        , files = chat.files ++ List.map (\file -> { at = List.length chat.history, file = file }) files
                                        , prompt = ""
                                        , attached = []
                                    }
                            }
                            |> Tuple.mapSecond (\effect -> Batch [ effect, ScrollToEnd MessageScroller.Instant ])

                _ ->
                    ( app, NoEffect )

        ClickedStop ->
            case app.ollama.turn of
                Arriving { id, controller } ->
                    ( app, Ollama.Stream.abort (InteropDefinitions.StreamOllama >> SendToJs) { id = id, controller = controller } )

                Opening { rest } ->
                    ( stopped ("open_file" :: List.map .name rest) app, NoEffect )

                Recording { rest } ->
                    ( stopped ("send_message" :: List.map .name rest) app, NoEffect )

                Creating { rest } ->
                    ( app |> settled "create_group" (Err "Stopped before WhatsApp answered: the group may have been created.") |> stopped (List.map .name rest), NoEffect )

                _ ->
                    ( app, NoEffect )

        ApprovedMessage ->
            case ( app.ollama.turn, app.whatsapp ) of
                ( Confirming { message, rest }, Ready ready ) ->
                    if Client.status (ready.client ()) == Client.Online then
                        let
                            ( sent, effect ) =
                                step (deliver message) ready app
                        in
                        sent
                            |> settled (Tools.proposer message.content)
                                (Ok
                                    (case message.content of
                                        Tools.Written _ ->
                                            "Sent to " ++ message.name ++ "."

                                        Tools.Asked _ ->
                                            "Sent to " ++ message.name ++ "."

                                        _ ->
                                            -- Files still have to upload, which can fail: the chat shows it.
                                            "On its way to " ++ message.name ++ "."
                                    )
                                )
                            |> work rest
                            |> Tuple.mapSecond (\next -> Batch [ effect, next, MeasureTranscript ])

                    else
                        app |> settled (Tools.proposer message.content) (Err "Not sent: WhatsApp isn't connected.") |> work rest

                ( Gathering { group, rest }, Ready ready ) ->
                    if Client.status (ready.client ()) == Client.Online then
                        turned (Creating { group = group, rest = rest }) app
                            |> step (Client.createGroup { subject = group.name, members = group.members }) ready

                    else
                        app |> settled "create_group" (Err "Not created: WhatsApp isn't connected.") |> work rest

                _ ->
                    ( app, NoEffect )

        DeclinedMessage ->
            case app.ollama.turn of
                Confirming { message, rest } ->
                    app |> settled (Tools.proposer message.content) (Err "Not sent: declined.") |> work rest

                Gathering { rest } ->
                    app |> settled "create_group" (Err "Not created: declined.") |> work rest

                _ ->
                    ( app, NoEffect )

        ClickedNewChat ->
            let
                chat =
                    app.ollama
            in
            case chat.turn of
                Idle ->
                    ( { app | ollama = { chat | history = [], files = [], prompt = "", attached = [] } }, NoEffect )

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

            else if key == modelStorageKey then
                let
                    chat =
                        app.ollama
                in
                ( { app | ollama = { chat | saved = value } }, NoEffect )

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
                            run outs { db = db, client = \() -> client, socket = NoSocket } app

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
                    let
                        reading =
                            if app.route == Route.Home then
                                app.chat

                            else
                                Nothing

                        ( next, effect ) =
                            step (Client.received data >> attend (ready.client ()) reading) ready app |> gathered
                    in
                    if shownCount next == shownCount app then
                        ( next, effect )

                    else
                        ( next, Batch [ effect, MeasureTranscript ] )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.SocketClosed reason) ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.closed reason) { ready | socket = NoSocket } app |> gathered

                _ ->
                    ( app, NoEffect )

        ClickedLinkWhatsApp ->
            case app.whatsapp of
                Ready ready ->
                    step Client.link ready app

                _ ->
                    ( app, NoEffect )

        Ticked now ->
            let
                clock =
                    app.clock
            in
            ( { app | clock = { clock | now = now } }, NoEffect )

        Scrolled edges ->
            -- The same model while nothing changes, so that lazy views stay put.
            if edges == app.edges then
                ( app, NoEffect )

            else
                ( { app | edges = edges }, NoEffect )

        Measured (Ok { scene, viewport }) ->
            -- The browser keeps a transcript at its end, except while it is too short to scroll or
            -- when the composer grows into it.
            if not app.edges.end && scene.height - viewport.y - viewport.height > 4 then
                ( app, ScrollToEnd MessageScroller.Instant )

            else
                ( app, NoEffect )

        Measured (Err _) ->
            ( app, NoEffect )

        Arrived _ ->
            ( app, NoEffect )

        ClickedScrollToEnd ->
            ( app, ScrollToEnd MessageScroller.Smooth )

        ClickedEarlier row ->
            ( app, MarkPlace row )

        Marked place ->
            -- At the very top, the browser wouldn't keep the reader's place itself.
            ( { app | limit = app.limit + page }, place |> Result.map RestorePlace |> Result.withDefault NoEffect )

        ChangedSearch search ->
            ( { app | search = search }, NoEffect )

        PickedFilter filter ->
            ( { app | filter = filter }, NoEffect )

        ToggledDetails ->
            ( { app | details = not app.details }, NoEffect )

        SelectedChat jid ->
            case app.whatsapp of
                Ready ready ->
                    open (Just jid)
                        { app
                            | search =
                                -- A search that led to a new chat is over; one among the chats stays.
                                if Dict.member jid (Client.chats (ready.client ())) then
                                    app.search

                                else
                                    ""
                        }
                        |> step (Client.pause >> andThen (Client.read jid) >> andThen (Client.subscribe jid)) ready
                        |> Tuple.mapSecond (\effect -> Batch [ effect, Focus "draft" ])

                _ ->
                    ( app, NoEffect )

        ClosedChat ->
            case app.whatsapp of
                Ready ready ->
                    step Client.pause ready (open Nothing app)

                _ ->
                    ( app, NoEffect )

        ChangedDraft draft ->
            case ( app.whatsapp, app.chat, String.trim draft ) of
                ( Ready ready, Just chat, typed ) ->
                    let
                        written =
                            case app.mode of
                                Editing { id } ->
                                    { app | mode = Editing { id = id, text = draft } }

                                _ ->
                                    { app | draft = draft }
                    in
                    if typed == "" then
                        step Client.pause ready written
                            |> Tuple.mapSecond (\effect -> Batch [ effect, MeasureTranscript ])

                    else
                        -- "typing…" until 5 s pass without a keystroke
                        step (Client.compose chat) ready { written | edits = app.edits + 1 }
                            |> Tuple.mapSecond (\effect -> Batch [ effect, MeasureTranscript, Delay 5000 (StoppedTyping (app.edits + 1)) ])

                _ ->
                    ( app, NoEffect )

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
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just chat ) ->
                    let
                        send input said next =
                            -- Offline, the client would drop it: it stays in the composer.
                            if String.trim said == "" || Client.status (ready.client ()) /= Client.Online then
                                ( app, NoEffect )

                            else
                                step (input (String.trim said) >> andThen Client.pause) ready { next | mode = Writing }
                    in
                    case app.mode of
                        Writing ->
                            send (\said -> Client.sendText { chat = chat, text = said }) app.draft { app | draft = "" }
                                |> Tuple.mapSecond (\effect -> Batch [ effect, ScrollToEnd MessageScroller.Instant ])

                        Replying id ->
                            send (\said -> Client.sendReply { chat = chat, id = id, text = said }) app.draft { app | draft = "" }
                                |> Tuple.mapSecond (\effect -> Batch [ effect, ScrollToEnd MessageScroller.Instant ])

                        Editing { id, text } ->
                            send (\said -> Client.edit { chat = chat, id = id, text = said }) text app

                _ ->
                    ( app, NoEffect )

        ClickedReply id ->
            ( { app | mode = Replying id }, Batch [ Focus "draft", MeasureTranscript ] )

        ClickedReaction id emoji ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just chat ) ->
                    step (Client.react { chat = chat, id = id, emoji = emoji }) ready app

                _ ->
                    ( app, NoEffect )

        ClickedEdit id ->
            case ( app.whatsapp, app.chat ) of
                ( Ready { client }, Just chat ) ->
                    case Chat.messages chat (Client.chats (client ())) |> List.filter (\e -> e.id == id) of
                        entry :: _ ->
                            ( { app | mode = Editing { id = id, text = entry.text } }, Batch [ Focus "draft", MeasureTranscript ] )

                        [] ->
                            ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        ClickedDelete id ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just chat ) ->
                    step (Client.revoke { chat = chat, id = id })
                        ready
                        (case app.mode of
                            Writing ->
                                app

                            Replying replied ->
                                if replied == id then
                                    { app | mode = Writing }

                                else
                                    app

                            Editing edited ->
                                if edited.id == id then
                                    { app | mode = Writing }

                                else
                                    app
                        )

                _ ->
                    ( app, NoEffect )

        ClickedCancel ->
            ( { app | mode = Writing }, Focus "draft" )

        Fetched transfer result ->
            case app.whatsapp of
                Ready ready ->
                    let
                        ( arrived, effect ) =
                            step (Client.fetched transfer result) ready app
                    in
                    downloaded arrived |> Tuple.mapSecond (\next -> Batch [ effect, next ])

                _ ->
                    ( app, NoEffect )

        Spoke id result ->
            case ( app.ollama.turn, result ) of
                ( Recording recording, Ok pcm ) ->
                    if recording.id == id then
                        ( app, SendToJs (InteropDefinitions.EncodeVoice { id = id, pcm = pcm }) )

                    else
                        ( app, NoEffect )

                ( Recording _, Err error ) ->
                    unspoken id (ollamaError error) app

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.VoiceEncodeOk { id, packets, waveform }) ->
            case app.ollama.turn of
                Recording recording ->
                    if recording.id /= id then
                        ( app, NoEffect )

                    else if List.isEmpty packets then
                        unspoken id "the speech model made no sound." app

                    else
                        ( turned
                            (Confirming
                                { message =
                                    { jid = recording.jid
                                    , name = recording.name
                                    , content =
                                        Tools.Spoken
                                            { text = recording.text
                                            , audio = Ogg.opus packets
                                            , voice = { seconds = ceiling (toFloat (List.length packets) / 50), waveform = waveform }
                                            }
                                    }
                                , rest = recording.rest
                                }
                            )
                            app
                        , MeasureTranscript
                        )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.VoiceEncodeErr { id, error }) ->
            unspoken id ("the browser can't encode it: " ++ error) app

        GotToElm (InteropDefinitions.MediaDecodeOk { key, media }) ->
            decoded key (Ok media) app

        GotToElm (InteropDefinitions.MediaDecodeErr { key, error }) ->
            decoded key (Err error) app

        Transcribed key result ->
            case app.ollama.turn of
                Opening { entry, stage, rest } ->
                    case ( stage, Media.key entry == key ) of
                        ( Transcribing media, True ) ->
                            (case result of
                                Ok said ->
                                    opened media (Just said) [] app

                                Err error ->
                                    opened media Nothing [ "Its sound couldn't be transcribed: " ++ ollamaError error ] app
                            )
                                |> work rest

                        _ ->
                            ( app, NoEffect )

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
                    step (Client.sendMedia { chat = chat, name = file.name, mimetype = file.mimetype, content = file.content, caption = Nothing, voice = Nothing }) ready app
                        |> Tuple.mapSecond (\effect -> Batch [ effect, ScrollToEnd MessageScroller.Instant ])

                _ ->
                    ( app, NoEffect )

        ClickedDownload entry ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.download entry) ready app

                _ ->
                    ( app, NoEffect )

        ModifiedChat jid modification ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.modify jid modification) ready app

                _ ->
                    ( app, NoEffect )

        TimerElapsed which ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.elapsed which) ready app |> gathered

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
                    , value = Just (Theme.toString preference)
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
runs its scenario, the first time. Coming back to an open chat reads what
arrived in it.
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

        ( Route.Home, _ ) ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just jid ) ->
                    step (Client.read jid >> andThen (Client.subscribe jid)) ready app

                _ ->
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


{-| Asks the selected model for what comes next in the conversation, with the
WhatsApp tools if it may use them.
-}
ask : App -> ( App, Effect )
ask app =
    let
        chat =
            app.ollama

        id =
            String.fromInt (chat.sent + 1)
    in
    case chat.models of
        Listed { selected } ->
            let
                request =
                    if readsWhatsApp chat.models then
                        let
                            plain =
                                Ollama.Chat.request selected.name (Ollama.Chat.System (Tools.system app.clock) :: List.indexedMap (numbered chat.files) chat.history)
                        in
                        { plain | tools = Tools.all }

                    else
                        Ollama.Chat.request selected.name chat.history
            in
            ( { app | ollama = { chat | sent = chat.sent + 1, turn = Starting id } }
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


{-| Runs the model's tool calls in order, then asks it what comes next. One
that writes to somebody stops there until the user decides.
-}
work : List Ollama.Chat.Call -> App -> ( App, Effect )
work calls app =
    case calls of
        call :: rest ->
            let
                whatsapp =
                    case app.whatsapp of
                        Ready { client } ->
                            Ok (client ())

                        Unavailable reason ->
                            Err ("WhatsApp is unavailable: " ++ reason)

                        _ ->
                            Err "The chats are still loading. Try again in a moment."
            in
            case Tools.run app.clock (List.map .file app.ollama.files) whatsapp call of
                Tools.Answered content ->
                    work rest (returned { name = call.name, content = content, images = [] } app)

                Tools.Opened entry ->
                    case app.whatsapp of
                        Ready ready ->
                            let
                                ( asked, effect ) =
                                    step (Client.download entry) ready (turned (Opening { entry = entry, stage = Downloading, rest = rest }) app)
                            in
                            downloaded asked |> Tuple.mapSecond (\next -> Batch [ effect, next ])

                        _ ->
                            ( app, NoEffect )

                Tools.Proposed message ->
                    ( turned (Confirming { message = message, rest = rest }) app, NoEffect )

                Tools.Grouped group ->
                    ( turned (Gathering { group = group, rest = rest }) app, NoEffect )

                Tools.Dictated { jid, name, text } ->
                    let
                        id =
                            app.ollama.sent

                        refused reason =
                            app |> settled "send_message" (Err ("Not sent: " ++ reason)) |> work rest
                    in
                    case ( speaker app.ollama.models, Ollama.Speech.input text ) of
                        ( Just model, Ok input ) ->
                            ( turned (Recording { id = id, jid = jid, name = name, text = text, rest = rest }) app
                            , Speak { id = id, request = { model = model.name, input = input, voice = Nothing, format = Ollama.Speech.Pcm } }
                            )

                        ( Nothing, _ ) ->
                            refused "there is no speech model on the user's Ollama. They could install one, such as phonon:multilingual."

                        ( _, Err Ollama.Speech.TooLong ) ->
                            refused "a voice message can say 4096 characters at most."

                        ( _, Err Ollama.Speech.Blank ) ->
                            refused "there is nothing to say."

        [] ->
            ask app


{-| A prompt with the files that came with it, by the numbers `send_message`
takes.
-}
numbered : List { at : Int, file : Tools.Attached } -> Int -> Ollama.Chat.Message -> Ollama.Chat.Message
numbered files at message =
    let
        mine =
            List.indexedMap Tuple.pair files |> List.filter (\( _, file ) -> file.at == at)
    in
    case ( message, mine ) of
        ( Ollama.Chat.User user, _ :: _ ) ->
            Ollama.Chat.User
                { user
                    | content =
                        user.content
                            ++ "\n\n[Attached files: "
                            ++ String.join ", " (List.map (\( index, { file } ) -> String.fromInt (index + 1) ++ ". " ++ file.name ++ " (" ++ file.mimetype ++ ")") mine)
                            ++ "]"
                }

        _ ->
            message


{-| The attachments that are of use to the selected model: any file if it can
send them, pictures if it sees.
-}
usable : OllamaModels -> List Tools.Attached -> List Tools.Attached
usable models files =
    if readsWhatsApp models then
        files

    else if sees models then
        List.filter isPicture files

    else
        []


isPicture : Tools.Attached -> Bool
isPicture file =
    Media.kindOf file.mimetype == Message.Image


sees : OllamaModels -> Bool
sees models =
    case models of
        Listed { selected } ->
            List.member Ollama.Models.Vision selected.capabilities

        _ ->
            False


speaker : OllamaModels -> Maybe Ollama.Models.Model
speaker models =
    case models of
        Listed available ->
            available.speaker

        _ ->
            Nothing


{-| Sends what the user approved. Text that comes with files is the caption of
the first that can have one, or else a message before them.
-}
deliver : Tools.Message -> Client.Client -> ( Client.Client, List Client.Out )
deliver { jid, content } client =
    let
        write text =
            Client.sendText { chat = jid, text = text }

        enclose note file =
            Client.sendMedia { chat = jid, name = file.name, mimetype = file.mimetype, content = file.content, caption = note, voice = Nothing }

        sends =
            case content of
                Tools.Written text ->
                    [ write text ]

                Tools.Spoken { audio, voice } ->
                    [ Client.sendMedia { chat = jid, name = "", mimetype = "audio/ogg; codecs=opus", content = audio, caption = Nothing, voice = Just voice } ]

                Tools.Asked { question, options, multiple } ->
                    [ Client.sendPoll { chat = jid, question = question, options = options, multiple = multiple } ]

                Tools.Enclosed { files, text } ->
                    case ( List.partition (\file -> Media.kindOf file.mimetype == Message.Audio) files, text ) of
                        ( ( audios, first :: others ), Just _ ) ->
                            enclose text first :: List.map (enclose Nothing) (others ++ audios)

                        ( ( audios, [] ), Just words ) ->
                            write words :: List.map (enclose Nothing) audios

                        ( _, Nothing ) ->
                            List.map (enclose Nothing) files
    in
    List.foldl (\send ( sender, outs ) -> send sender |> Tuple.mapSecond ((++) outs)) ( client, [] ) sends


{-| The voice message being recorded can't be had.
-}
unspoken : Int -> String -> App -> ( App, Effect )
unspoken id reason app =
    case app.ollama.turn of
        Recording recording ->
            if recording.id == id then
                app |> settled "send_message" (Err ("Not sent, it couldn't be recorded: " ++ reason)) |> work recording.rest

            else
                ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| Ends the turn, answering the calls that were left: ones without an answer
would confuse the model.
-}
stopped : List String -> App -> App
stopped calls app =
    List.foldl (\name -> returned { name = name, content = Tools.report (Err "Stopped by the user."), images = [] }) app calls
        |> turned Idle


{-| Goes on once WhatsApp created the group the model asked for, or didn't.
-}
gathered : ( App, Effect ) -> ( App, Effect )
gathered ( app, effect ) =
    case ( app.ollama.turn, app.whatsapp ) of
        ( Creating { group, rest }, Ready { client } ) ->
            let
                done result =
                    app |> settled "create_group" result |> work rest |> Tuple.mapSecond (\next -> Batch [ effect, next, MeasureTranscript ])
            in
            case Client.creation (client ()) of
                Just Client.Requested ->
                    ( app, effect )

                Just (Client.Created { refused }) ->
                    let
                        ( left, added ) =
                            List.partition (\member -> List.any (\address -> List.member address [ member.jid, member.phone ]) (List.map Name.user refused)) group.members

                        names =
                            List.map .name >> String.join ", "
                    in
                    done
                        (Ok
                            ("Created the group "
                                ++ group.name
                                ++ (if List.isEmpty added then
                                        "."

                                    else
                                        " with " ++ names added ++ "."
                                   )
                                ++ (if List.isEmpty left then
                                        ""

                                    else
                                        " WhatsApp didn't let you add " ++ names left ++ ": they may only join by invitation."
                                   )
                            )
                        )

                Just (Client.Rejected reason) ->
                    done (Err ("Not created: " ++ reason))

                Nothing ->
                    done (Err "The connection was lost before WhatsApp answered: the group may have been created.")

        _ ->
            ( app, effect )


{-| Goes on with the file being opened once it is here, or can't be had.
-}
downloaded : App -> ( App, Effect )
downloaded app =
    case ( app.ollama.turn, app.whatsapp ) of
        ( Opening ({ entry, rest } as opening), Ready { client } ) ->
            case ( opening.stage, Client.attachment entry (client ()) ) of
                ( Downloading, Just { media, content } ) ->
                    case content of
                        Media.Ready file ->
                            if media.kind == Message.Video || media.kind == Message.Audio then
                                ( turned (Opening { opening | stage = Decoding }) app
                                , SendToJs (InteropDefinitions.DecodeMedia { key = Media.key entry, video = media.kind == Message.Video, data = file })
                                )

                            else
                                sighted [ file ] { images = [], seconds = Nothing, transcript = Nothing, notes = [] } app |> work rest

                        Media.Failed reason ->
                            unopened ("The file couldn't be downloaded: " ++ reason ++ ". WhatsApp doesn't keep old files forever.") app |> work rest

                        _ ->
                            ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| The browser decoded a video or an audio, or couldn't: its sound, if any,
goes to a model that can listen.
-}
decoded : String -> Result String InteropDefinitions.Decoded -> App -> ( App, Effect )
decoded key result app =
    case app.ollama.turn of
        Opening ({ entry, rest } as opening) ->
            case ( opening.stage == Decoding && Media.key entry == key, result ) of
                ( True, Ok media ) ->
                    case ( media.audio, listener app.ollama.models ) of
                        ( Just audio, Just model ) ->
                            ( turned (Opening { opening | stage = Transcribing media }) app
                            , Transcribe { key = key, request = { model = model.name, audio = audio, language = Nothing, prompt = Nothing, temperature = Nothing } }
                            )

                        ( Just _, Nothing ) ->
                            opened media Nothing [ "Its sound couldn't be transcribed: none of the user's local models can listen. They could install one that takes audio, such as gemma4." ] app |> work rest

                        ( Nothing, _ ) ->
                            opened media Nothing [ "There is nothing to hear in it." ] app |> work rest

                ( True, Err error ) ->
                    unopened ("The browser can't play this file: " ++ error) app |> work rest

                ( False, _ ) ->
                    ( app, NoEffect )

        _ ->
            ( app, NoEffect )


opened : InteropDefinitions.Decoded -> Maybe String -> List String -> App -> App
opened media said notes =
    sighted media.frames { images = [], seconds = Just media.seconds, transcript = said, notes = notes }


{-| Hands the model a file, with its pictures if the model can see.
-}
sighted : List Bytes.Bytes -> Tools.File -> App -> App
sighted pictures file app =
    let
        given =
            if sees app.ollama.models || List.isEmpty pictures then
                { file | images = pictures }

            else
                { file | notes = file.notes ++ [ "You can't see pictures. The user could pick a model with vision." ] }
    in
    returned { name = "open_file", content = Tools.opened given, images = given.images } app


unopened : String -> App -> App
unopened reason =
    returned { name = "open_file", content = Tools.report (Err reason), images = [] }


{-| The model that transcribes: the selected one if it can listen, or else
another on the user's machine.
-}
listener : OllamaModels -> Maybe Ollama.Models.Model
listener models =
    case models of
        Listed { all, selected } ->
            (selected :: all)
                |> List.filter (\model -> List.member Ollama.Models.Audio model.capabilities && not model.remote)
                |> List.head

        _ ->
            Nothing


turned : Turn -> App -> App
turned turn app =
    let
        chat =
            app.ollama
    in
    { app | ollama = { chat | turn = turn } }


returned : { name : String, content : String, images : List Bytes.Bytes } -> App -> App
returned result app =
    let
        chat =
            app.ollama
    in
    { app | ollama = { chat | history = chat.history ++ [ Ollama.Chat.ToolResult result ] } }


{-| What became of the message that waited for the user's word, for the tool
that wrote it.
-}
settled : String -> Result String String -> App -> App
settled tool result =
    returned { name = tool, content = Tools.report result, images = [] }


{-| Whether the selected model gets the WhatsApp tools: it has to know how to
call them, and to run on the user's own machine. What they return goes to the
model, and messages aren't for Ollama's cloud.
-}
readsWhatsApp : OllamaModels -> Bool
readsWhatsApp models =
    case models of
        Listed { selected } ->
            List.member Ollama.Models.Tools selected.capabilities && not selected.remote

        _ ->
            False


{-| Fold an event of the reply's stream in. A finished reply joins the
history; so does what arrived of a stopped or failed one. When the model calls
tools, what they find goes back to it, until it answers.
-}
streamed : Ollama.Stream.Event -> App -> ( App, Effect )
streamed event app =
    let
        chat =
            app.ollama

        -- Calls nobody will answer would confuse the model later.
        finish answer error =
            ( { app
                | ollama =
                    { chat
                        | history =
                            if String.isEmpty answer.content && String.isEmpty answer.thinking then
                                chat.history

                            else
                                chat.history ++ [ Ollama.Chat.Assistant { answer | calls = [] } ]
                        , turn = Idle
                    }
                , error =
                    case error of
                        Just failure ->
                            Just (OllamaFailed failure)

                        Nothing ->
                            app.error
              }
            , NoEffect
            )

        progressed replying progress =
            case progress of
                Ollama.Chat.Streaming partial ->
                    ( { app | ollama = { chat | turn = Arriving { replying | partial = partial } } }, NoEffect )

                Ollama.Chat.Finished reply ->
                    if List.isEmpty reply.message.calls || not (readsWhatsApp chat.models) then
                        finish reply.message Nothing

                    else
                        work reply.message.calls { app | ollama = { chat | history = chat.history ++ [ Ollama.Chat.Assistant reply.message ] } }

                Ollama.Chat.Failed failed ->
                    finish failed.partial (Just failed.error)
    in
    case ( event, chat.turn ) of
        ( Ollama.Stream.Started { id, controller }, Starting current ) ->
            if id == current then
                ( { app | ollama = { chat | turn = Arriving { id = id, controller = controller, partial = nothing } } }, NoEffect )

            else
                ( app, NoEffect )

        ( Ollama.Stream.Line { id, line }, Arriving replying ) ->
            if id == replying.id then
                progressed replying (Ollama.Chat.step line (Ollama.Chat.Streaming replying.partial))

            else
                ( app, NoEffect )

        ( Ollama.Stream.Ended { id }, Arriving replying ) ->
            if id == replying.id then
                progressed replying (Ollama.Chat.end (Ollama.Chat.Streaming replying.partial))

            else
                ( app, NoEffect )

        ( Ollama.Stream.Aborted { id }, Arriving replying ) ->
            if id == replying.id then
                finish replying.partial Nothing

            else
                ( app, NoEffect )

        ( Ollama.Stream.Failed { id, error }, Starting current ) ->
            if id == current then
                finish nothing (Just error)

            else
                ( app, NoEffect )

        ( Ollama.Stream.Failed { id, error }, Arriving replying ) ->
            if id == replying.id then
                finish replying.partial (Just error)

            else
                ( app, NoEffect )

        _ ->
            ( app, NoEffect )


nothing : Ollama.Chat.Answer
nothing =
    { content = "", thinking = "", calls = [] }


{-| Opens a chat at its latest messages, with the draft it was left with. The
open one's is put away.
-}
open : Maybe String -> App -> App
open chat app =
    let
        drafts =
            case app.chat of
                Just left ->
                    if String.trim app.draft == "" then
                        Dict.remove left app.drafts

                    else
                        Dict.insert left app.draft app.drafts

                Nothing ->
                    app.drafts
    in
    { app
        | chat = chat
        , draft = chat |> Maybe.andThen (\jid -> Dict.get jid drafts) |> Maybe.withDefault ""
        , drafts = drafts
        , mode = Writing
        , limit = page
        , edges =
            if chat == app.chat then
                app.edges

            else
                resting
    }


{-| How many messages the open chat has.
-}
shownCount : App -> Int
shownCount app =
    case ( app.whatsapp, app.chat ) of
        ( Ready { client }, Just jid ) ->
            Dict.get jid (Client.chats (client ())) |> Maybe.map Dict.size |> Maybe.withDefault 0

        _ ->
            0


{-| Feeds an input to the client and carries out what it asks for.
-}
step : (Client.Client -> ( Client.Client, List Client.Out )) -> { db : Json.Decode.Value, client : () -> Client.Client, socket : Socket } -> App -> ( App, Effect )
step input ready app =
    let
        ( client, outs ) =
            input (ready.client ())
    in
    run outs { ready | client = \() -> client } app


{-| Then, with a chat open, reads what arrived in it straight away, and once
(back) online asks for its presence, which a new connection doesn't send.
-}
attend : Client.Client -> Maybe String -> ( Client.Client, List Client.Out ) -> ( Client.Client, List Client.Out )
attend before chat ( client, outs ) =
    case chat of
        Just jid ->
            ( client, outs )
                |> andThen (Client.read jid)
                |> andThen
                    (if Client.status client == Client.Online && Client.status before /= Client.Online then
                        Client.subscribe jid

                     else
                        \same -> ( same, [] )
                    )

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
run : List Client.Out -> { db : Json.Decode.Value, client : () -> Client.Client, socket : Socket } -> App -> ( App, Effect )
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

                -- "Today" and the times in the list move on.
                , Time.every 60000 Ticked
                , case app.whatsapp of
                    Ready { client } ->
                        -- Only the timer the client needs, so messages only
                        -- happen when something is due.
                        case Client.timer (client ()) of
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


{-| A rail of pages, and the page: a row of full-height panes that scroll on
their own.
-}
viewApp : App -> Html Msg
viewApp app =
    div
        [ classList [ ( "dark", Theme.resolve app.scheme app.theme == Theme.Dark ) ] ]
        [ div [ class "grid h-dvh grid-cols-[3.25rem_minmax(0,1fr)] overflow-hidden bg-background text-[13px] text-foreground antialiased" ]
            [ viewRail app
            , main_ [ class "relative flex min-h-0 min-w-0" ] (viewPage app)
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
    div [ class "fixed inset-x-4 bottom-4 z-50 mx-auto max-w-lg text-foreground" ]
        [ Alert.new
            |> Alert.destructive
            |> Alert.icon (icon Phosphor.warningCircle)
            |> Alert.title [ text summary ]
            |> Alert.description [ span [ class "break-words" ] [ text details ] ]
            |> Alert.action
                (Button.new
                    |> Button.text "Dismiss"
                    |> Button.outline
                    |> Button.extraSmall
                    |> Button.toHtml [ onClick DismissedError ]
                )
            |> Alert.toHtml [ class "pr-22! shadow-lg" ]
        ]


icon : Phosphor.Icon -> Html msg
icon glyph =
    glyph Phosphor.Regular |> Phosphor.toHtml []


{-| An icon outside a component that sizes it.
-}
glyphOf : Phosphor.IconWeight -> String -> Phosphor.Icon -> Html msg
glyphOf weight size glyph =
    glyph weight |> Phosphor.toHtml [ Svg.Attributes.class ("shrink-0 " ++ size) ]


iconButton : String -> Phosphor.Icon -> List (Attribute msg) -> Html msg
iconButton name glyph attrs =
    Button.new
        |> Button.icon (icon glyph)
        |> Button.label name
        |> Button.ghost
        |> Button.small
        |> Button.toHtml attrs


viewRail : App -> Html Msg
viewRail app =
    let
        link route name glyph =
            Button.new
                |> Button.icon
                    (glyphOf
                        (if route == app.route then
                            Phosphor.Fill

                         else
                            Phosphor.Regular
                        )
                        "size-5"
                        glyph
                    )
                |> Button.label name
                |> Button.ghost
                |> Button.large
                |> Button.toAnchor
                    [ Route.href route
                    , attribute "aria-current"
                        (if route == app.route then
                            "page"

                         else
                            "false"
                        )
                    , class "text-muted-foreground aria-[current=page]:bg-primary/15 aria-[current=page]:text-primary"
                    ]
    in
    nav [ attribute "aria-label" "Pages", class "flex flex-col items-center gap-1 border-r bg-sidebar py-1.5" ]
        [ div [ class "relative" ]
            [ link Route.Home "Chats" Phosphor.chatsCircle
            , case app.whatsapp of
                Ready { client } ->
                    Html.Lazy.lazy viewUnread (client ())

                _ ->
                    text ""
            ]
        , link Route.Ollama "Ollama" Phosphor.robot
        , link Route.Decide "Decide" Phosphor.scales
        , div [ class "mt-auto flex flex-col items-center gap-1" ]
            [ link Route.About "About" Phosphor.info
            , viewThemePicker app.theme
            , case app.whatsapp of
                Ready { client } ->
                    viewProfile (client ()) app.name

                _ ->
                    text ""
            ]
        ]


{-| How many messages wait in chats that are neither archived nor muted.
-}
viewUnread : Client.Client -> Html msg
viewUnread client =
    let
        count =
            Chat.summaries (Client.chats client)
                |> List.filter
                    (\{ jid } ->
                        let
                            settings =
                                Sync.settings jid (Client.appState client)
                        in
                        not settings.archived && settings.muted == Sync.Unmuted
                    )
                |> List.map .unread
                |> List.sum
    in
    if count == 0 then
        text ""

    else
        span
            [ attribute "aria-label" "Unread messages"
            , class "pointer-events-none absolute -top-0.5 -right-1 flex h-4 min-w-4 items-center justify-center rounded-full bg-primary px-1 text-[10px] font-semibold text-primary-foreground tabular-nums ring-2 ring-sidebar"
            ]
            [ text
                (if count > 99 then
                    "99+"

                 else
                    String.fromInt count
                )
            ]


viewThemePicker : Theme.Preference -> Html Msg
viewThemePicker current =
    let
        glyph preference =
            case preference of
                Theme.Fixed Theme.Light ->
                    Phosphor.sun

                Theme.Fixed Theme.Dark ->
                    Phosphor.moon

                Theme.System ->
                    Phosphor.monitor
    in
    DropdownMenu.new
        |> DropdownMenu.id "theme"
        |> DropdownMenu.trigger
            (attribute "aria-label" "Theme"
                :: title "Theme"
                :: class "size-9! text-muted-foreground"
                :: Button.toAttributes
                    (Button.new
                        |> Button.ghost
                        |> Button.large
                    )
            )
            [ glyphOf Phosphor.Regular "size-5" (glyph current) ]
        |> DropdownMenu.content
            (List.map
                (\preference ->
                    DropdownMenu.radioItem (preference == current)
                        [ onClick (PickedTheme preference) ]
                        [ icon (glyph preference), text (Theme.toString preference) ]
                )
                Theme.all
            )
        |> DropdownMenu.right
        |> DropdownMenu.alignEnd
        |> DropdownMenu.toHtml []


{-| Who we are to our contacts, and how the connection is doing.
-}
viewProfile : Client.Client -> String -> Html Msg
viewProfile client name =
    case Client.linkedTo client of
        Just account ->
            let
                shown =
                    Maybe.withDefault (Name.address client account.jid) account.name

                ( status, dot ) =
                    case Client.status client of
                        Client.Online ->
                            ( "Online as " ++ shown, "bg-primary!" )

                        Client.Busy label ->
                            ( label, "bg-muted-foreground!" )

                        Client.Failed reason ->
                            ( reason, "bg-destructive!" )

                        _ ->
                            ( "Offline", "bg-muted-foreground!" )
            in
            Popover.new
                |> Popover.id "profile"
                |> Popover.trigger
                    [ attribute "aria-label" "Your profile"
                    , title "Your profile"
                    , class "mt-1 rounded-full outline-none focus-visible:ring-3 focus-visible:ring-ring/50"
                    ]
                    [ avatar account.jid shown
                        |> Avatar.badge [ class dot ] []
                        |> Avatar.toHtml []
                    ]
                |> Popover.title [ text status ]
                |> Popover.content
                    [ form [ onSubmit SavedName, class "flex gap-2" ]
                        [ Input.view [ id "name", attribute "aria-label" "Your name", placeholder "Your name", autocomplete False, value name, onInput ChangedName ]
                        , Button.new
                            |> Button.text "Set name"
                            |> Button.toHtml [ type_ "submit" ]
                        ]
                    ]
                |> Popover.right
                |> Popover.alignEnd
                |> Popover.toHtml []

        Nothing ->
            text ""


viewPage : App -> List (Html Msg)
viewPage app =
    case app.route of
        Route.Home ->
            viewWhatsApp app

        Route.About ->
            [ Empty.new
                |> Empty.icon (icon Phosphor.chatsCircle)
                |> Empty.title [ text "ollapp" ]
                |> Empty.description [ text "A WhatsApp Web client written in Elm, with chats and decisions from your local Ollama. Built with elmcn, Vite, elm-ts-interop and Tailwind, run with Bun." ]
                |> Empty.toHtml []
            ]

        Route.Ollama ->
            viewOllama app.whatsapp app.ollama app.edges

        Route.Decide ->
            viewDecide app.decide

        Route.NotFound ->
            [ Empty.new
                |> Empty.icon (icon Phosphor.warningCircle)
                |> Empty.title [ text "Page not found" ]
                |> Empty.content
                    [ Button.new
                        |> Button.text "Back to your chats"
                        |> Button.toAnchor [ Route.href Route.Home ]
                    ]
                |> Empty.toHtml []
            ]


{-| The bar on top of a pane.
-}
viewBar : List (Html msg) -> Html msg
viewBar =
    header [ class "flex h-12 shrink-0 items-center gap-2 border-b bg-background px-3" ]


viewWaiting : String -> Html msg
viewWaiting label =
    Empty.new
        |> Empty.media [ Spinner.view [ class "size-5 text-muted-foreground" ] ]
        |> Empty.title [ text label ]
        |> Empty.toHtml []



-- VIEW: WHATSAPP


viewWhatsApp : App -> List (Html Msg)
viewWhatsApp app =
    case app.whatsapp of
        OpeningDatabase _ _ ->
            [ viewWaiting "Loading your chats…" ]

        ReadingDatabase _ _ _ ->
            [ viewWaiting "Loading your chats…" ]

        Unavailable reason ->
            [ Empty.new
                |> Empty.icon (icon Phosphor.warningCircle)
                |> Empty.title [ text "WhatsApp is unavailable" ]
                |> Empty.description [ text reason ]
                |> Empty.toHtml []
            ]

        Ready ready ->
            let
                client =
                    ready.client ()
            in
            case Client.linkedTo client of
                Just _ ->
                    Html.Lazy.lazy6 viewChats client app.search app.filter app.chat app.drafts app.clock
                        :: (case app.chat of
                                Just jid ->
                                    [ section [ class "flex min-w-0 flex-1 flex-col bg-wallpaper" ]
                                        [ Html.Lazy.lazy4 viewChatBar client jid app.details app.clock

                                        -- Another chat is another transcript, opened at its end.
                                        , Html.Keyed.node "div"
                                            [ class "min-h-0 flex-1" ]
                                            [ ( jid, Html.Lazy.lazy5 viewTranscript client jid app.limit app.edges app.clock ) ]
                                        , viewComposer client jid app.mode app.draft
                                        ]
                                    , if app.details then
                                        Html.Lazy.lazy3 viewDetails client jid app.clock

                                      else
                                        text ""
                                    ]

                                Nothing ->
                                    [ Empty.new
                                        |> Empty.icon (icon Phosphor.chatCircleText)
                                        |> Empty.title [ text "Pick a chat" ]
                                        |> Empty.description [ text "Or search for a contact or a phone number to start one." ]
                                        |> Empty.toHtml [ class "rounded-none! bg-wallpaper max-md:hidden" ]
                                    ]
                           )

                Nothing ->
                    [ viewLinking (Client.status client) app.phone ]


{-| Linking a phone, by QR or with a code.
-}
viewLinking : Client.Status -> String -> Html Msg
viewLinking status phone =
    let
        link label =
            Button.new
                |> Button.text label
                |> Button.startIcon (icon Phosphor.qrCode)
                |> Button.large
                |> Button.toHtml [ onClick ClickedLinkWhatsApp ]

        byPhone =
            form [ onSubmit RequestedCode, class "flex w-full max-w-sm gap-2" ]
                [ Input.view [ id "phone", attribute "aria-label" "Your phone number", type_ "tel", placeholder "Your phone number", value phone, onInput ChangedPhone ]
                , Button.new
                    |> Button.text "Link with phone number"
                    |> Button.outline
                    |> Button.toHtml [ type_ "submit" ]
                ]

        content =
            case status of
                Client.Busy label ->
                    [ viewWaiting label ]

                Client.ShowQr data ->
                    [ case QRCode.fromString data of
                        Ok qr ->
                            div [ id "qr", class "rounded-lg bg-white p-3 ring-1 ring-border [&_svg]:size-60" ] [ QRCode.toSvg [] qr ]

                        Err _ ->
                            p [] [ text "Couldn't draw the QR code." ]
                    , p [ class "text-muted-foreground" ] [ text "WhatsApp → Settings → Linked devices → Link a device" ]
                    ]

                Client.ShowCode code ->
                    [ p [ id "pairing-code", class "rounded-lg bg-muted px-6 py-4 font-mono text-4xl tracking-widest" ] [ text (String.left 4 code ++ "-" ++ String.dropLeft 4 code) ]
                    , p [ class "max-w-sm text-muted-foreground" ] [ text "Enter this code on your phone: WhatsApp → Settings → Linked devices → Link a device → Link with phone number instead" ]
                    ]

                Client.Failed reason ->
                    [ Alert.new
                        |> Alert.destructive
                        |> Alert.icon (icon Phosphor.warningCircle)
                        |> Alert.title [ text reason ]
                        |> Alert.toHtml [ class "w-auto!" ]
                    , link "Try again"
                    , byPhone
                    ]

                _ ->
                    [ link "Link WhatsApp"
                    , byPhone
                    ]
    in
    div [ class "grid flex-1 place-content-center bg-wallpaper p-4" ]
        [ Card.new
            |> Card.title [ text "Link a device" ]
            |> Card.description [ text "ollapp connects to your account like WhatsApp Web does. Your keys and messages stay in this browser." ]
            |> Card.content [ class "grid justify-items-center gap-4 py-4 text-center" ] content
            |> Card.toHtml [ class "w-full max-w-lg" ]
        ]


{-| How the connection is doing, unless all is well: the chats stay readable.
-}
viewConnection : Client.Status -> Html Msg
viewConnection status =
    case status of
        Client.Busy label ->
            div [ attribute "role" "status", class "flex items-center gap-2 border-b bg-muted px-3 py-1.5 text-xs text-muted-foreground" ]
                [ Spinner.view [ class "size-3!" ], text label ]

        Client.Failed reason ->
            div [ attribute "role" "alert", class "flex items-center gap-2 border-b bg-destructive/10 px-3 py-1.5 text-xs text-destructive" ]
                [ glyphOf Phosphor.Regular "size-4" Phosphor.warningCircle
                , span [ class "min-w-0 flex-1" ] [ text reason ]
                , Button.new
                    |> Button.text "Try again"
                    |> Button.outline
                    |> Button.extraSmall
                    |> Button.toHtml [ onClick ClickedLinkWhatsApp, class "text-foreground" ]
                ]

        _ ->
            text ""


{-| The chat list: search, filters, the chats (pinned ones first), and, when
searching, the contacts and phone number to start a chat with.
-}
viewChats : Client.Client -> String -> Filter -> Maybe String -> Dict.Dict String String -> When.Clock -> Html Msg
viewChats client search filter open_ drafts clock =
    let
        sync =
            Client.appState client

        chats =
            Chat.summaries (Client.chats client)
                |> List.map (\summary -> { summary = summary, name = Name.chat client summary.jid summary.name, settings = Sync.settings summary.jid sync })

        query =
            String.toLower (String.trim search)

        digits =
            String.filter Char.isDigit search

        found jid name =
            String.contains query (String.toLower name) || (String.length digits > 2 && String.contains digits jid)

        isUnread { summary, settings } =
            summary.unread > 0 || settings.unread

        ( archived, inbox ) =
            List.partition (.settings >> .archived) chats

        unread =
            List.filter isUnread inbox

        ( pinned, rest ) =
            List.partition (\chat -> chat.settings.pinned /= Nothing)
                (case filter of
                    All ->
                        if query == "" then
                            inbox

                        else
                            chats

                    Unread ->
                        unread

                    Groups ->
                        List.filter (.summary >> .jid >> Jid.isGroup) inbox

                    Archived ->
                        archived
                )

        shown =
            (List.sortBy (\chat -> negate (Maybe.withDefault 0 chat.settings.pinned)) pinned ++ rest)
                |> List.filter (\chat -> found (Sync.person chat.summary.jid sync) chat.name)

        people byJid =
            Dict.keys byJid |> List.map (\jid -> Sync.person jid sync) |> Set.fromList

        others =
            if query == "" then
                []

            else
                -- A contact may be there by LID and by number, and so may their chat.
                Set.diff (people sync.contacts) (people (Client.chats client))
                    |> Set.toList
                    |> List.filterMap (\jid -> Sync.contact jid sync |> Maybe.map (Tuple.pair jid))
                    |> List.filter (\( jid, name ) -> found jid name)
                    |> List.sortBy (Tuple.second >> String.toLower)
                    |> List.take 50

        -- A whole phone number, however it is written.
        number =
            if String.length digits > 6 && String.all (\c -> Char.isDigit c || String.contains (String.fromChar c) " +-()./") search then
                [ digits ]

            else
                []

        heading label =
            li [ class "px-3 pt-3 pb-1 text-xs font-medium text-muted-foreground" ] [ text label ]

        startRow jid name detail visual =
            li []
                [ Html.button [ type_ "button", onClick (SelectedChat jid), class rowClass ]
                    [ visual
                    , span [ class "grid min-w-0 flex-1 grid-cols-1 leading-tight" ]
                        [ span [ class "truncate font-medium" ] [ text name ]
                        , span [ class "truncate text-xs text-muted-foreground" ] [ text detail ]
                        ]
                    ]
                ]

        counted label list =
            if List.isEmpty list then
                label

            else
                label ++ " (" ++ String.fromInt (List.length list) ++ ")"
    in
    aside
        [ attribute "aria-label" "Chats"
        , class "flex w-80 shrink-0 flex-col border-r bg-background max-md:w-full max-md:border-r-0"
        , classList [ ( "max-md:hidden", open_ /= Nothing ) ]
        ]
        [ viewConnection (Client.status client)
        , div [ class "grid gap-2 px-2 pt-2 pb-1.5" ]
            [ InputGroup.view []
                [ InputGroup.input
                    [ id "search"
                    , attribute "aria-label" "Search or start a chat"
                    , placeholder "Search or start a chat"
                    , autocomplete False
                    , value search
                    , onInput ChangedSearch
                    , class "text-[13px]!"
                    ]
                , InputGroup.start [] [ icon Phosphor.magnifyingGlass ]
                , InputGroup.end []
                    (if search == "" then
                        []

                     else
                        [ InputGroup.button
                            |> Button.icon (icon Phosphor.x)
                            |> Button.label "Clear search"
                            |> Button.toHtml [ onClick (ChangedSearch "") ]
                        ]
                    )
                ]
            , ToggleGroup.new
                |> ToggleGroup.onToggle PickedFilter
                |> ToggleGroup.pressed [ filter ]
                |> ToggleGroup.small
                |> ToggleGroup.spacing 1
                |> ToggleGroup.items
                    [ ToggleGroup.item All [ text "All" ]
                    , ToggleGroup.item Unread [ text (counted "Unread" unread) ]
                    , ToggleGroup.item Groups [ text "Groups" ]
                    , ToggleGroup.item Archived [ text (counted "Archived" archived) ]
                    ]
                |> ToggleGroup.toHtml
                    [ attribute "aria-label" "Filter chats"
                    , class "[&_button]:h-6 [&_button]:px-2 [&_button]:text-xs [&_button]:text-muted-foreground [&_[aria-pressed=true]]:bg-primary/15 [&_[aria-pressed=true]]:text-primary"
                    ]
            ]
        , ul [ id "chats", class "min-h-0 flex-1 scrollbar-thin overflow-y-auto pb-2" ]
            (List.map (\chat -> viewSummary client clock (open_ == Just chat.summary.jid) (Dict.get chat.summary.jid drafts) chat) shown
                ++ (if List.isEmpty others then
                        []

                    else
                        heading "Contacts"
                            :: List.map (\( jid, name ) -> startRow jid name (Name.address client jid) (avatar jid name |> Avatar.toHtml [ class "size-9!" ])) others
                   )
                ++ List.map
                    (\phone ->
                        startRow (phone ++ "@" ++ Jid.server)
                            ("Message +" ++ phone)
                            "Start a chat with this number"
                            (span [ class "grid size-9 shrink-0 place-items-center rounded-full bg-primary text-primary-foreground" ] [ glyphOf Phosphor.Regular "size-4" Phosphor.paperPlaneRight ])
                    )
                    number
                ++ (if List.isEmpty shown && List.isEmpty others && List.isEmpty number then
                        [ li [ class "px-6 py-10 text-center text-muted-foreground" ]
                            [ text
                                (if query /= "" then
                                    "Nothing matches “" ++ String.trim search ++ "”"

                                 else
                                    case filter of
                                        All ->
                                            "No chats yet. They show up here as messages arrive."

                                        Unread ->
                                            "You're all caught up"

                                        Groups ->
                                            "No groups yet"

                                        Archived ->
                                            "No archived chats"
                                )
                            ]
                        ]

                    else
                        []
                   )
            )
        ]


rowClass : String
rowClass =
    "flex w-full items-center gap-2.5 px-3 py-1.5 text-left outline-none hover:bg-muted focus-visible:bg-muted aria-[current=true]:bg-accent"


{-| A chat in the list: its name and latest message, when that was, and its
pinned, muted and unread badges (a dot when it was marked unread).
-}
viewSummary : Client.Client -> When.Clock -> Bool -> Maybe String -> { summary : Chat.Summary, name : String, settings : Sync.Settings } -> Html Msg
viewSummary client clock current draft { summary, name, settings } =
    let
        last =
            summary.last

        waiting =
            summary.unread > 0 || settings.unread

        badge label glyph on =
            if on then
                span [ attribute "role" "img", attribute "aria-label" label, title label, class "text-muted-foreground" ] [ glyphOf Phosphor.Fill "size-3.5" glyph ]

            else
                text ""

        author =
            if Jid.isGroup summary.jid && not last.fromMe && last.kind /= Chat.Info then
                Name.author client last ++ ": "

            else
                ""
    in
    li []
        [ Html.button
            [ type_ "button"
            , onClick (SelectedChat summary.jid)
            , attribute "aria-current" (boolString current)
            , class rowClass
            ]
            [ avatar summary.jid name |> Avatar.toHtml [ class "size-9!" ]
            , span [ class "grid min-w-0 flex-1 grid-cols-1 leading-[1.15rem]" ]
                [ span [ class "flex items-baseline gap-2" ]
                    [ span [ class "min-w-0 flex-1 truncate font-medium" ] [ text name ]
                    , span
                        [ class "shrink-0 text-[11px] tabular-nums"
                        , classList [ ( "font-medium text-primary", waiting ), ( "text-muted-foreground", not waiting ) ]
                        ]
                        [ text (When.brief clock last.timestamp) ]
                    ]
                , span [ class "flex items-center gap-1 text-xs text-muted-foreground" ]
                    [ span [ class "flex min-w-0 flex-1 items-center gap-1" ]
                        (case ( draft, Client.presence summary.jid client ) of
                            ( _, Just Presence.Composing ) ->
                                [ span [ class "truncate text-primary" ] [ text "typing…" ] ]

                            ( Just unsent, _ ) ->
                                [ span [ class "text-primary" ] [ text "Draft:" ], span [ class "truncate" ] [ text unsent ] ]

                            ( Nothing, _ ) ->
                                [ if last.fromMe && last.kind /= Chat.Info && last.revision /= Chat.Deleted then
                                    span [ attribute "aria-hidden" "true" ] [ Tuple.second (ticks last.status) ]

                                  else
                                    text ""
                                , viewGist (gist client last |> Tuple.mapSecond ((++) author))
                                ]
                        )
                    , badge "Muted" Phosphor.bellSlash (settings.muted /= Sync.Unmuted)
                    , badge "Pinned" Phosphor.pushPin (settings.pinned /= Nothing)
                    , if summary.unread > 0 then
                        span
                            [ attribute "aria-label" "Unread"
                            , class "flex h-4 min-w-4 shrink-0 items-center justify-center rounded-full px-1 text-[10px] font-semibold tabular-nums"
                            , class
                                (if settings.muted == Sync.Unmuted then
                                    "bg-primary text-primary-foreground"

                                 else
                                    "bg-muted-foreground text-background"
                                )
                            ]
                            [ text (String.fromInt summary.unread) ]

                      else if settings.unread then
                        span [ attribute "role" "img", attribute "aria-label" "Unread", class "size-2.5 shrink-0 rounded-full bg-primary" ] []

                      else
                        text ""
                    ]
                ]
            ]
        ]


{-| What a message amounts to on one line: its text, or its file's caption or
name, or a poll's question, after an icon.
-}
gist : Client.Client -> Chat.Entry -> ( Maybe Phosphor.Icon, String )
gist client entry =
    case ( entry.revision, Client.attachment entry client ) of
        ( Chat.Deleted, _ ) ->
            ( Just Phosphor.prohibit, entry.text )

        ( _, Just { media } ) ->
            let
                ( glyph, label ) =
                    case media.kind of
                        Message.Image ->
                            ( Phosphor.image, "Photo" )

                        Message.Video ->
                            ( Phosphor.videoCamera, "Video" )

                        Message.Audio ->
                            ( Phosphor.microphone, "Audio" )

                        Message.Document ->
                            ( Phosphor.file, "Document" )

                        Message.Sticker ->
                            ( Phosphor.sticker, "Sticker" )
            in
            ( Just glyph, caption entry media |> Maybe.map (Name.mentions client) |> orElse media.name |> Maybe.withDefault label )

        ( _, Nothing ) ->
            case entry.kind of
                Chat.Poll _ _ ->
                    ( Just Phosphor.chartBarHorizontal, Name.mentions client entry.text )

                Chat.Info ->
                    ( Nothing, Name.notice client entry.text )

                Chat.Said ->
                    ( Nothing, Name.mentions client entry.text )


viewGist : ( Maybe Phosphor.Icon, String ) -> Html msg
viewGist ( glyph, said ) =
    span [ class "flex min-w-0 items-center gap-1" ]
        [ glyph |> Maybe.map (glyphOf Phosphor.Regular "size-3.5") |> Maybe.withDefault (text "")
        , span [ class "truncate" ] [ text said ]
        ]


{-| An edit of a file's caption is the entry's text.
-}
caption : Chat.Entry -> Message.MediaMessage -> Maybe String
caption entry media =
    if entry.revision == Chat.Edited then
        Just entry.text

    else
        media.caption


{-| The open chat: who it is with, whether they are online, typing, or when
they were last seen (a group's members), and what we can do with it. Pin,
archive, mute and mark read change the phone and every other device too.
-}
viewChatBar : Client.Client -> String -> Bool -> When.Clock -> Html Msg
viewChatBar client jid detailed clock =
    let
        sync =
            Client.appState client

        settings =
            Sync.settings jid sync

        chats =
            Client.chats client

        name =
            Name.chat client jid (Name.push jid chats)

        last =
            Sync.last jid chats

        action label glyph modification =
            iconButton label glyph [ onClick (ModifiedChat jid modification), disabled (Client.status client /= Client.Online), class "text-muted-foreground" ]
    in
    viewBar
        [ iconButton "Back to chats" Phosphor.caretLeft [ onClick ClosedChat, class "-ml-1.5 md:hidden" ]
        , avatar jid name |> Avatar.toHtml []
        , div [ class "grid min-w-0 flex-1 grid-cols-1 leading-tight" ]
            [ h2 [ class "truncate text-sm font-medium" ] [ text name ]
            , case ( Client.groupInfo jid client, Client.presence jid client ) of
                ( _, Just Presence.Composing ) ->
                    p [ class "text-xs text-primary" ] [ text "typing…" ]

                ( Just group, _ ) ->
                    p [ class "truncate text-xs text-muted-foreground" ]
                        [ text (String.join ", " (List.map (Name.member client) group.participants)) ]

                ( Nothing, Just Presence.Available ) ->
                    p [ class "text-xs text-muted-foreground" ] [ text "online" ]

                ( Nothing, Just (Presence.Unavailable (Just seconds)) ) ->
                    p [ class "truncate text-xs text-muted-foreground" ] [ text ("last seen " ++ When.seen clock seconds) ]

                _ ->
                    text ""
            ]
        , case sync.own of
            -- without an app-state key, changes can't be published
            Just _ ->
                div [ class "flex" ]
                    [ if settings.pinned == Nothing then
                        action "Pin" Phosphor.pushPin (AppState.PinChat True)

                      else
                        action "Unpin" Phosphor.pushPinSlash (AppState.PinChat False)
                    , if settings.muted == Sync.Unmuted then
                        action "Mute" Phosphor.bellSlash (AppState.MuteChat { muted = True, until = Nothing })

                      else
                        action "Unmute" Phosphor.bell (AppState.MuteChat { muted = False, until = Nothing })
                    , if settings.archived then
                        action "Unarchive" Phosphor.tray (AppState.ArchiveChat { archived = False, last = last })

                      else
                        action "Archive" Phosphor.archive (AppState.ArchiveChat { archived = True, last = last })
                    , if settings.unread then
                        action "Mark read" Phosphor.envelopeOpen (AppState.MarkChatRead { read = True, last = last })

                      else
                        action "Mark unread" Phosphor.envelopeSimple (AppState.MarkChatRead { read = False, last = last })
                    ]

            Nothing ->
                text ""
        , iconButton "Chat details"
            Phosphor.sidebarSimple
            [ onClick ToggledDetails
            , attribute "aria-expanded" (boolString detailed)
            , class "text-muted-foreground [&_svg]:-scale-x-100"
            ]
        ]


{-| The open chat's latest `limit` messages, by day. Messages someone sent in
a row sit together under their name. `limit` keeps the transcript short enough
to lay out every row, and not guess at the height of those off screen, so the
scrollbar is true and the reader's place holds.
-}
viewTranscript : Client.Client -> String -> Int -> Edges -> When.Clock -> Html Msg
viewTranscript client jid limit edges clock =
    let
        entries =
            Chat.messages jid (Client.chats client)

        hidden =
            List.length entries - limit

        shown =
            List.drop hidden entries

        textOf id =
            entries |> List.filter (\entry -> entry.id == id) |> List.head |> Maybe.map (gist client >> Tuple.second)

        rows previous entry =
            let
                newDay =
                    previous |> Maybe.map (\before -> not (When.sameDay clock before.timestamp entry.timestamp)) |> Maybe.withDefault True

                opens =
                    case previous of
                        Just before ->
                            newDay || before.kind == Chat.Info || before.timer /= Nothing || before.sender /= entry.sender || before.fromMe /= entry.fromMe || entry.timestamp - before.timestamp > 300

                        Nothing ->
                            True
            in
            (if newDay then
                [ viewNote ("day-" ++ String.replace " " "-" (When.day clock entry.timestamp)) (When.day clock entry.timestamp) ]

             else
                []
            )
                ++ [ viewEntry client clock textOf opens entry ]
    in
    MessageScroller.new
        |> MessageScroller.id transcript
        |> MessageScroller.padding "0.5rem 4%"
        |> MessageScroller.gap "0px"
        |> MessageScroller.items [ class "[&_[data-slot=message-scroller-item]]:[content-visibility:visible]!" ]
            ((if hidden > 0 then
                [ MessageScroller.item "earlier"
                    [ class "flex justify-center py-1" ]
                    [ Button.new
                        |> Button.text ("Show earlier messages (" ++ String.fromInt hidden ++ ")")
                        |> Button.outline
                        |> Button.extraSmall
                        |> Button.rounded
                        |> Button.toHtml [ onClick (ClickedEarlier (List.head shown |> Maybe.map (.id >> (++) "message-") |> Maybe.withDefault "")) ]
                    ]
                ]

              else
                []
             )
                ++ List.concat (List.map2 rows (Nothing :: List.map Just shown) shown)
            )
        |> MessageScroller.endButton ClickedScrollToEnd
        |> MessageScroller.onScroll Scrolled
        |> MessageScroller.scrollable edges
        |> MessageScroller.toHtml []


{-| A line about the chat: a day, someone joining, a disappearing-messages
timer.
-}
viewNote : String -> String -> MessageScroller.Item msg
viewNote key note =
    MessageScroller.item key
        [ class "flex justify-center py-1.5" ]
        [ span [ class "rounded-md bg-bubble px-2 py-0.5 text-center text-[11px] text-muted-foreground shadow-xs" ] [ text note ] ]


{-| A message: who wrote it in a group (when it `opens` a run of theirs), the
one it quotes (its text, or ours when the reply didn't carry it), its file,
what it says, how far ours got, the reactions to it and, on hover, what we can
do with it.
-}
viewEntry : Client.Client -> When.Clock -> (String -> Maybe String) -> Bool -> Chat.Entry -> MessageScroller.Item Msg
viewEntry client clock textOf opens entry =
    let
        key =
            "message-" ++ entry.id

        inGroup =
            Jid.isGroup entry.chat

        author =
            Name.author client entry

        attachment =
            Client.attachment entry client

        deleted =
            entry.revision == Chat.Deleted

        said =
            case attachment of
                Just { media } ->
                    Maybe.withDefault "" (caption entry media)

                Nothing ->
                    entry.text

        counts =
            Dict.values entry.reactions
                |> List.foldl (\emoji -> Dict.update emoji (Maybe.withDefault 0 >> (+) 1 >> Just)) Dict.empty
                |> Dict.toList

        ( status, mark ) =
            ticks entry.status

        bubble =
            div
                [ class "max-w-[min(65%,42rem)] min-w-0 rounded-lg px-2 py-1 leading-[1.15rem] shadow-xs"
                , classList
                    [ ( "bg-bubble-own", entry.fromMe )
                    , ( "bg-bubble", not entry.fromMe )
                    , ( "rounded-tr-none", opens && entry.fromMe )
                    , ( "rounded-tl-none", opens && not entry.fromMe )
                    ]
                ]
                [ if inGroup && opens && not entry.fromMe then
                    p [ class ("truncate text-xs font-medium " ++ Tuple.second (tint entry.sender)) ] [ text author ]

                  else
                    text ""
                , case entry.quote of
                    Just quote ->
                        div [ class "my-0.5 rounded-md border-l-3 border-primary bg-foreground/5 px-2 py-1 text-xs" ]
                            [ case quote.sender of
                                Just sender ->
                                    p [ class "truncate font-medium text-primary" ] [ text (Name.person client sender) ]

                                Nothing ->
                                    text ""
                            , p [ class "line-clamp-2 break-words text-foreground/70" ] [ text (quote.text |> Maybe.map (Name.mentions client) |> orElse (textOf quote.id) |> Maybe.withDefault "…") ]
                            ]

                    Nothing ->
                        text ""
                , if deleted then
                    text ""

                  else
                    attachment |> Maybe.map (viewAttachment entry) |> Maybe.withDefault (text "")
                , p [ class "flow-root break-words whitespace-pre-wrap" ]
                    ((if deleted then
                        [ span [ class "text-foreground/60 italic" ] [ text entry.text ] ]

                      else
                        linked (Name.mentions client said)
                     )
                        ++ [ span [ class "relative top-0.5 float-right ml-2 flex h-4 items-center gap-1 text-[10px] text-foreground/60 tabular-nums select-none" ]
                                [ if Sync.starred entry (Client.appState client) then
                                    span [ attribute "role" "img", attribute "aria-label" "Starred", title "Starred" ] [ glyphOf Phosphor.Fill "size-3" Phosphor.star ]

                                  else
                                    text ""
                                , if entry.revision == Chat.Edited then
                                    span [] [ text "edited" ]

                                  else
                                    text ""
                                , span [ title (When.seen clock entry.timestamp) ] [ text (When.time clock entry.timestamp) ]
                                , if entry.fromMe && not deleted then
                                    span [ attribute "role" "img", attribute "aria-label" status, title status ] [ mark ]

                                  else
                                    text ""
                                ]
                           ]
                    )
                , case ( entry.kind, deleted ) of
                    ( Chat.Poll poll votes, False ) ->
                        viewVotes client poll votes

                    _ ->
                        text ""
                , if List.isEmpty counts then
                    text ""

                  else
                    div [ attribute "aria-label" "Reactions", class "flex flex-wrap gap-1 pt-0.5 pb-0.5" ]
                        (List.map
                            (\( emoji, count ) ->
                                span [ class "flex h-5 items-center rounded-full border bg-background px-1.5 text-xs tabular-nums" ]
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
                ]

        actions =
            if deleted || Client.status client /= Client.Online then
                text ""

            else
                viewActions client entry
    in
    case ( entry.kind, entry.timer ) of
        ( Chat.Info, _ ) ->
            viewNote key (Name.notice client entry.text)

        ( _, Just _ ) ->
            viewNote key entry.text

        ( _, Nothing ) ->
            MessageScroller.item key
                [ class "group/row flex items-start gap-1.5"
                , classList [ ( "justify-end", entry.fromMe ), ( "pt-2", opens ), ( "pt-0.5", not opens ) ]
                ]
                (if entry.fromMe then
                    [ actions, bubble ]

                 else if inGroup then
                    [ if opens then
                        avatar entry.sender author |> Avatar.small |> Avatar.toHtml []

                      else
                        span [ class "w-6 shrink-0" ] []
                    , bubble
                    , actions
                    ]

                 else
                    [ bubble, actions ]
                )


{-| The answers of a poll with who picked each.
-}
viewVotes : Client.Client -> Message.Poll -> Dict.Dict String Chat.Vote -> Html msg
viewVotes client poll votes =
    let
        tally option =
            let
                voters =
                    Name.voters client votes option

                count =
                    List.length voters
            in
            [ Progress.new (100 * toFloat count / toFloat (max 1 (Dict.size votes)))
                |> Progress.label [ text (String.join ", " voters) ]
                |> Progress.formatValue (always (String.fromInt count))
                |> Progress.toHtml [ class "gap-x-2! gap-y-0.5! [&>span:first-child]:min-w-0 [&>span:first-child]:flex-1 [&>span]:text-xs! [&>span]:text-foreground/60! [&>span]:font-normal! [&_[data-slot=progress-track]]:bg-foreground/10!" ]
            ]
    in
    viewOptions tally poll


{-| The answers of a poll, each with what goes `under` it, and how many to
pick.
-}
viewOptions : (String -> List (Html msg)) -> { a | options : List String, multiple : Bool } -> Html msg
viewOptions under { options, multiple } =
    let
        ( hint, glyph ) =
            if multiple then
                ( "Select one or more", Phosphor.square )

            else
                ( "Select one", Phosphor.circle )
    in
    div [ class "grid min-w-48 gap-1 pb-1" ]
        [ p [ class "text-xs text-foreground/60" ] [ text hint ]
        , ul [ attribute "aria-label" "Options", class "grid gap-1" ]
            (List.map
                (\option ->
                    li [ class "flex items-start gap-1.5" ]
                        [ glyphOf Phosphor.Regular "mt-0.5 size-3.5 shrink-0 text-foreground/60" glyph
                        , div [ class "min-w-0 flex-1 break-words" ] (text option :: under option)
                        ]
                )
                options
            )
        ]


{-| What we can do with a message; it shows on hover, and when one of its
buttons has the focus.
-}
viewActions : Client.Client -> Chat.Entry -> Html Msg
viewActions client entry =
    let
        mine =
            Client.linkedTo client
                |> Maybe.andThen (\account -> Dict.get (Name.user account.jid) entry.reactions)

        button label content msg =
            Button.new
                |> Button.icon content
                |> Button.label label
                |> Button.ghost
                |> Button.extraSmall
                |> Button.toHtml [ onClick msg ]

        react emoji =
            if mine == Just emoji then
                button ("Remove " ++ emoji) (span [ class "rounded bg-primary/25 px-0.5 text-xs" ] [ text emoji ]) (ClickedReaction entry.id "")

            else
                button ("React " ++ emoji) (span [ class "text-xs" ] [ text emoji ]) (ClickedReaction entry.id emoji)
    in
    div [ class "flex shrink-0 items-center rounded-md border bg-background opacity-0 shadow-xs group-hover/row:opacity-100 focus-within:opacity-100 has-popover-open:opacity-100" ]
        (List.map react [ "👍", "❤️", "😂", "🙏" ]
            ++ [ button "Reply" (icon Phosphor.arrowBendUpLeft) (ClickedReply entry.id) ]
            ++ (if entry.fromMe then
                    [ DropdownMenu.new
                        |> DropdownMenu.id ("more-" ++ entry.id)
                        |> DropdownMenu.trigger
                            (attribute "aria-label" "More"
                                :: title "More"
                                :: class "w-6 px-0!"
                                :: Button.toAttributes
                                    (Button.new
                                        |> Button.ghost
                                        |> Button.extraSmall
                                    )
                            )
                            [ icon Phosphor.dotsThreeVertical ]
                        |> DropdownMenu.content
                            ((case entry.kind of
                                Chat.Poll _ _ ->
                                    -- WhatsApp has no edits for polls.
                                    []

                                _ ->
                                    [ DropdownMenu.item [ onClick (ClickedEdit entry.id) ] [ icon Phosphor.pencilSimple, text "Edit" ]
                                    , DropdownMenu.separator
                                    ]
                             )
                                ++ [ DropdownMenu.item [ onClick (ClickedDelete entry.id) ] [ icon Phosphor.trash, text "Delete for everyone" ]
                                        |> DropdownMenu.destructive
                                   ]
                            )
                        |> DropdownMenu.alignEnd
                        |> DropdownMenu.toHtml [ class "w-44" ]
                    ]

                else
                    []
               )
        )


{-| The words of a message, with its web addresses as links.
-}
linked : String -> List (Html msg)
linked said =
    let
        plain string nodes =
            if string == "" then
                nodes

            else
                text string :: nodes

        -- The punctuation after an address is the sentence's.
        split end url =
            if String.contains (String.right 1 url) ".,;:!?)'\"" then
                split (String.right 1 url ++ end) (String.dropRight 1 url)

            else
                ( url, end )

        add token ( before, nodes ) =
            if String.startsWith "https://" token || String.startsWith "http://" token then
                let
                    ( url, end ) =
                        split "" token
                in
                ( end
                , a [ href url, target "_blank", rel "noopener noreferrer", class "break-all text-tick underline-offset-2 hover:underline" ] [ text url ]
                    :: plain before nodes
                )

            else
                ( before ++ token, nodes )
    in
    String.lines said
        |> List.map (String.split " " >> List.intersperse " ")
        |> List.intersperse [ "\n" ]
        |> List.concat
        |> List.foldl add ( "", [] )
        |> (\( rest, nodes ) -> List.reverse (plain rest nodes))


{-| How far a message of ours got, in words and as ticks: one for sent, two
for delivered, blue once read (or played).
-}
ticks : Chat.Status -> ( String, Html msg )
ticks status =
    let
        mark color glyph =
            glyphOf Phosphor.Bold ("size-3.5 " ++ color) glyph
    in
    case status of
        Chat.Pending ->
            ( "Pending", mark "" Phosphor.clock )

        Chat.Sent ->
            ( "Sent", mark "" Phosphor.check )

        Chat.Delivered ->
            ( "Delivered", mark "" Phosphor.checks )

        Chat.Read ->
            ( "Read", mark "text-tick" Phosphor.checks )

        Chat.Played ->
            ( "Played", mark "text-tick" Phosphor.checks )

        Chat.Failed ->
            ( "Failed", mark "text-destructive" Phosphor.warningCircle )


dataUrl : String -> Bytes.Bytes -> String
dataUrl mimetype bytes =
    "data:" ++ mimetype ++ ";base64," ++ Base64.fromBytes bytes


{-| The file once it is here (images and stickers inline, players for audio
and video, a download link for documents), else its thumbnail and a button
to fetch it.
-}
viewAttachment : Chat.Entry -> Media.Attachment -> Html Msg
viewAttachment entry attachment =
    let
        media =
            attachment.media

        mimetype =
            Maybe.withDefault
                (case media.kind of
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
                media.mimetype

        name =
            Maybe.withDefault
                (case media.kind of
                    Message.Image ->
                        "Photo"

                    Message.Video ->
                        "Video"

                    Message.Audio ->
                        "Audio"

                    Message.Document ->
                        "Document"

                    Message.Sticker ->
                        "Sticker"
                )
                media.name

        file =
            Attachment.new
                |> Attachment.title name
                |> Attachment.icon
                    (icon
                        (case media.kind of
                            Message.Image ->
                                Phosphor.image

                            Message.Video ->
                                Phosphor.videoCamera

                            Message.Audio ->
                                Phosphor.microphone

                            Message.Document ->
                                Phosphor.fileText

                            Message.Sticker ->
                                Phosphor.sticker
                        )
                    )
                |> Attachment.small

        fetch label =
            Button.new
                |> Button.text label
                |> Button.secondary
                |> Button.extraSmall
                |> Button.startIcon (icon Phosphor.downloadSimple)
                |> Button.toHtml [ onClick (ClickedDownload entry) ]

        withThumbnail content =
            case media.thumbnail of
                Just bytes ->
                    div [ class "grid w-64 max-w-full gap-1" ]
                        [ img [ src (dataUrl "image/jpeg" bytes), alt "Thumbnail", class "max-h-64 w-full rounded-md object-cover blur-xs" ] []
                        , content
                        ]

                Nothing ->
                    content
    in
    div [ class "py-0.5" ]
        [ case attachment.content of
            Media.Ready bytes ->
                case media.kind of
                    Message.Image ->
                        img [ src (dataUrl mimetype bytes), alt (Maybe.withDefault "Photo" (caption entry media)), class "max-h-64 max-w-full rounded-md" ] []

                    Message.Sticker ->
                        img [ src (dataUrl mimetype bytes), alt "Sticker", class "size-32" ] []

                    Message.Video ->
                        video [ src (dataUrl mimetype bytes), controls True, class "max-h-64 max-w-full rounded-md" ] []

                    Message.Audio ->
                        audio [ src (dataUrl mimetype bytes), controls True, class "h-9 w-64 max-w-full" ] []

                    Message.Document ->
                        file
                            |> Attachment.description (mimetype ++ " · click to save")
                            |> Attachment.link [ href (dataUrl mimetype bytes), download (Maybe.withDefault "file" media.name), attribute "aria-label" ("Save " ++ name) ]
                            |> Attachment.toHtml []

            Media.Remote ->
                file
                    |> Attachment.description mimetype
                    |> Attachment.actions [ fetch "Download" ]
                    |> Attachment.toHtml []
                    |> withThumbnail

            Media.Downloading ->
                file
                    |> Attachment.description "Downloading…"
                    |> Attachment.processing
                    |> Attachment.toHtml []
                    |> withThumbnail

            Media.Failed reason ->
                file
                    |> Attachment.description ("Couldn't get the file: " ++ reason)
                    |> Attachment.error
                    |> Attachment.actions [ fetch "Try again" ]
                    |> Attachment.toHtml []
                    |> withThumbnail
        ]


{-| Enter sends and Shift+Enter breaks the line (an Enter that picks from an
input method's candidates does neither). Escape goes back to a new message.
-}
viewComposer : Client.Client -> String -> Mode -> String -> Html Msg
viewComposer client jid mode draft =
    let
        online =
            Client.status client == Client.Online

        ( strip, written, send ) =
            case mode of
                Writing ->
                    ( Nothing, draft, ( "Send", Phosphor.paperPlaneRight ) )

                Replying id ->
                    ( Chat.get jid id (Client.chats client)
                        |> Maybe.map
                            (\entry ->
                                ( "Replying to "
                                    ++ (if entry.fromMe then
                                            "yourself"

                                        else
                                            Name.author client entry
                                       )
                                , gist client entry
                                )
                            )
                    , draft
                    , ( "Send", Phosphor.paperPlaneRight )
                    )

                Editing { id, text } ->
                    ( Just ( "Editing message", Chat.get jid id (Client.chats client) |> Maybe.map (gist client) |> Maybe.withDefault ( Nothing, "" ) )
                    , text
                    , ( "Save", Phosphor.check )
                    )
    in
    form [ onSubmit SentDraft, class "grid shrink-0 gap-1.5 border-t bg-background p-2" ]
        [ case strip of
            Just ( label, original ) ->
                div [ class "flex items-center gap-2 rounded-md border-l-3 border-primary bg-muted py-1 pr-1 pl-2 text-xs" ]
                    [ div [ class "grid min-w-0 flex-1 grid-cols-1 leading-tight" ]
                        [ span [ class "font-medium text-primary" ] [ text label ]
                        , span [ class "text-muted-foreground" ] [ viewGist original ]
                        ]
                    , Button.new
                        |> Button.icon (icon Phosphor.x)
                        |> Button.label "Cancel"
                        |> Button.ghost
                        |> Button.extraSmall
                        |> Button.toHtml [ onClick ClickedCancel ]
                    ]

            Nothing ->
                text ""
        , InputGroup.view [ class "items-end! ring-0!" ]
            [ InputGroup.textarea
                [ id "draft"
                , attribute "aria-label" "Message"
                , placeholder "Message"
                , rows 1
                , value written
                , onInput ChangedDraft
                , onKey SentDraft
                    (if mode == Writing then
                        Nothing

                     else
                        Just ClickedCancel
                    )
                , class "max-h-40 min-h-8! scrollbar-thin overflow-y-auto py-1.5! text-[13px]!"
                ]
            , InputGroup.start [ class "py-1!" ]
                [ InputGroup.button
                    |> Button.icon (icon Phosphor.paperclip)
                    |> Button.label "Attach"
                    |> Button.toHtml [ onClick ClickedAttach, disabled (not online), class "[&_svg]:size-4!" ]
                ]
            , InputGroup.end [ class "py-1!" ]
                [ InputGroup.button
                    |> Button.icon (icon (Tuple.second send))
                    |> Button.label (Tuple.first send)
                    |> Button.toHtml [ type_ "submit", disabled (not online || String.trim written == ""), class "bg-primary! text-primary-foreground!" ]
                ]
            ]
        ]


onKey : msg -> Maybe msg -> Attribute msg
onKey enter escape =
    Html.Events.preventDefaultOn "keydown"
        (Json.Decode.map3 (\key shift composing -> ( key, shift || composing ))
            (Json.Decode.field "key" Json.Decode.string)
            (Json.Decode.field "shiftKey" Json.Decode.bool)
            (Json.Decode.field "isComposing" Json.Decode.bool)
            |> Json.Decode.andThen
                (\pressed ->
                    case ( pressed, escape ) of
                        ( ( "Enter", False ), _ ) ->
                            Json.Decode.succeed ( enter, True )

                        ( ( "Escape", False ), Just msg ) ->
                            Json.Decode.succeed ( msg, True )

                        _ ->
                            Json.Decode.fail "another key"
                )
        )


{-| What there is to know about the open chat: its facts, files, starred
messages and, in a group, members.
-}
viewDetails : Client.Client -> String -> When.Clock -> Html Msg
viewDetails client jid clock =
    let
        sync =
            Client.appState client

        chats =
            Client.chats client

        entries =
            Chat.messages jid chats |> List.filter (\entry -> entry.kind /= Chat.Info && entry.timer == Nothing)

        name =
            Name.chat client jid (Name.push jid chats)

        fact label content =
            div [ class "flex justify-between gap-3 py-0.5" ]
                [ span [ class "text-muted-foreground" ] [ text label ]
                , span [ class "truncate text-right" ] [ text content ]
                ]

        block label content =
            if List.isEmpty content then
                []

            else
                [ Separator.new |> Separator.toHtml []
                , section [ class "grid gap-1.5 p-3" ]
                    (heading label (List.length content) :: content)
                ]

        heading label count =
            h2 [ class "flex justify-between text-xs font-medium text-muted-foreground" ]
                [ span [] [ text label ], span [ class "tabular-nums" ] [ text (String.fromInt count) ] ]

        files =
            List.reverse entries |> List.filterMap (\entry -> Client.attachment entry client |> Maybe.map (Tuple.pair entry))

        pictures =
            files
                |> List.filterMap
                    (\( entry, { media, content } ) ->
                        case ( media.kind, content, media.thumbnail ) of
                            ( Message.Image, Media.Ready bytes, _ ) ->
                                Just ( entry, dataUrl (Maybe.withDefault "image/jpeg" media.mimetype) bytes )

                            ( Message.Image, _, Just bytes ) ->
                                Just ( entry, dataUrl "image/jpeg" bytes )

                            ( Message.Video, _, Just bytes ) ->
                                Just ( entry, dataUrl "image/jpeg" bytes )

                            _ ->
                                Nothing
                    )

        documents =
            List.filter (\( _, { media } ) -> media.kind == Message.Document) files
    in
    aside [ attribute "aria-label" "Chat details", class "flex w-72 shrink-0 flex-col border-l bg-background max-lg:absolute max-lg:inset-y-0 max-lg:right-0 max-lg:z-10 max-lg:shadow-xl" ]
        [ viewBar
            [ h2 [ class "flex-1 text-sm font-medium" ]
                [ text
                    (if Jid.isGroup jid then
                        "Group info"

                     else
                        "Contact info"
                    )
                ]
            , iconButton "Close details" Phosphor.x [ onClick ToggledDetails ]
            ]
        , div [ class "min-h-0 flex-1 scrollbar-thin overflow-y-auto" ]
            ([ div [ class "flex items-center gap-3 p-3" ]
                [ avatar jid name |> Avatar.large |> Avatar.toHtml []
                , div [ class "grid min-w-0 grid-cols-1 leading-tight" ]
                    [ span [ class "truncate text-sm font-medium" ] [ text name ]
                    , span [ class "truncate text-xs text-muted-foreground select-all" ] [ text (Name.address client jid) ]
                    ]
                ]
             , div [ class "grid px-3 pb-3 text-xs" ]
                (List.filterMap identity
                    [ Name.push jid chats |> Maybe.map (fact "Goes by")
                    , Just (fact "Messages here" (String.fromInt (List.length entries)))
                    , List.head entries |> Maybe.map (.timestamp >> When.day clock >> fact "Since")
                    , Just (fact "Disappearing messages" (duration (Chat.timer jid chats)))
                    , Just
                        (fact "Muted"
                            (case (Sync.settings jid sync).muted of
                                Sync.Unmuted ->
                                    "No"

                                Sync.Muted Nothing ->
                                    "Always"

                                Sync.Muted (Just until) ->
                                    "Until " ++ When.seen clock (until // 1000)
                            )
                        )
                    ]
                )
             ]
                ++ (if List.isEmpty pictures then
                        []

                    else
                        [ Separator.new |> Separator.toHtml []
                        , section [ class "grid gap-1.5 p-3" ]
                            [ heading "Photos and videos" (List.length pictures)
                            , div [ class "grid grid-cols-4 gap-1" ]
                                (List.take 12 pictures
                                    |> List.map (\( entry, url ) -> img [ src url, alt (Tuple.second (gist client entry)), title (When.seen clock entry.timestamp), class "aspect-square w-full rounded-md object-cover" ] [])
                                )
                            ]
                        ]
                   )
                ++ block "Documents" (List.map (\( entry, attachment ) -> viewAttachment entry attachment) documents)
                ++ block "Starred messages"
                    (entries
                        |> List.filter (\entry -> Sync.starred entry sync)
                        |> List.map
                            (\entry ->
                                div [ class "grid grid-cols-1 rounded-md bg-muted px-2 py-1 leading-tight" ]
                                    [ span [ class "flex justify-between gap-2 text-[11px] text-muted-foreground" ]
                                        [ span [ class "truncate" ] [ text (Name.author client entry) ], span [ class "shrink-0" ] [ text (When.brief clock entry.timestamp) ] ]
                                    , viewGist (gist client entry)
                                    ]
                            )
                    )
                ++ block "Members"
                    (Client.groupInfo jid client
                        |> Maybe.map .participants
                        |> Maybe.withDefault []
                        |> List.map (\member -> ( Name.member client member, member ))
                        |> List.sortBy
                            (\( label, { role } ) ->
                                -- admins first, bare numbers last
                                ( if role == Group.Member then
                                    1

                                  else
                                    0
                                , if String.all (\char -> Char.isDigit char || char == '+') label then
                                    1

                                  else
                                    0
                                , String.toLower label
                                )
                            )
                        |> List.map
                            (\( label, member ) ->
                                div [ class "flex items-center gap-2" ]
                                    [ avatar member.jid label |> Avatar.small |> Avatar.toHtml []
                                    , span [ class "min-w-0 flex-1 truncate" ] [ text label ]
                                    , if member.role == Group.Member then
                                        text ""

                                      else
                                        Badge.new
                                            |> Badge.text "admin"
                                            |> Badge.secondary
                                            |> Badge.toHtml []
                                    ]
                            )
                    )
            )
        ]


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback


{-| Initials on a color of their own, so a long list is quick to scan.
-}
avatar : String -> String -> Avatar.Avatar Avatar.Single Avatar.Ready msg
avatar jid name =
    let
        initials =
            String.words name
                |> List.filterMap (String.uncons >> Maybe.map Tuple.first)
                |> List.filter (\char -> not (Char.isDigit char || String.contains (String.fromChar char) "+-–&.(~#@"))
                |> List.take 2
                |> String.fromList
                |> String.toUpper
    in
    Avatar.new
        |> Avatar.fallback
            [ span [ class ("flex size-full items-center justify-center rounded-full text-xs font-medium group-data-[size=sm]/avatar:text-[10px] " ++ Tuple.first (tint jid)) ]
                [ if Jid.isGroup jid then
                    glyphOf Phosphor.Regular "size-4" Phosphor.usersThree

                  else if initials == "" then
                    glyphOf Phosphor.Regular "size-4" Phosphor.user

                  else
                    text initials
                ]
            ]


{-| A JID's color, for its avatar and for its name.
-}
tint : String -> ( String, String )
tint jid =
    case Name.user jid |> String.foldl (\char hash -> modBy 8 (hash * 31 + Char.toCode char)) 7 of
        0 ->
            ( "bg-rose-200 text-rose-900 dark:bg-rose-900 dark:text-rose-100", "text-rose-700 dark:text-rose-300" )

        1 ->
            ( "bg-orange-200 text-orange-900 dark:bg-orange-900 dark:text-orange-100", "text-orange-700 dark:text-orange-300" )

        2 ->
            ( "bg-amber-200 text-amber-900 dark:bg-amber-900 dark:text-amber-100", "text-amber-700 dark:text-amber-300" )

        3 ->
            ( "bg-lime-200 text-lime-900 dark:bg-lime-900 dark:text-lime-100", "text-lime-700 dark:text-lime-300" )

        4 ->
            ( "bg-teal-200 text-teal-900 dark:bg-teal-900 dark:text-teal-100", "text-teal-700 dark:text-teal-300" )

        5 ->
            ( "bg-sky-200 text-sky-900 dark:bg-sky-900 dark:text-sky-100", "text-sky-700 dark:text-sky-300" )

        6 ->
            ( "bg-indigo-200 text-indigo-900 dark:bg-indigo-900 dark:text-indigo-100", "text-indigo-700 dark:text-indigo-300" )

        _ ->
            ( "bg-fuchsia-200 text-fuchsia-900 dark:bg-fuchsia-900 dark:text-fuchsia-100", "text-fuchsia-700 dark:text-fuchsia-300" )


{-| A disappearing-messages timer.
-}
duration : Int -> String
duration seconds =
    if seconds == 0 then
        "Off"

    else if seconds <= 86400 then
        String.fromInt (seconds // 3600) ++ " hours"

    else
        String.fromInt (seconds // 86400) ++ " days"


boolString : Bool -> String
boolString bool =
    if bool then
        "true"

    else
        "false"



-- VIEW: OLLAMA


viewOllama : WhatsApp -> OllamaChat -> Edges -> List (Html Msg)
viewOllama whatsapp chat edges =
    case chat.models of
        NotListed ->
            []

        Listing ->
            [ viewWaiting "Loading models…" ]

        Unreachable error ->
            [ Empty.new
                |> Empty.icon (icon Phosphor.plugs)
                |> Empty.title [ text (ollamaError error) ]
                |> Empty.content
                    [ Button.new
                        |> Button.text "Retry"
                        |> Button.toHtml [ onClick ClickedRetryModels ]
                    ]
                |> Empty.toHtml []
            ]

        NoModels ->
            [ Empty.new
                |> Empty.icon (icon Phosphor.robot)
                |> Empty.title [ text "No chat models yet" ]
                |> Empty.description
                    [ text "Pull one with "
                    , code [ class "rounded bg-muted px-1.5 py-0.5 font-mono text-xs" ] [ text "ollama pull gemma4" ]
                    ]
                |> Empty.toHtml []
            ]

        Listed models ->
            [ viewConversation whatsapp chat models edges ]


viewConversation : WhatsApp -> OllamaChat -> { a | all : List Ollama.Models.Model, selected : Ollama.Models.Model } -> Edges -> Html Msg
viewConversation whatsapp chat models edges =
    let
        model =
            models.selected

        has capability =
            List.member capability model.capabilities

        idle =
            chat.turn == Idle

        lookedUp =
            List.any
                (\message ->
                    case message of
                        Ollama.Chat.ToolResult _ ->
                            True

                        _ ->
                            False
                )
                chat.history

        reply =
            case chat.turn of
                Idle ->
                    []

                Starting _ ->
                    [ viewAnswer True nothing ]

                Arriving { partial } ->
                    [ viewAnswer True partial ]

                Confirming { message } ->
                    [ viewProposal whatsapp message ]

                Recording _ ->
                    [ viewBusy "Recording the voice message…" ]

                Gathering { group } ->
                    [ viewNewGroup group ]

                Creating _ ->
                    [ viewBusy "Creating the group…" ]

                Opening { stage } ->
                    [ viewBusy
                        (case stage of
                            Downloading ->
                                "Downloading the file…"

                            Decoding ->
                                "Opening the file…"

                            Transcribing _ ->
                                "Listening…"
                        )
                    ]

        attachable =
            readsWhatsApp chat.models || sees chat.models
    in
    section [ class "flex min-w-0 flex-1 flex-col bg-wallpaper" ]
        [ viewBar
            [ NativeSelect.new
                |> NativeSelect.options
                    (List.map
                        (\{ name, remote } ->
                            NativeSelect.option
                                [ value name
                                , selected (name == model.name)

                                -- The conversation goes to the model, with the messages looked up in it.
                                , disabled (remote && lookedUp)
                                ]
                                [ text
                                    (if remote && lookedUp then
                                        name ++ " (cloud: needs a new chat)"

                                     else
                                        name
                                    )
                                ]
                        )
                        models.all
                    )
                |> NativeSelect.small
                |> NativeSelect.toHtml [ attribute "aria-label" "Model", onInput PickedModel, disabled (not idle), class "font-mono text-xs!" ]
            , div [ class "flex min-w-0 flex-1 items-center gap-1 overflow-hidden max-md:hidden" ]
                (List.map
                    (\label ->
                        Badge.new
                            |> Badge.text label
                            |> Badge.secondary
                            |> Badge.toHtml []
                    )
                    ((if model.remote then
                        "cloud"

                      else
                        String.fromFloat (toFloat (round (toFloat model.size / 1.0e8)) / 10) ++ " GB"
                     )
                        :: List.filterMap
                            (\( capability, label ) ->
                                if has capability then
                                    Just label

                                else
                                    Nothing
                            )
                            [ ( Ollama.Models.Vision, "vision" ), ( Ollama.Models.Audio, "audio" ), ( Ollama.Models.Tools, "tools" ), ( Ollama.Models.Thinking, "thinking" ) ]
                    )
                )
            , if has Ollama.Models.Thinking then
                label [ class "ml-auto flex cursor-pointer items-center gap-1.5 px-1 text-xs" ]
                    [ Switch.new
                        |> Switch.small
                        |> Switch.toHtml [ checked chat.think, onCheck ToggledThink ]
                    , text "Think"
                    ]

              else
                text ""
            , Button.new
                |> Button.text "New chat"
                |> Button.startIcon (icon Phosphor.plus)
                |> Button.outline
                |> Button.small
                |> Button.toHtml [ onClick ClickedNewChat, disabled (not idle || List.isEmpty chat.history) ]
            ]
        , div [ class "min-h-0 flex-1" ]
            [ if List.isEmpty chat.history then
                Empty.new
                    |> Empty.icon (icon Phosphor.robot)
                    |> Empty.title [ text ("Ask " ++ model.name ++ " anything.") ]
                    |> Empty.description
                        [ text
                            (if model.remote then
                                "It runs in Ollama's cloud, so it can't look at your WhatsApp."

                             else if has Ollama.Models.Tools then
                                "It runs on your own Ollama and can use your WhatsApp: ask “What's the last message I got?”, or have it send somebody a text, a voice message or files you attach. You approve what it sends."

                             else
                                "It runs on your own Ollama. It can't use tools, so it can't look at your WhatsApp."
                            )
                        ]
                    |> Empty.toHtml [ class "h-full" ]

              else
                MessageScroller.new
                    |> MessageScroller.id transcript
                    |> MessageScroller.padding "0.75rem max(4%, calc(50% - 24rem))"
                    |> MessageScroller.gap "0.5rem"
                    |> MessageScroller.busy (not idle)
                    |> MessageScroller.items []
                        (List.filterMap identity (List.indexedMap (\at -> viewOllamaMessage (List.filter (.at >> (==) at) chat.files |> List.map .file)) chat.history ++ List.map Just reply)
                            |> List.indexedMap (\index row -> MessageScroller.item ("turn-" ++ String.fromInt index) [ class "flex" ] [ row ])
                        )
                    |> MessageScroller.endButton ClickedScrollToEnd
                    |> MessageScroller.onScroll Scrolled
                    |> MessageScroller.scrollable edges
                    |> MessageScroller.toHtml []
            ]
        , form [ onSubmit SentPrompt, class "grid shrink-0 gap-1.5 border-t bg-background p-2" ]
            [ if List.isEmpty (usable chat.models chat.attached) then
                text ""

              else
                div [ class "flex flex-wrap gap-2" ]
                    (List.indexedMap
                        (\index file ->
                            div [ class "relative" ]
                                [ Html.Lazy.lazy viewAttached file
                                , Button.new
                                    |> Button.icon (icon Phosphor.x)
                                    |> Button.label ("Remove " ++ file.name)
                                    |> Button.secondary
                                    |> Button.extraSmall
                                    |> Button.rounded
                                    |> Button.toHtml [ onClick (ClickedRemoveAttachment index), class "absolute -top-1.5 -right-1.5 size-4!" ]
                                ]
                        )
                        (usable chat.models chat.attached)
                    )
            , InputGroup.view [ class "items-end! ring-0!" ]
                [ InputGroup.textarea
                    [ id "prompt"
                    , attribute "aria-label" "Message"
                    , placeholder "Message"
                    , rows 1
                    , value chat.prompt
                    , onInput ChangedPrompt
                    , onKey SentPrompt Nothing
                    , class "max-h-40 min-h-8! scrollbar-thin overflow-y-auto py-1.5! text-[13px]!"
                    ]
                , InputGroup.start [ class "py-1!" ]
                    [ InputGroup.button
                        |> Button.icon (icon Phosphor.paperclip)
                        |> Button.label
                            (if readsWhatsApp chat.models then
                                "Attach files"

                             else
                                "Attach images"
                            )
                        |> Button.toHtml [ onClick ClickedAttachToPrompt, disabled (not attachable), class "[&_svg]:size-4!" ]
                    ]
                , InputGroup.end [ class "py-1!" ]
                    [ let
                        stop =
                            InputGroup.button
                                |> Button.icon (icon Phosphor.stop)
                                |> Button.label "Stop"
                                |> Button.toHtml [ onClick ClickedStop, class "bg-foreground! text-background!" ]
                      in
                      case chat.turn of
                        Arriving _ ->
                            stop

                        Opening _ ->
                            stop

                        Recording _ ->
                            stop

                        Creating _ ->
                            stop

                        _ ->
                            InputGroup.button
                                |> Button.icon (icon Phosphor.arrowUp)
                                |> Button.label "Send"
                                |> Button.toHtml [ type_ "submit", disabled (not idle), class "bg-primary! text-primary-foreground!" ]
                    ]
                ]
            ]
        ]


viewBusy : String -> Html Msg
viewBusy doing =
    div [ class "flex items-center gap-1.5 rounded-md bg-bubble px-2 py-1 text-xs text-muted-foreground shadow-xs" ]
        [ Spinner.view [ class "size-3.5" ], text doing ]


{-| A file that goes with a prompt: the picture, or its name.
-}
viewAttached : Tools.Attached -> Html Msg
viewAttached file =
    if isPicture file then
        img [ src (dataUrl file.mimetype file.content), alt file.name, title file.name, class "h-12 max-w-32 rounded-md border object-cover" ] []

    else
        div [ title file.name, class "flex h-12 max-w-48 items-center gap-1.5 rounded-md border bg-background px-2 text-xs" ]
            [ glyphOf Phosphor.Regular
                "size-4 shrink-0"
                (case Media.kindOf file.mimetype of
                    Message.Video ->
                        Phosphor.videoCamera

                    Message.Audio ->
                        Phosphor.musicNote

                    _ ->
                        Phosphor.fileText
                )
            , span [ class "truncate" ] [ text file.name ]
            ]


{-| A message of the conversation, with the files attached to it.
-}
viewOllamaMessage : List Tools.Attached -> Ollama.Chat.Message -> Maybe (Html Msg)
viewOllamaMessage files message =
    case message of
        Ollama.Chat.User user ->
            Just
                (div [ class "ml-auto grid max-w-[75%] justify-items-end gap-1 rounded-lg rounded-tr-none bg-bubble-own px-2.5 py-1.5 leading-5 shadow-xs" ]
                    [ if List.isEmpty files then
                        text ""

                      else
                        div [ class "flex flex-wrap justify-end gap-1" ] (List.map (Html.Lazy.lazy viewAttached) files)
                    , p [ class "min-w-0 justify-self-start break-words whitespace-pre-wrap" ] [ text user.content ]
                    ]
                )

        Ollama.Chat.Assistant answer ->
            Just (viewAnswer False answer)

        Ollama.Chat.ToolResult result ->
            case Tools.sent result of
                Just outcome ->
                    Just
                        (div [ class "flex items-center gap-1.5 rounded-md bg-bubble px-2 py-1 text-xs text-muted-foreground shadow-xs" ]
                            (case outcome of
                                Ok done ->
                                    [ glyphOf Phosphor.Regular "size-3.5 text-primary" Phosphor.check, text done ]

                                Err reason ->
                                    [ glyphOf Phosphor.Regular "size-3.5" Phosphor.prohibit, text reason ]
                            )
                        )

                Nothing ->
                    case ( Tools.heard result, result.images ) of
                        ( Nothing, [] ) ->
                            Nothing

                        ( heard, images ) ->
                            Just
                                (div [ class "grid max-w-[85%] min-w-0 gap-1 rounded-md bg-bubble px-2 py-1.5 text-xs text-muted-foreground shadow-xs" ]
                                    [ if List.isEmpty images then
                                        text ""

                                      else
                                        div [ class "flex flex-wrap gap-1" ]
                                            (List.map (\image -> img [ src (dataUrl "image/png" image), alt "What the model saw", class "h-16 rounded-sm object-cover" ] []) images)
                                    , case heard of
                                        Just said ->
                                            p [ class "break-words whitespace-pre-wrap" ] [ text ("“" ++ said ++ "”") ]

                                        Nothing ->
                                            text ""
                                    ]
                                )

        Ollama.Chat.System _ ->
            Nothing


{-| A message the model wrote for somebody, to send or not.
-}
viewProposal : WhatsApp -> Tools.Message -> Html Msg
viewProposal whatsapp message =
    let
        words said =
            p [ id "proposal", class "ml-auto max-h-60 w-fit max-w-full scrollbar-thin overflow-y-auto rounded-lg rounded-tr-none bg-bubble-own px-2.5 py-1.5 leading-5 break-words whitespace-pre-wrap" ] [ text said ]
    in
    Card.new
        |> Card.small
        |> Card.title [ text ("Send this to " ++ message.name ++ "?") ]
        |> Card.description
            [ text
                (if Jid.isGroup message.jid then
                    "Everybody in the group will get it"

                 else
                    case whatsapp of
                        Ready { client } ->
                            Name.address (client ()) message.jid

                        _ ->
                            Jid.readable message.jid
                )
            ]
        |> Card.content [ class "grid gap-2" ]
            (case message.content of
                Tools.Written said ->
                    [ words said ]

                Tools.Spoken { text, audio } ->
                    [ Html.Lazy.lazy2 viewPlayer "audio/ogg" audio
                    , p [ class "text-xs break-words whitespace-pre-wrap text-muted-foreground" ] [ Html.text ("“" ++ text ++ "”") ]
                    ]

                Tools.Asked poll ->
                    [ div [ id "proposal", class "ml-auto grid max-h-60 w-fit max-w-full scrollbar-thin gap-1 overflow-y-auto rounded-lg rounded-tr-none bg-bubble-own px-2.5 py-1.5 leading-5" ]
                        [ p [ class "break-words whitespace-pre-wrap" ] [ text poll.question ], viewOptions (always []) poll ]
                    ]

                Tools.Enclosed enclosed ->
                    List.map (Html.Lazy.lazy viewEnclosed) enclosed.files
                        ++ (case enclosed.text of
                                Just said ->
                                    [ words said ]

                                Nothing ->
                                    []
                           )
            )
        |> Card.footer [ class "gap-2" ]
            [ Button.new
                |> Button.text "Send message"
                |> Button.startIcon (icon Phosphor.paperPlaneRight)
                |> Button.small
                |> Button.toHtml [ onClick ApprovedMessage ]
            , Button.new
                |> Button.text "Don't send"
                |> Button.outline
                |> Button.small
                |> Button.toHtml [ onClick DeclinedMessage ]
            ]
        |> Card.toHtml [ class "w-full max-w-md" ]


{-| A group the model wants to create, with who will be in it.
-}
viewNewGroup : Tools.NewGroup -> Html Msg
viewNewGroup group =
    Card.new
        |> Card.small
        |> Card.title [ text ("Create the group " ++ group.name ++ "?") ]
        |> Card.description [ text "WhatsApp will tell everybody in it that you added them" ]
        |> Card.content []
            [ ul [ id "proposal", attribute "aria-label" "Members", class "grid max-h-60 scrollbar-thin gap-1.5 overflow-y-auto" ]
                (List.map
                    (\{ jid, phone, name } ->
                        li [ class "flex items-center gap-2" ]
                            [ avatar jid name |> Avatar.small |> Avatar.toHtml []
                            , span [ class "min-w-0 truncate" ] [ text name ]
                            , if name == Jid.readable phone then
                                text ""

                              else
                                span [ class "ml-auto shrink-0 text-xs text-muted-foreground tabular-nums" ] [ text (Jid.readable phone) ]
                            ]
                    )
                    group.members
                )
            ]
        |> Card.footer [ class "gap-2" ]
            [ Button.new
                |> Button.text "Create group"
                |> Button.startIcon (icon Phosphor.usersThree)
                |> Button.small
                |> Button.toHtml [ onClick ApprovedMessage ]
            , Button.new
                |> Button.text "Don't create"
                |> Button.outline
                |> Button.small
                |> Button.toHtml [ onClick DeclinedMessage ]
            ]
        |> Card.toHtml [ class "w-full max-w-md" ]


{-| A file about to be sent, to look at or listen to first.
-}
viewEnclosed : Tools.Attached -> Html Msg
viewEnclosed file =
    case Media.kindOf file.mimetype of
        Message.Image ->
            img [ src (dataUrl file.mimetype file.content), alt file.name, class "ml-auto max-h-48 max-w-full rounded-md" ] []

        Message.Video ->
            video [ controls True, src (dataUrl file.mimetype file.content), class "ml-auto max-h-48 max-w-full rounded-md" ] []

        Message.Audio ->
            viewPlayer file.mimetype file.content

        _ ->
            div [ class "ml-auto max-w-full" ] [ viewAttached file ]


viewPlayer : String -> Bytes.Bytes -> Html Msg
viewPlayer mimetype content =
    audio [ controls True, src (dataUrl mimetype content), class "h-9 w-full" ] []


{-| The model's answer, with its thinking folded away and what it looked up. While it's still
arriving, the thinking shows until the answer itself starts.
-}
viewAnswer : Bool -> Ollama.Chat.Answer -> Html Msg
viewAnswer arriving answer =
    let
        thinking =
            arriving && String.isEmpty answer.content
    in
    div [ class "grid max-w-[85%] min-w-0 gap-1.5 rounded-lg rounded-tl-none bg-bubble px-2.5 py-1.5 leading-5 shadow-xs" ]
        [ if String.isEmpty answer.thinking then
            text ""

          else
            details
                (if thinking then
                    [ attribute "open" "" ]

                 else
                    []
                )
                [ summary [ class "cursor-pointer text-xs text-muted-foreground" ]
                    [ text
                        (if thinking then
                            "Thinking…"

                         else
                            "Thinking"
                        )
                    ]
                , p [ class "mt-1 border-l-2 pl-2 text-xs break-words whitespace-pre-wrap text-muted-foreground" ] [ text answer.thinking ]
                ]
        , if List.isEmpty answer.calls then
            text ""

          else
            ul [ class "grid gap-0.5 text-xs text-muted-foreground" ]
                (List.map (\call -> li [ class "flex items-center gap-1.5" ] [ glyphOf Phosphor.Regular "size-3.5" Phosphor.wrench, text (Tools.describe call) ]) answer.calls)
        , if String.isEmpty answer.content && not (arriving && String.isEmpty answer.thinking && List.isEmpty answer.calls) then
            text ""

          else
            p [ class "break-words whitespace-pre-wrap" ]
                [ text
                    (if arriving then
                        answer.content ++ "▍"

                     else
                        answer.content
                    )
                ]
        ]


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



-- VIEW: DECISIONS


viewDecide : Deciding -> List (Html Msg)
viewDecide deciding =
    let
        scenario =
            Scenario.get deciding.scenario
    in
    [ aside [ attribute "aria-label" "Scenarios", class "flex w-72 shrink-0 flex-col border-r bg-background max-lg:w-56 max-md:hidden" ]
        [ viewBar [ h1 [ class "text-sm font-medium" ] [ text "Decisions" ] ]
        , ul [ class "min-h-0 flex-1 scrollbar-thin overflow-y-auto py-1" ] (List.map (viewScenario deciding.scenario) Scenario.all)
        ]
    , section [ class "flex min-w-0 flex-1 flex-col bg-wallpaper" ]
        [ viewBar
            [ div [ class "mr-auto grid min-w-0 grid-cols-1 leading-tight" ]
                [ h2 [ class "truncate text-sm font-medium" ] [ text scenario.title ]
                , p [ class "truncate text-xs text-muted-foreground" ] [ text (String.fromInt (List.length scenario.samples) ++ " sample " ++ scenario.noun ++ " · " ++ String.fromInt scenario.count ++ " questions each") ]
                ]
            , NativeSelect.new
                |> NativeSelect.options
                    (List.map (\model -> NativeSelect.option [ value model, selected (model == deciding.model) ] [ text model ]) [ "clef", "clef-flash", "clef:cloud" ])
                |> NativeSelect.small
                |> NativeSelect.toHtml [ attribute "aria-label" "Decision model", onInput PickedDecisionModel, class "font-mono text-xs!" ]
            , Button.new
                |> Button.text "Code"
                |> Button.startIcon (icon Phosphor.code)
                |> Button.outline
                |> Button.small
                |> Button.toHtml [ onClick ToggledCode, attribute "aria-pressed" (boolString deciding.code), class "aria-pressed:bg-muted" ]
            , Button.new
                |> Button.text "Run again"
                |> Button.startIcon (icon Phosphor.arrowClockwise)
                |> Button.small
                |> Button.toHtml [ onClick ClickedRunAgain ]
            ]
        , div [ class "grid min-h-0 flex-1 scrollbar-thin content-start gap-2 overflow-y-auto p-3" ]
            ((if deciding.code then
                viewDecisionRequest deciding.model scenario

              else
                text ""
             )
                :: List.map2 (viewSample deciding.model) scenario.samples deciding.outcomes
            )
        ]
    , viewTimings deciding scenario
    ]


viewScenario : Scenario.Id -> Scenario.Id -> Html Msg
viewScenario current id =
    let
        scenario =
            Scenario.get id

        glyph =
            case id of
                Scenario.Inbox ->
                    Phosphor.envelopeSimple

                Scenario.Community ->
                    Phosphor.chatCircleText

                Scenario.Sales ->
                    Phosphor.target

                Scenario.Support ->
                    Phosphor.ticket
    in
    li []
        [ Html.button
            [ type_ "button"
            , onClick (PickedScenario id)
            , attribute "aria-current" (boolString (id == current))
            , title scenario.description
            , class rowClass
            ]
            [ span [ class "grid size-8 shrink-0 place-items-center rounded-lg bg-primary/15 text-primary" ] [ glyphOf Phosphor.Regular "size-4" glyph ]
            , span [ class "grid min-w-0 flex-1 grid-cols-1 leading-tight" ]
                [ span [ class "truncate font-medium" ] [ text scenario.title ]
                , span [ class "truncate text-xs text-muted-foreground" ] [ text scenario.description ]
                ]
            ]
        ]


{-| What the page sends for the first sample.
-}
viewDecisionRequest : String -> Scenario.Scenario -> Html Msg
viewDecisionRequest model scenario =
    case scenario.samples of
        sample :: _ ->
            pre [ class "max-h-96 scrollbar-thin overflow-auto rounded-lg border bg-background p-3 font-mono text-xs leading-relaxed break-words whitespace-pre-wrap" ]
                [ text ("POST /v1/systemone\n\n" ++ Json.Encode.encode 2 (Ollama.Decision.encode (decisionRequest model scenario sample))) ]

        [] ->
            text ""


viewSample : String -> Scenario.Sample -> Outcome -> Html Msg
viewSample model sample outcome =
    div [ class "rounded-lg border bg-background" ]
        [ div [ class "grid gap-1 px-3 py-2" ]
            [ div [ class "flex items-center gap-2" ]
                [ h3 [ class "truncate font-medium" ] [ text sample.title ]
                , span [ class "truncate text-xs text-muted-foreground" ] [ text sample.from ]
                , case outcome of
                    Answered { result, ms } ->
                        span [ class "ml-auto flex shrink-0 items-center gap-2 text-xs text-muted-foreground tabular-nums" ]
                            [ text (String.fromInt ms ++ " ms")
                            , Badge.new
                                |> Badge.text result.summary
                                |> Badge.toHtml []
                            ]

                    _ ->
                        text ""
                ]
            , p [ class "leading-[1.15rem] text-muted-foreground" ] [ text sample.body ]
            ]
        , case outcome of
            Queued ->
                p [ class "border-t px-3 py-2 text-xs text-muted-foreground" ] [ text "Not asked yet." ]

            Asking ->
                p [ class "flex items-center gap-2 border-t px-3 py-2 text-xs text-muted-foreground" ] [ Spinner.view [ class "size-3!" ], text (model ++ " is deciding…") ]

            Answered { result } ->
                div [ class "grid gap-x-6 gap-y-3 border-t px-3 py-2.5 xl:grid-cols-2" ] (List.map viewDecision result.answers)

            Unanswered error ->
                p [ class "border-t bg-destructive/10 px-3 py-2 text-xs text-destructive" ] [ text (decisionError model error) ]
        ]


{-| An answer: what was picked, how sure the model was, and a bar per option.
-}
viewDecision : Scenario.Answer -> Html Msg
viewDecision answer =
    div [ class "grid content-start gap-1" ]
        [ div [ class "flex items-center gap-2" ]
            [ span [ class "font-medium" ] [ text answer.question ]
            , Badge.new
                |> Badge.text (Scenario.title answer.picked)
                |> Badge.secondary
                |> Badge.toHtml []
            , span [ class "ml-auto font-mono text-[11px] text-muted-foreground" ] [ text answer.note ]
            ]
        , div [ class "grid gap-0.5" ]
            (List.map
                (\( label, probability ) ->
                    viewMeter (label == answer.picked) label (100 * probability) (String.fromInt (round (100 * probability)) ++ "%")
                )
                answer.bars
            )
        ]


{-| A labelled bar with its value, one line high.
-}
viewMeter : Bool -> String -> Float -> String -> Html msg
viewMeter strong label percentage shown =
    div
        [ class "grid grid-cols-[7.5rem_minmax(0,1fr)_3.25rem] items-center gap-2 text-xs"
        , classList [ ( "text-muted-foreground", not strong ) ]
        ]
        [ span [ class "truncate", title label ] [ text label ]
        , Progress.new percentage
            |> Progress.toHtml
                [ attribute "aria-label" label
                , class
                    (if strong then
                        ""

                     else
                        "[&_[data-slot=progress-indicator]]:bg-muted-foreground/50"
                    )
                ]
        , span [ class "text-right font-mono text-[11px] tabular-nums" ] [ text shown ]
        ]


{-| Each sample's request time, the first one including the model's warm-up.
-}
viewTimings : Deciding -> Scenario.Scenario -> Html Msg
viewTimings deciding scenario =
    let
        times =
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
                |> List.filterMap identity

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

        slowest =
            List.maximum (List.map Tuple.second times)

        stat label value =
            div [ class "flex justify-between gap-3 py-0.5" ]
                [ span [ class "text-muted-foreground" ] [ text label ]
                , span [ class "font-mono tabular-nums" ] [ text (Maybe.withDefault "—" value) ]
                ]

        milliseconds ms =
            String.fromInt ms ++ " ms"
    in
    aside [ attribute "aria-label" "Timings", class "flex w-72 shrink-0 flex-col border-l bg-background max-lg:hidden" ]
        [ viewBar [ h2 [ class "text-sm font-medium" ] [ text "Timings" ] ]
        , div [ class "grid gap-3 p-3" ]
            [ div [ class "text-xs" ]
                [ stat "Total"
                    (if List.isEmpty times then
                        Nothing

                     else
                        Just (Scenario.fixed (toFloat (List.sum (List.map Tuple.second times)) / 1000) ++ " s")
                    )
                , stat "Average, after warm-up" (Maybe.map (round >> milliseconds) average)
                , stat "Decisions per second" (Maybe.map (\ms -> String.fromFloat (toFloat (round (toFloat scenario.count * 10000 / ms)) / 10)) average)
                , stat "Fastest" (List.minimum (List.map Tuple.second times) |> Maybe.map milliseconds)
                , stat "Slowest" (Maybe.map milliseconds slowest)
                ]
            , Separator.new |> Separator.toHtml []
            , div [ class "grid gap-1" ]
                (List.map
                    (\( name, ms ) -> viewMeter (Just ms == slowest) name (100 * toFloat ms / toFloat (Maybe.withDefault ms slowest)) (milliseconds ms))
                    times
                )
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


viewBootError : Json.Decode.Error -> Html msg
viewBootError error =
    div [ class "grid min-h-dvh place-content-center p-4 text-sm" ]
        [ Card.new
            |> Card.title [ text "The app couldn't start" ]
            |> Card.content []
                [ pre [ class "rounded-lg bg-muted p-3 font-mono text-xs break-words whitespace-pre-wrap" ] [ text (Json.Decode.errorToString error) ] ]
            |> Card.toHtml [ class "max-w-2xl" ]
        ]
