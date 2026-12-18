module Main exposing (Effect(..), Model, Msg(..), fromJs, fromResponse, init, main, update, view)

import Base64
import Browser
import Browser.Dom
import Browser.Events
import Browser.Navigation as Nav
import Bytes
import Bytes.Decode
import Codex
import Dict
import File
import File.Select
import Html exposing (Attribute, Html, a, aside, audio, button, code, div, form, h1, h2, header, img, label, li, main_, nav, p, pre, section, span, text, ul, video)
import Html.Attributes exposing (alt, attribute, autocomplete, autoplay, class, classList, controls, disabled, download, href, id, placeholder, property, rel, rows, src, style, target, title, type_, value)
import Html.Events exposing (on, onClick, onInput, onSubmit)
import Html.Keyed
import Html.Lazy
import Http
import InteropDefinitions
import InteropPorts
import Json.Decode
import Json.Encode
import LanguageModel
import Phosphor
import Process
import QRCode
import Route
import Set
import Svg.Attributes
import Task
import Theme
import Time
import UI.Alert as Alert
import UI.AlertDialog as AlertDialog
import UI.Attachment as Attachment
import UI.Avatar as Avatar
import UI.Badge as Badge
import UI.Button as Button
import UI.Card as Card
import UI.DropdownMenu as DropdownMenu
import UI.Empty as Empty
import UI.InputGroup as InputGroup
import UI.MessageScroller as MessageScroller
import UI.Progress as Progress
import UI.Separator as Separator
import UI.Skeleton as Skeleton
import UI.Spinner as Spinner
import UI.Toast as Toast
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
    , error : Maybe Error -- on its way to the toaster: `update` shows it
    , toaster : Toast.Toaster Msg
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
    , leaving : Bool -- asking whether to log out
    , edits : Int
    , viewing : Maybe Chat.Entry -- the photo that fills the page
    , player : Maybe Player
    , assistant : Assistant
    }


{-| The voice message that plays, or waits where it was paused, by its
`Media.key`. Elm can't tell an `<audio>` to play or pause, so the element is
only on the page while it plays, and starts by itself `from` there; a new
`turn` is a new element. `at` is how far it has got since. In seconds.
-}
type alias Player =
    { key : String, playing : Bool, from : Float, at : Float, rate : Float, turn : Int }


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


{-| The assistant's page: a chat with the model behind Codex. `attached` waits
for the next prompt; `files` are those that went with earlier ones, each `at`
its prompt's place in the history, and the model knows them by their number in
this list. `sent` counts the requests sent, to give each reply its own id.
`voice` is the dictation, when the user turned it on, and `heard` counts the
times it heard more, to tell when the user paused.
-}
type alias Assistant =
    { model : Readiness
    , history : List LanguageModel.Message
    , prompt : String
    , attached : List Tools.Attached
    , files : List { at : Int, file : Tools.Attached }
    , sent : Int
    , turn : Turn
    , voice : Voice
    , heard : Int
    }


{-| Talking to the assistant, in a loop until the user ends it: the microphone
opens (TS hands over its `SpeechRecognition`), what the user says is written
in the prompt as they say it and sent once they pause, and the microphone
opens again when the turn is over.
-}
type Voice
    = Muted
    | Tuning
    | Listening Json.Decode.Value
    | Thinking


{-| Whether there is a ChatGPT session to ask the model with: the app looks
in local storage when the page first opens. Signing in asks OpenAI for a code,
then whether the user entered it, as many times as fit in the 15 minutes it
lasts (`polls`), then trades what it got for the session. `copied` once the
code is in the clipboard.
-}
type Readiness
    = Unchecked
    | Checking
    | SignedOut
    | Requesting
    | Linking { code : Codex.Code, polls : Int, copied : Bool }
    | Exchanging
    | SignedIn Codex.Session


{-| The reply in progress: asked for (until TS hands over its
`AbortController`), then arriving, after the session is renewed if it was about
to expire. Events for any other id are from replies
this page already finished with. A message the model wants to send waits for
the user's word, and a file it wants to open for the file, with the calls that
came after it. A group waits for the user's word, and then for WhatsApp to
create it.
-}
type Turn
    = Idle
    | Renewing
    | Starting String
    | Arriving Arrival
    | Confirming { message : Tools.Message, rest : List LanguageModel.Call }
    | Opening { entry : Chat.Entry, stage : Stage, rest : List LanguageModel.Call }
    | Gathering { group : Tools.NewGroup, rest : List LanguageModel.Call }
    | Creating { group : Tools.NewGroup, rest : List LanguageModel.Call }


{-| A reply on its way: `partial` is what arrived so far, and `rest` the end
of the stream that isn't a whole event yet.
-}
type alias Arrival =
    { id : String
    , controller : Json.Decode.Value
    , rest : String
    , partial : LanguageModel.Answer
    }


{-| What a file still needs before a model can take it in: to get here, and to
be decoded by the browser (video and audio).
-}
type Stage
    = Downloading
    | Decoding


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
    | SignInFailed String
    | PromptFailed String
    | AbortFailed String
    | VoiceFailed String
    | CopyFailed String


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
    | Post { url : String, mime : String, body : String, expect : Http.Response String -> Msg } -- to OpenAI
    | SelectFile
    | ReadFile File.File
    | Delay Float Msg -- `Delay 0` lets the browser render before `msg`
    | SelectAttachments
    | ReadAttachments (List File.File)
    | ScrollToEnd MessageScroller.Behavior
    | MeasureTranscript
    | MarkPlace String -- a row's id
    | RestorePlace MessageScroller.Place
    | Focus String
    | Toasting (Cmd Msg) -- the toaster's timers and measuring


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

        Toasting cmd ->
            cmd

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

        Post request ->
            Http.request
                { method = "POST"
                , headers = []
                , url = request.url
                , body = Http.stringBody request.mime request.body
                , expect =
                    Http.expectStringResponse
                        (\result ->
                            case result of
                                Ok msg ->
                                    msg

                                Err impossible ->
                                    never impossible
                        )
                        (request.expect >> Ok)
                , timeout = Nothing
                , tracker = Nothing
                }

        SelectFile ->
            File.Select.file [] PickedFile

        ReadFile file ->
            readFile file |> Task.perform LoadedFile

        Delay ms msg ->
            Task.perform (\_ -> msg) (Process.sleep ms)

        SelectAttachments ->
            File.Select.files [] PickedAttachments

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
            entered (initApp server flags url)
                |> Tuple.mapBoth Running
                    (\effect ->
                        Batch
                            [ SendToJs (InteropDefinitions.ReadLocalStorage themeStorageKey)
                            , SendToJs (InteropDefinitions.OpenDatabase { name = "wagent.whatsapp" })
                            , effect
                            ]
                    )

        Err error ->
            ( FailedToBoot error, NoEffect )


{-| The scrolling element of the page's transcript: a chat's, or the assistant's.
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
    "wagent.theme"


codexStorageKey : String
codexStorageKey =
    "wagent.codex"


initApp : Client.Server -> InteropDefinitions.Flags -> Url.Url -> App
initApp server flags url =
    { route = Route.fromUrl url
    , scheme = flags.scheme
    , theme = Theme.System
    , error = Nothing
    , toaster = Toast.init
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
    , leaving = False
    , edits = 0
    , viewing = Nothing
    , player = Nothing
    , assistant =
        { model = Unchecked
        , history = []
        , prompt = ""
        , attached = []
        , files = []
        , sent = 0
        , turn = Idle
        , voice = Muted
        , heard = 0
        }
    }



-- UPDATE


type Msg
    = ClickedLink Browser.UrlRequest
    | UrlChanged Url.Url
    | GotToElm InteropDefinitions.ToElm
    | GotBadMessage Json.Decode.Error
    | PickedTheme Theme.Preference
    | GotToast (Toast.Msg Msg)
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
    | Resumed
    | ClickedAttach
    | PickedFile File.File
    | LoadedFile Tools.Attached
    | ClickedDownload Chat.Entry
    | ClickedPicture Chat.Entry
    | ClosedViewer
    | PressedKey String -- while a photo fills the page
    | ClickedPlay String
    | ClickedSpeed
    | Sought String Float
    | Played Float
    | Ended
    | ModifiedChat String AppState.Modification
    | ClickedAbout
    | ClickedLogout
    | CancelledLogout
    | ConfirmedLogout
    | StoppedTyping Int
    | VisibilityChanged Browser.Events.Visibility
    | ClickedSignIn
    | ClickedCopyCode
    | GotCode (Result String Codex.Code)
    | TimeToPoll
    | Polled (Result String (Maybe Codex.Grant))
    | GotSession (Result String Codex.Session)
    | Renewed (Result String Codex.Session)
    | ChangedPrompt String
    | ClickedAttachToPrompt
    | PickedAttachments File.File (List File.File)
    | LoadedAttachments (List Tools.Attached)
    | ClickedRemoveAttachment Int
    | SentPrompt
    | ClickedStop
    | ClickedVoice
    | Paused Int -- nothing more heard since the time with this count
    | ApprovedMessage
    | DeclinedMessage
    | ClickedNewChat


update : Msg -> Model -> ( Model, Effect )
update msg model =
    case model of
        Running app ->
            updateApp msg app
                |> answered app
                |> toasted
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
            if Route.fromUrl url == Route.Assistant then
                entered { app | route = Route.fromUrl url, edges = resting }

            else
                -- Nobody would know the microphone is open on another page.
                entered (voiced Muted { app | route = Route.fromUrl url, edges = resting })
                    |> Tuple.mapSecond (\effect -> Batch [ effect, quiet app.assistant.voice ])

        ClickedSignIn ->
            ( modelled Requesting app, post GotCode Codex.askCode )

        GotCode (Ok code) ->
            ( modelled (Linking { code = code, polls = ceiling (15 * 60 / code.interval), copied = False }) app
            , Delay (code.interval * 1000) TimeToPoll
            )

        ClickedCopyCode ->
            case app.assistant.model of
                Linking linking ->
                    ( app, SendToJs (InteropDefinitions.Copy { text = linking.code.user }) )

                _ ->
                    ( app, NoEffect )

        GotToElm InteropDefinitions.CopyOk ->
            case app.assistant.model of
                Linking linking ->
                    ( modelled (Linking { linking | copied = True }) app, NoEffect )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.CopyErr { error }) ->
            ( { app | error = Just (CopyFailed error) }, NoEffect )

        TimeToPoll ->
            case app.assistant.model of
                Linking linking ->
                    ( app, post Polled (Codex.poll linking.code) )

                _ ->
                    ( app, NoEffect )

        Polled (Ok Nothing) ->
            case app.assistant.model of
                Linking linking ->
                    if linking.polls <= 1 then
                        ( modelled SignedOut { app | error = Just (SignInFailed "The code expired. Sign in again.") }, NoEffect )

                    else
                        ( modelled (Linking { linking | polls = linking.polls - 1 }) app, Delay (linking.code.interval * 1000) TimeToPoll )

                _ ->
                    ( app, NoEffect )

        Polled (Ok (Just grant)) ->
            case app.assistant.model of
                Linking _ ->
                    ( modelled Exchanging app, post GotSession (Codex.exchange grant) )

                _ ->
                    ( app, NoEffect )

        GotSession (Ok session) ->
            -- Not after logging out meanwhile.
            if app.assistant.model == Exchanging then
                ( modelled (SignedIn session) app
                , SendToJs (InteropDefinitions.WriteLocalStorage { key = codexStorageKey, value = Just (Codex.encode session) })
                )

            else
                ( app, NoEffect )

        Renewed (Ok session) ->
            if app.assistant.turn == Renewing then
                prompted session (modelled (SignedIn session) app)
                    |> Tuple.mapSecond
                        (\effect ->
                            Batch
                                [ SendToJs (InteropDefinitions.WriteLocalStorage { key = codexStorageKey, value = Just (Codex.encode session) })
                                , effect
                                ]
                        )

            else
                ( app, NoEffect )

        Renewed (Err error) ->
            if app.assistant.turn == Renewing then
                -- The refresh token may be spent: signing in again gets a new one.
                ( modelled SignedOut (turned Idle { app | error = Just (SignInFailed error) })
                , SendToJs (InteropDefinitions.WriteLocalStorage { key = codexStorageKey, value = Nothing })
                )

            else
                ( app, NoEffect )

        GotCode (Err error) ->
            ( modelled SignedOut { app | error = Just (SignInFailed error) }, NoEffect )

        Polled (Err error) ->
            ( modelled SignedOut { app | error = Just (SignInFailed error) }, NoEffect )

        GotSession (Err error) ->
            ( modelled SignedOut { app | error = Just (SignInFailed error) }, NoEffect )

        GotToElm (InteropDefinitions.PromptStarted { id, controller }) ->
            if app.assistant.turn == Starting id then
                ( turned (Arriving { id = id, controller = controller, rest = "", partial = LanguageModel.nothing }) app, MeasureTranscript )

            else
                ( app, NoEffect )

        GotToElm (InteropDefinitions.PromptRefused { id, status, body }) ->
            app |> streamed id (\{ partial } -> ( concluded partial { app | error = Just (PromptFailed (LanguageModel.refusal status body)) }, NoEffect ))

        GotToElm (InteropDefinitions.PromptChunk { id, text }) ->
            app
                |> streamed id
                    (\arrival ->
                        let
                            ( events, rest ) =
                                LanguageModel.read (arrival.rest ++ text)

                            take event ( partial, failure ) =
                                case ( failure, event ) of
                                    ( Just _, _ ) ->
                                        ( partial, failure )

                                    ( Nothing, LanguageModel.Text more ) ->
                                        ( { partial | content = partial.content ++ more }, Nothing )

                                    ( Nothing, LanguageModel.Called call ) ->
                                        ( { partial | calls = partial.calls ++ [ call ] }, Nothing )

                                    ( Nothing, LanguageModel.Failed reason ) ->
                                        ( partial, Just reason )
                        in
                        case List.foldl take ( arrival.partial, Nothing ) events of
                            ( partial, Nothing ) ->
                                ( turned (Arriving { arrival | rest = rest, partial = partial }) app, NoEffect )

                            ( partial, Just reason ) ->
                                -- The turn is over: no need for what the server still sends.
                                ( concluded partial { app | error = Just (PromptFailed reason) }, SendToJs (InteropDefinitions.AbortPrompt arrival.controller) )
                    )

        GotToElm (InteropDefinitions.PromptOk { id }) ->
            app
                |> streamed id
                    (\{ partial } ->
                        let
                            -- Once a message is out, the model may leave it at that: the page shows what became of it.
                            settles =
                                case List.head (List.reverse app.assistant.history) of
                                    Just (LanguageModel.ToolResult result) ->
                                        Tools.sent result /= Nothing

                                    _ ->
                                        False
                        in
                        if partial == LanguageModel.nothing && settles then
                            ( turned Idle app, NoEffect )

                        else if partial == LanguageModel.nothing then
                            ( concluded partial { app | error = Just (PromptFailed "It had nothing to say. Try asking in another way.") }, NoEffect )

                        else if List.isEmpty partial.calls then
                            ( concluded partial app, NoEffect )

                        else
                            let
                                chat =
                                    app.assistant
                            in
                            -- What the calls find goes back to the model, until it answers.
                            work partial.calls { app | assistant = { chat | history = chat.history ++ [ LanguageModel.Assistant partial ] } }
                    )

        GotToElm (InteropDefinitions.PromptErr { id, error }) ->
            app |> streamed id (\{ partial } -> ( concluded partial { app | error = Just (PromptFailed error) }, NoEffect ))

        GotToElm InteropDefinitions.PromptAbortOk ->
            ( app, NoEffect )

        GotToElm (InteropDefinitions.PromptAbortErr { error }) ->
            ( { app | error = Just (AbortFailed error) }, NoEffect )

        ChangedPrompt prompt ->
            let
                chat =
                    app.assistant
            in
            ( { app | assistant = { chat | prompt = prompt } }, MeasureTranscript )

        ClickedAttachToPrompt ->
            ( app, SelectAttachments )

        PickedAttachments file files ->
            ( app, ReadAttachments (file :: files) )

        LoadedAttachments files ->
            let
                chat =
                    app.assistant
            in
            ( { app | assistant = { chat | attached = chat.attached ++ files } }, NoEffect )

        ClickedRemoveAttachment index ->
            let
                chat =
                    app.assistant
            in
            ( { app | assistant = { chat | attached = List.take index chat.attached ++ List.drop (index + 1) chat.attached } }, NoEffect )

        SentPrompt ->
            let
                chat =
                    app.assistant
            in
            case ( chat.model, chat.turn ) of
                ( SignedIn _, Idle ) ->
                    if String.isEmpty (String.trim chat.prompt) then
                        ( app, NoEffect )

                    else
                        ask
                            { app
                                | assistant =
                                    { chat
                                        | history =
                                            chat.history
                                                ++ [ LanguageModel.User
                                                        { content = chat.prompt
                                                        , images = List.filter isPicture chat.attached |> List.map .content
                                                        }
                                                   ]
                                        , files = chat.files ++ List.map (\file -> { at = List.length chat.history, file = file }) chat.attached
                                        , prompt = ""
                                        , attached = []

                                        -- Written while talking: it listens again after the answer.
                                        , voice =
                                            if chat.voice == Muted then
                                                Muted

                                            else
                                                Thinking
                                    }
                            }
                            |> Tuple.mapSecond (\effect -> Batch [ quiet chat.voice, effect, ScrollToEnd MessageScroller.Instant ])

                _ ->
                    ( app, NoEffect )

        ClickedStop ->
            case app.assistant.turn of
                Arriving { controller, partial } ->
                    -- The turn is over: what still comes of this reply is ignored.
                    ( concluded partial (voiced Muted app), Batch [ SendToJs (InteropDefinitions.AbortPrompt controller), MeasureTranscript ] )

                Opening { rest } ->
                    ( stopped ("open_file" :: List.map .name rest) (voiced Muted app), NoEffect )

                Creating { rest } ->
                    ( voiced Muted app |> settled "create_group" (Err "Stopped before WhatsApp answered: the group may have been created.") |> stopped (List.map .name rest), NoEffect )

                _ ->
                    ( app, NoEffect )

        ClickedVoice ->
            case ( app.assistant.model, app.assistant.voice ) of
                ( SignedIn _, Muted ) ->
                    if app.assistant.turn == Idle then
                        ( voiced Tuning app, SendToJs (InteropDefinitions.Listen { text = app.assistant.prompt }) )

                    else
                        ( voiced Thinking app, NoEffect )

                ( _, voice ) ->
                    ( voiced Muted app, quiet voice )

        GotToElm (InteropDefinitions.ListenStarted { recognition }) ->
            if app.assistant.voice == Tuning then
                ( voiced (Listening recognition) app, NoEffect )

            else
                -- The user changed their mind while the microphone opened.
                ( app, SendToJs (InteropDefinitions.StopListening recognition) )

        GotToElm (InteropDefinitions.ListenText { text }) ->
            let
                chat =
                    app.assistant
            in
            case chat.voice of
                Listening _ ->
                    ( { app | assistant = { chat | prompt = text, heard = chat.heard + 1 } }
                    , Batch [ Delay 2000 (Paused (chat.heard + 1)), MeasureTranscript ]
                    )

                _ ->
                    ( app, NoEffect )

        Paused heard ->
            case ( heard == app.assistant.heard, app.assistant.voice ) of
                ( True, Listening _ ) ->
                    updateApp SentPrompt app

                ( True, Tuning ) ->
                    -- The browser stopped listening during the pause.
                    updateApp SentPrompt app

                _ ->
                    ( app, NoEffect )

        GotToElm InteropDefinitions.ListenOk ->
            case app.assistant.voice of
                Listening _ ->
                    -- The browser stops by itself after a while: on with it.
                    ( voiced Tuning app, SendToJs (InteropDefinitions.Listen { text = app.assistant.prompt }) )

                _ ->
                    ( app, NoEffect )

        GotToElm (InteropDefinitions.ListenErr { error }) ->
            ( voiced Muted { app | error = Just (VoiceFailed error) }, NoEffect )

        GotToElm InteropDefinitions.ListenStopOk ->
            ( app, NoEffect )

        GotToElm (InteropDefinitions.ListenStopErr { error }) ->
            ( { app | error = Just (VoiceFailed error) }, NoEffect )

        ApprovedMessage ->
            case ( app.assistant.turn, app.whatsapp ) of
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
            case app.assistant.turn of
                Confirming { message, rest } ->
                    app |> settled (Tools.proposer message.content) (Err "Not sent: declined.") |> work rest

                Gathering { rest } ->
                    app |> settled "create_group" (Err "Not created: declined.") |> work rest

                _ ->
                    ( app, NoEffect )

        ClickedNewChat ->
            let
                chat =
                    app.assistant
            in
            case chat.turn of
                Idle ->
                    ( { app | assistant = { chat | history = [], files = [], prompt = "", attached = [] } }, NoEffect )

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

            else if key == codexStorageKey then
                case Maybe.map Codex.decode value of
                    Just (Ok session) ->
                        ( modelled (SignedIn session) app, NoEffect )

                    Just (Err reason) ->
                        ( modelled SignedOut { app | error = Just (ReadFailed { key = key, reason = reason }) }, NoEffect )

                    Nothing ->
                        ( modelled SignedOut app, NoEffect )

            else
                ( app, NoEffect )

        GotToElm (InteropDefinitions.LocalStorageReadErr { key, error }) ->
            ( (if key == codexStorageKey then
                modelled SignedOut

               else
                identity
              )
                { app | error = Just (ReadFailed { key = key, reason = error }) }
            , NoEffect
            )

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
                            step (Client.received data >> attend (ready.client ()) reading app.limit) ready app |> gathered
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
            let
                more =
                    { app | limit = app.limit + page }

                restore =
                    place |> Result.map RestorePlace |> Result.withDefault NoEffect
            in
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just jid ) ->
                    step (Client.preload jid more.limit) ready more |> Tuple.mapSecond (\effect -> Batch [ effect, restore ])

                _ ->
                    ( more, restore )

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
                        |> step (Client.pause >> andThen (Client.read jid) >> andThen (Client.subscribe jid) >> andThen (Client.preload jid page)) ready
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

        ClickedAbout ->
            ( app, PushUrl (Route.toPath Route.About) )

        ClickedLogout ->
            ( { app | leaving = True }, NoEffect )

        CancelledLogout ->
            ( { app | leaving = False }, NoEffect )

        ConfirmedLogout ->
            let
                chat =
                    app.assistant

                -- Whatever still comes of a turn or a sign-in under way is ignored.
                left =
                    { app
                        | leaving = False
                        , drafts = Dict.empty
                        , search = ""
                        , filter = All
                        , assistant = { chat | model = SignedOut, history = [], files = [], prompt = "", attached = [], turn = Idle, voice = Muted }
                    }

                ( next, unlinked ) =
                    case app.whatsapp of
                        Ready ready ->
                            step Client.unlink ready (open Nothing left)

                        _ ->
                            ( left, NoEffect )
            in
            ( next
            , Batch
                [ unlinked
                , SendToJs (InteropDefinitions.WriteLocalStorage { key = codexStorageKey, value = Nothing })
                , quiet chat.voice
                , case chat.turn of
                    Arriving { controller } ->
                        SendToJs (InteropDefinitions.AbortPrompt controller)

                    _ ->
                        NoEffect
                ]
            )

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

        GotToElm (InteropDefinitions.MediaDecodeOk { key, media }) ->
            decoded key (Ok media) app

        GotToElm (InteropDefinitions.MediaDecodeErr { key, error }) ->
            decoded key (Err error) app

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

        ClickedPicture entry ->
            case app.whatsapp of
                Ready ready ->
                    step (Client.download entry) ready { app | viewing = Just entry }

                _ ->
                    ( app, NoEffect )

        ClosedViewer ->
            ( { app | viewing = Nothing }, NoEffect )

        PressedKey key ->
            case ( app.whatsapp, app.viewing ) of
                ( Ready ready, Just entry ) ->
                    let
                        turn by =
                            case beside by entry (photos (ready.client ()) entry.chat) of
                                Just other ->
                                    step (Client.download other) ready { app | viewing = Just other }

                                Nothing ->
                                    ( app, NoEffect )
                    in
                    case key of
                        "Escape" ->
                            ( { app | viewing = Nothing }, NoEffect )

                        "ArrowLeft" ->
                            turn -1

                        "ArrowRight" ->
                            turn 1

                        _ ->
                            ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        ClickedPlay key ->
            ( { app
                | player =
                    Just
                        (case app.player of
                            Just player ->
                                if player.key == key then
                                    { player | playing = not player.playing, from = player.at, turn = player.turn + 1 }

                                else
                                    { player | key = key, playing = True, from = 0, at = 0, turn = player.turn + 1 }

                            Nothing ->
                                { key = key, playing = True, from = 0, at = 0, rate = 1, turn = 0 }
                        )
              }
            , NoEffect
            )

        ClickedSpeed ->
            ( { app
                | player =
                    app.player
                        |> Maybe.map
                            (\player ->
                                { player
                                    | rate =
                                        if player.rate == 1 then
                                            1.5

                                        else if player.rate == 1.5 then
                                            2

                                        else
                                            1
                                }
                            )
              }
            , NoEffect
            )

        Sought key seconds ->
            let
                player =
                    app.player |> Maybe.withDefault { key = key, playing = False, from = 0, at = 0, rate = 1, turn = 0 }
            in
            ( { app | player = Just { player | key = key, playing = player.playing && player.key == key, from = seconds, at = seconds, turn = player.turn + 1 } }, NoEffect )

        Played seconds ->
            ( { app | player = Maybe.map (\player -> { player | at = seconds }) app.player }, NoEffect )

        Ended ->
            -- It stays, at its start, with the speed it was played at.
            ( { app | player = Maybe.map (\player -> { player | playing = False, from = 0, at = 0 }) app.player }, NoEffect )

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

        GotToast toastMsg ->
            Toast.update GotToast toastMsg app.toaster
                |> Tuple.mapBoth (\toaster -> { app | toaster = toaster }) Toasting

        PickedTheme preference ->
            ( { app | theme = preference }
            , SendToJs
                (InteropDefinitions.WriteLocalStorage
                    { key = themeStorageKey
                    , value = Just (Theme.toString preference)
                    }
                )
            )


{-| Opening the assistant's page looks for a ChatGPT session, the first time.
Coming back to an open chat reads what arrived in it.
-}
entered : App -> ( App, Effect )
entered app =
    case ( app.route, app.assistant.model ) of
        ( Route.Assistant, Unchecked ) ->
            ( modelled Checking app, SendToJs (InteropDefinitions.ReadLocalStorage codexStorageKey) )

        ( Route.Home, _ ) ->
            case ( app.whatsapp, app.chat ) of
                ( Ready ready, Just jid ) ->
                    step (Client.read jid >> andThen (Client.subscribe jid) >> andThen (Client.preload jid app.limit)) ready app

                _ ->
                    ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| Asks the model for what comes next in the conversation, with the WhatsApp
tools, once the session is renewed if it's about to expire.
-}
ask : App -> ( App, Effect )
ask app =
    case app.assistant.model of
        SignedIn session ->
            if Codex.expiring app.clock.now session then
                ( turned Renewing app, post Renewed (Codex.refresh session.refresh) )

            else
                prompted session app

        _ ->
            ( turned Idle app, NoEffect )


prompted : Codex.Session -> App -> ( App, Effect )
prompted session app =
    let
        chat =
            app.assistant

        id =
            String.fromInt (chat.sent + 1)
    in
    ( { app | assistant = { chat | sent = chat.sent + 1, turn = Starting id } }
    , SendToJs
        (InteropDefinitions.Prompt
            { id = id
            , token = session.access
            , account = session.account
            , body =
                LanguageModel.request
                    { system = Tools.system app.clock
                    , tools = Tools.all
                    , messages = List.indexedMap (numbered chat.files) chat.history
                    }
            }
        )
    )


post : (Result String a -> Msg) -> Codex.Request a -> Effect
post toMsg request =
    Post { url = request.url, mime = request.mime, body = request.body, expect = request.expect >> toMsg }


{-| Runs the model's tool calls in order, then asks it what comes next. One
that writes to somebody stops there until the user decides.
-}
work : List LanguageModel.Call -> App -> ( App, Effect )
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
            case Tools.run app.clock (List.map .file app.assistant.files) whatsapp call of
                Tools.Answered content ->
                    work rest (returned { name = call.name, content = content, images = [], audio = Nothing } app)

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

        [] ->
            ask app


{-| A prompt with the files that came with it, by the numbers `send_message`
takes.
-}
numbered : List { at : Int, file : Tools.Attached } -> Int -> LanguageModel.Message -> LanguageModel.Message
numbered files at message =
    let
        mine =
            List.indexedMap Tuple.pair files |> List.filter (\( _, file ) -> file.at == at)
    in
    case ( message, mine ) of
        ( LanguageModel.User user, _ :: _ ) ->
            LanguageModel.User
                { user
                    | content =
                        user.content
                            ++ "\n\n[Attached files: "
                            ++ String.join ", " (List.map (\( index, { file } ) -> String.fromInt (index + 1) ++ ". " ++ file.name ++ " (" ++ file.mimetype ++ ")") mine)
                            ++ "]"
                }

        _ ->
            message


isPicture : Tools.Attached -> Bool
isPicture file =
    Media.kindOf file.mimetype == Message.Image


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


{-| Ends the turn, answering the calls that were left: ones without an answer
would confuse the model.
-}
stopped : List String -> App -> App
stopped calls app =
    List.foldl (\name -> returned { name = name, content = Tools.report (Err "Stopped by the user."), images = [], audio = Nothing }) app calls
        |> turned Idle


{-| Goes on once WhatsApp created the group the model asked for, or didn't.
-}
gathered : ( App, Effect ) -> ( App, Effect )
gathered ( app, effect ) =
    case ( app.assistant.turn, app.whatsapp ) of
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
    case ( app.assistant.turn, app.whatsapp ) of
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
                                opened { images = [ file ], audio = Nothing, seconds = Nothing, notes = [] } app |> work rest

                        Media.Failed reason ->
                            unopened ("The file couldn't be downloaded: " ++ reason ++ ". WhatsApp doesn't keep old files forever.") app |> work rest

                        _ ->
                            ( app, NoEffect )

                _ ->
                    ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| The browser decoded a video or an audio, or couldn't.
-}
decoded : String -> Result String InteropDefinitions.Decoded -> App -> ( App, Effect )
decoded key result app =
    case app.assistant.turn of
        Opening ({ entry, rest } as opening) ->
            case ( opening.stage == Decoding && Media.key entry == key, result ) of
                ( True, Ok media ) ->
                    opened
                        { images = media.frames
                        , audio = media.audio
                        , seconds = Just media.seconds
                        , notes =
                            if media.audio == Nothing then
                                [ "There is nothing to hear in it." ]

                            else
                                []
                        }
                        app
                        |> work rest

                ( True, Err error ) ->
                    unopened ("The browser can't play this file: " ++ error) app |> work rest

                ( False, _ ) ->
                    ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| Hands the model a file, with its pictures and its sound.
-}
opened : Tools.File -> App -> App
opened file =
    returned { name = "open_file", content = Tools.opened file, images = file.images, audio = file.audio }


unopened : String -> App -> App
unopened reason =
    returned { name = "open_file", content = Tools.report (Err reason), images = [], audio = Nothing }


modelled : Readiness -> App -> App
modelled model app =
    let
        chat =
            app.assistant
    in
    { app | assistant = { chat | model = model } }


turned : Turn -> App -> App
turned turn app =
    let
        chat =
            app.assistant
    in
    { app | assistant = { chat | turn = turn } }


voiced : Voice -> App -> App
voiced voice app =
    let
        chat =
            app.assistant
    in
    { app | assistant = { chat | voice = voice } }


{-| Lets go of the microphone, if this voice has it.
-}
quiet : Voice -> Effect
quiet voice =
    case voice of
        Listening recognition ->
            SendToJs (InteropDefinitions.StopListening recognition)

        _ ->
            NoEffect


{-| Once the turn the user talked in is over, however it ended, it is their
turn to talk again. After an error the talk is over.
-}
answered : App -> ( App, Effect ) -> ( App, Effect )
answered before ( app, effect ) =
    if app.assistant.voice == Thinking && app.assistant.turn == Idle then
        if app.error == before.error then
            ( voiced Tuning app, Batch [ effect, SendToJs (InteropDefinitions.Listen { text = app.assistant.prompt }) ] )

        else
            ( voiced Muted app, effect )

    else
        ( app, effect )


returned : { name : String, content : String, images : List Bytes.Bytes, audio : Maybe Bytes.Bytes } -> App -> App
returned result app =
    let
        chat =
            app.assistant
    in
    { app | assistant = { chat | history = chat.history ++ [ LanguageModel.ToolResult result ] } }


{-| What became of the message that waited for the user's word, for the tool
that wrote it.
-}
settled : String -> Result String String -> App -> App
settled tool result =
    returned { name = tool, content = Tools.report result, images = [], audio = Nothing }


{-| Takes a piece of the reply in, unless it's from one this page already
finished with. The transcript may have grown.
-}
streamed : String -> (Arrival -> ( App, Effect )) -> App -> ( App, Effect )
streamed id take app =
    case app.assistant.turn of
        Arriving arrival ->
            if id == arrival.id then
                take arrival |> Tuple.mapSecond (\effect -> Batch [ effect, MeasureTranscript ])

            else
                ( app, NoEffect )

        _ ->
            ( app, NoEffect )


{-| Ends the turn with this answer: a finished one, or what arrived of a
stopped or failed one. Calls nobody will answer would confuse the model later.
-}
concluded : LanguageModel.Answer -> App -> App
concluded answer app =
    let
        chat =
            app.assistant
    in
    { app
        | assistant =
            { chat
                | history =
                    if String.isEmpty answer.content then
                        chat.history

                    else
                        chat.history ++ [ LanguageModel.Assistant { answer | calls = [] } ]
                , turn = Idle
            }
    }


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
        , viewing = Nothing
        , player =
            if chat == app.chat then
                app.player

            else
                Nothing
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


{-| Then, with a chat open, reads what arrived in it straight away, fetches
the photos and voice messages among the `limit` messages it shows, and once
(back) online asks for its presence, which a new connection doesn't send.
-}
attend : Client.Client -> Maybe String -> Int -> ( Client.Client, List Client.Out ) -> ( Client.Client, List Client.Out )
attend before chat limit ( client, outs ) =
    case chat of
        Just jid ->
            ( client, outs )
                |> andThen (Client.read jid)
                |> andThen (Client.preload jid limit)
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
                , case app.viewing of
                    Just _ ->
                        Browser.Events.onKeyDown (Json.Decode.map PressedKey (Json.Decode.field "key" Json.Decode.string))

                    Nothing ->
                        Sub.none
                , Toast.subscriptions GotToast app.toaster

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
            { title = "wagent"
            , body = [ viewApp app ]
            }

        FailedToBoot error ->
            { title = "wagent – failed to start"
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
        , Toast.view GotToast app.toaster
        ]


{-| An error becomes a toast that stays until it is closed.
-}
toasted : ( App, Effect ) -> ( App, Effect )
toasted ( app, effect ) =
    case app.error of
        Just error ->
            Toast.update GotToast (Toast.add (toast error)) app.toaster
                |> Tuple.mapBoth (\toaster -> { app | error = Nothing, toaster = toaster }) (\cmd -> Batch [ effect, Toasting cmd ])

        Nothing ->
            ( app, effect )


toast : Error -> Toast.Toast Toast.Ready Msg
toast error =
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

                SignInFailed reason ->
                    ( "Couldn't sign in to ChatGPT.", reason )

                PromptFailed reason ->
                    ( "The assistant couldn't answer.", reason )

                AbortFailed reason ->
                    ( "Couldn't stop the assistant's answer.", reason )

                VoiceFailed reason ->
                    ( "Couldn't talk with the assistant.", reason )

                CopyFailed reason ->
                    ( "Couldn't copy the code.", reason )
    in
    Toast.new
        |> Toast.title summary
        |> Toast.description details
        |> Toast.error
        |> Toast.highPriority
        |> Toast.timeout 0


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
        , link Route.Assistant "Assistant" Phosphor.robot
        , div [ class "mt-auto flex flex-col items-center gap-1" ]
            [ viewMenu
                (case app.whatsapp of
                    Ready { client } ->
                        Just (client ())

                    _ ->
                        Nothing
                )
                (case app.assistant.model of
                    SignedIn _ ->
                        True

                    _ ->
                        False
                )
                app.theme
                app.leaving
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


{-| The menu at the foot of the rail: who we are to our contacts and how the
connection is doing, the theme, the about page, and logging out of WhatsApp
and ChatGPT (asked twice: it deletes what this browser has).
-}
viewMenu : Maybe Client.Client -> Bool -> Theme.Preference -> Bool -> Html Msg
viewMenu client chatgpt current leaving =
    let
        glyph preference =
            case preference of
                Theme.Fixed Theme.Light ->
                    Phosphor.sun

                Theme.Fixed Theme.Dark ->
                    Phosphor.moon

                Theme.System ->
                    Phosphor.monitor

        account =
            client
                |> Maybe.andThen
                    (\c ->
                        Client.linkedTo c
                            |> Maybe.map
                                (\paired ->
                                    let
                                        shown =
                                            Maybe.withDefault (Name.address c paired.jid) paired.name
                                    in
                                    { jid = paired.jid
                                    , shown = shown
                                    , status =
                                        case Client.status c of
                                            Client.Online ->
                                                ( "Online as " ++ shown, "bg-primary!" )

                                            Client.Busy label ->
                                                ( label, "bg-muted-foreground!" )

                                            Client.Failed reason ->
                                                ( reason, "bg-destructive!" )

                                            _ ->
                                                ( "Offline", "bg-muted-foreground!" )
                                    }
                                )
                    )

        themes =
            DropdownMenu.label [ text "Theme" ]
                :: List.map
                    (\preference ->
                        DropdownMenu.radioItem (preference == current)
                            [ onClick (PickedTheme preference) ]
                            [ icon (glyph preference), text (Theme.toString preference) ]
                    )
                    Theme.all

        about =
            [ DropdownMenu.separator
            , DropdownMenu.item [ onClick ClickedAbout ] [ icon Phosphor.info, text "About" ]
            ]

        logout =
            if account /= Nothing || chatgpt then
                [ DropdownMenu.separator
                , DropdownMenu.item [ onClick ClickedLogout ] [ icon Phosphor.signOut, text "Logout" ]
                    |> DropdownMenu.destructive
                ]

            else
                []
    in
    div [ class "contents" ]
        [ DropdownMenu.new
            |> DropdownMenu.id "menu"
            |> DropdownMenu.trigger
                (case account of
                    Just _ ->
                        [ attribute "aria-label" "Menu"
                        , title "Menu"
                        , class "mt-1 rounded-full outline-none focus-visible:ring-3 focus-visible:ring-ring/50"
                        ]

                    Nothing ->
                        attribute "aria-label" "Menu"
                            :: title "Menu"
                            :: class "size-9! text-muted-foreground"
                            :: Button.toAttributes
                                (Button.new
                                    |> Button.ghost
                                    |> Button.large
                                )
                )
                [ case account of
                    Just { jid, shown, status } ->
                        avatar jid shown
                            |> Avatar.badge [ class (Tuple.second status) ] []
                            |> Avatar.toHtml []

                    Nothing ->
                        glyphOf Phosphor.Regular "size-5" Phosphor.userCircle
                ]
            |> DropdownMenu.content
                (case account of
                    Just { status } ->
                        DropdownMenu.label [ text (Tuple.first status) ]
                            :: DropdownMenu.separator
                            :: themes
                            ++ about
                            ++ logout

                    Nothing ->
                        themes ++ about ++ logout
                )
            |> DropdownMenu.right
            |> DropdownMenu.alignEnd
            |> DropdownMenu.toHtml [ class "w-52" ]
        , AlertDialog.new
            |> AlertDialog.id "logout"
            |> AlertDialog.open leaving CancelledLogout
            |> AlertDialog.title [ text "Log out?" ]
            |> AlertDialog.description [ text "Unlinks WhatsApp, deletes everything stored here and signs you out of ChatGPT." ]
            |> AlertDialog.cancel
                (Button.new
                    |> Button.text "Stay logged in"
                    |> Button.outline
                )
            |> AlertDialog.action ConfirmedLogout
                (Button.new
                    |> Button.text "Log out and delete"
                    |> Button.destructive
                )
            |> AlertDialog.toHtml []
        ]


viewPage : App -> List (Html Msg)
viewPage app =
    case app.route of
        Route.Home ->
            viewWhatsApp app

        Route.About ->
            [ Empty.new
                |> Empty.icon (icon Phosphor.chatsCircle)
                |> Empty.title [ text "wagent" ]
                |> Empty.description [ text "A WhatsApp Web client written in Elm, with an assistant that runs on Codex, with your ChatGPT account. Built with elmcn, Vite, elm-ts-interop and Tailwind, run with Bun." ]
                |> Empty.toHtml []
            ]

        Route.Assistant ->
            viewAssistant app.whatsapp app.assistant app.edges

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


{-| Stands where an `Empty` will: its icon, title and description.
-}
viewWaiting : String -> Html msg
viewWaiting label =
    div [ attribute "role" "status", attribute "aria-label" label, class "flex w-full min-w-0 flex-1 flex-col items-center justify-center gap-4 p-6" ]
        [ Skeleton.view [ class "size-8 rounded-lg" ]
        , Skeleton.view [ class "h-5 w-48 max-w-full" ]
        , Skeleton.view [ class "h-4 w-72 max-w-full" ]
        ]


{-| Stands where the chats will: the list's search, filters and rows, beside
the pane a chat opens in.
-}
viewChatsLoading : List (Html msg)
viewChatsLoading =
    [ aside
        [ attribute "role" "status"
        , attribute "aria-label" "Loading your chats…"
        , class "flex w-80 shrink-0 flex-col border-r bg-background max-md:w-full max-md:border-r-0"
        ]
        [ div [ class "grid gap-2 px-2 pt-2 pb-1.5" ]
            [ Skeleton.view [ class "h-8 w-full" ]
            , Skeleton.view [ class "h-6 w-56" ]
            ]
        , div [ class "min-h-0 flex-1 overflow-hidden pb-2" ]
            (List.repeat 12
                (div [ class "flex w-full items-center gap-2.5 px-3 py-1.5" ]
                    [ Skeleton.view [ class "size-9 shrink-0 rounded-full" ]
                    , div [ class "grid min-w-0 flex-1 gap-1.5 py-[0.2125rem]" ]
                        [ Skeleton.view [ class "h-3.5 w-32" ]
                        , Skeleton.view [ class "h-3 w-48" ]
                        ]
                    ]
                )
            )
        ]
    , div [ class "flex-1 bg-wallpaper max-md:hidden" ] []
    ]



-- VIEW: WHATSAPP


viewWhatsApp : App -> List (Html Msg)
viewWhatsApp app =
    case app.whatsapp of
        OpeningDatabase _ _ ->
            viewChatsLoading

        ReadingDatabase _ _ _ ->
            viewChatsLoading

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
                                            [ ( jid, Html.Lazy.lazy6 viewTranscript client jid app.limit app.edges app.clock app.player ) ]
                                        , viewComposer client jid app.mode app.draft
                                        ]
                                    , if app.details then
                                        Html.Lazy.lazy3 viewDetails client jid app.clock

                                      else
                                        text ""
                                    , case app.viewing of
                                        Just entry ->
                                            Html.Lazy.lazy3 viewViewer client app.clock entry

                                        Nothing ->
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
                    [ viewLinking (Client.status client) ]


{-| Linking a phone, by QR.
-}
viewLinking : Client.Status -> Html Msg
viewLinking status =
    let
        link label =
            Button.new
                |> Button.text label
                |> Button.startIcon (icon Phosphor.qrCode)
                |> Button.toHtml [ onClick ClickedLinkWhatsApp ]

        content =
            case status of
                Client.Busy label ->
                    -- as big as the QR it waits for
                    [ Skeleton.view [ class "size-66 rounded-lg" ]
                    , p [ attribute "role" "status", class "text-muted-foreground" ] [ text label ]
                    ]

                Client.ShowQr data ->
                    [ case QRCode.fromString data of
                        Ok qr ->
                            div [ id "qr", class "rounded-lg bg-white p-3 ring-1 ring-border [&_svg]:size-60" ] [ QRCode.toSvg [] qr ]

                        Err _ ->
                            p [] [ text "Couldn't draw the QR code." ]
                    , p [ class "text-muted-foreground" ] [ text "WhatsApp → Settings → Linked devices → Link a device" ]
                    ]

                Client.Failed reason ->
                    [ Alert.new
                        |> Alert.destructive
                        |> Alert.icon (icon Phosphor.warningCircle)
                        |> Alert.title [ text reason ]
                        |> Alert.toHtml [ class "w-auto!" ]
                    , link "Try again"
                    ]

                _ ->
                    [ link "Link WhatsApp" ]
    in
    Empty.new
        |> Empty.icon (icon Phosphor.qrCode)
        |> Empty.title [ text "Link a device" ]
        |> Empty.description [ text "Your keys and messages stay in this browser." ]
        |> Empty.content content
        |> Empty.toHtml []


{-| How the connection is doing, unless all is well: the chats stay readable,
and stay where they are (it floats over the foot of the list).
-}
viewConnection : Client.Status -> Html Msg
viewConnection status =
    case status of
        Client.Busy label ->
            div [ attribute "role" "status", class "absolute inset-x-2 bottom-2 z-10 flex items-center gap-2 rounded-md border bg-muted px-3 py-1.5 text-xs text-muted-foreground shadow-sm" ]
                [ Spinner.view [ class "size-3!" ], text label ]

        Client.Failed reason ->
            div [ attribute "role" "alert", class "absolute inset-x-2 bottom-2 z-10 flex items-center gap-2 rounded-md border border-destructive/30 bg-background px-3 py-1.5 text-xs text-destructive shadow-sm" ]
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
        , class "relative flex w-80 shrink-0 flex-col border-r bg-background max-md:w-full max-md:border-r-0"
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

        -- Keyed: a chat that moves up is one row moved, not every row above it rewritten.
        , Html.Keyed.ul [ id "chats", class "min-h-0 flex-1 scrollbar-thin overflow-y-auto pb-2" ]
            (List.map (\chat -> ( "chat:" ++ chat.summary.jid, viewSummary client clock (open_ == Just chat.summary.jid) (Dict.get chat.summary.jid drafts) chat )) shown
                ++ (if List.isEmpty others then
                        []

                    else
                        ( "contacts", heading "Contacts" )
                            :: List.map (\( jid, name ) -> ( "contact:" ++ jid, startRow jid name (Name.address client jid) (avatar jid name |> Avatar.toHtml [ class "size-9!" ]) )) others
                   )
                ++ List.map
                    (\phone ->
                        ( "number:" ++ phone
                        , startRow (phone ++ "@" ++ Jid.server)
                            ("Message +" ++ phone)
                            "Start a chat with this number"
                            (span [ class "grid size-9 shrink-0 place-items-center rounded-full bg-primary text-primary-foreground" ] [ glyphOf Phosphor.Regular "size-4" Phosphor.paperPlaneRight ])
                        )
                    )
                    number
                ++ (if List.isEmpty shown && List.isEmpty others && List.isEmpty number then
                        [ ( "empty"
                          , li [ class "px-6 py-10 text-center text-muted-foreground" ]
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
                          )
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
viewTranscript : Client.Client -> String -> Int -> Edges -> When.Clock -> Maybe Player -> Html Msg
viewTranscript client jid limit edges clock player =
    let
        entries =
            Chat.messages jid (Client.chats client)

        hidden =
            List.length entries - limit

        shown =
            List.drop hidden entries

        textOf id =
            Chat.get jid id (Client.chats client) |> Maybe.map (gist client >> Tuple.second)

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
                ++ [ viewEntry client clock textOf opens player entry ]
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
viewEntry : Client.Client -> When.Clock -> (String -> Maybe String) -> Bool -> Maybe Player -> Chat.Entry -> MessageScroller.Item Msg
viewEntry client clock textOf opens player entry =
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
                    attachment |> Maybe.map (viewAttachment player entry) |> Maybe.withDefault (text "")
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
            ++ button "Reply" (icon Phosphor.arrowBendUpLeft) (ClickedReply entry.id)
            :: (if entry.fromMe then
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


{-| A photo, a sticker or a voice message as WhatsApp shows them, which come
by themselves. Any other file once it is here (players for audio and video, a
download link for documents), else its thumbnail and a button to fetch it.
-}
viewAttachment : Maybe Player -> Chat.Entry -> Media.Attachment -> Html Msg
viewAttachment player entry attachment =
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
        [ case ( media.kind, media.voice, attachment.content ) of
            ( Message.Image, _, _ ) ->
                viewPhoto entry attachment

            ( Message.Sticker, _, Media.Ready bytes ) ->
                Html.Lazy.lazy4 viewPicture "size-32" "Sticker" mimetype bytes

            ( Message.Sticker, _, _ ) ->
                button [ type_ "button", onClick (ClickedDownload entry), attribute "aria-label" "Download sticker", class "block" ]
                    [ Skeleton.view [ class "size-32 rounded-md" ] ]

            ( Message.Audio, Just voice, _ ) ->
                viewVoice player entry mimetype voice attachment.content

            ( Message.Video, _, Media.Ready bytes ) ->
                Html.Lazy.lazy2 viewVideo mimetype bytes

            ( Message.Audio, Nothing, Media.Ready bytes ) ->
                div [ class "w-64 max-w-full" ] [ Html.Lazy.lazy2 viewPlayer mimetype bytes ]

            ( Message.Document, _, Media.Ready bytes ) ->
                Html.Lazy.lazy4 viewSaved name (Maybe.withDefault "file" media.name) mimetype bytes

            ( _, _, Media.Remote ) ->
                file
                    |> Attachment.description mimetype
                    |> Attachment.actions [ fetch "Download" ]
                    |> Attachment.toHtml []
                    |> withThumbnail

            ( _, _, Media.Downloading ) ->
                file
                    |> Attachment.description "Downloading…"
                    |> Attachment.processing
                    |> Attachment.toHtml []
                    |> withThumbnail

            ( _, _, Media.Failed reason ) ->
                file
                    |> Attachment.description ("Couldn't get the file: " ++ reason)
                    |> Attachment.error
                    |> Attachment.actions [ fetch "Try again" ]
                    |> Attachment.toHtml []
                    |> withThumbnail
        ]


{-| These turn a file into a `data:` URL, which is a lot of work for a big
one: they are drawn lazily, so only when the file changes.
-}
viewPicture : String -> String -> String -> Bytes.Bytes -> Html msg
viewPicture classes described mimetype bytes =
    img [ src (dataUrl mimetype bytes), alt described, class classes ] []


viewVideo : String -> Bytes.Bytes -> Html msg
viewVideo mimetype bytes =
    video [ src (dataUrl mimetype bytes), controls True, class "max-h-64 max-w-full rounded-md" ] []


viewSaved : String -> String -> String -> Bytes.Bytes -> Html msg
viewSaved name filename mimetype bytes =
    Attachment.new
        |> Attachment.title name
        |> Attachment.icon (icon Phosphor.fileText)
        |> Attachment.small
        |> Attachment.description (mimetype ++ " · click to save")
        |> Attachment.link [ href (dataUrl mimetype bytes), download filename, attribute "aria-label" ("Save " ++ name) ]
        |> Attachment.toHtml []


{-| A photo in the box it will fill, so that nothing moves when it arrives:
the message says its size, or else its thumbnail has its shape. Until it is
here, the blurred thumbnail shows. Once it is, a click opens it.
-}
viewPhoto : Chat.Entry -> Media.Attachment -> Html Msg
viewPhoto entry { media, content } =
    let
        boxed =
            case ( media.size, media.thumbnail ) of
                ( Nothing, Nothing ) ->
                    False

                _ ->
                    True

        frame =
            case ( media.size, content ) of
                ( Just { width, height }, _ ) ->
                    let
                        ratio =
                            clamp 0.5 2 (toFloat width / toFloat height)
                    in
                    [ class "max-w-full"
                    , style "width" (String.fromInt (round (320 * min 1 ratio)) ++ "px")
                    , style "aspect-ratio" (String.fromFloat ratio)
                    ]

                ( Nothing, Media.Ready _ ) ->
                    [ class "w-64 max-w-full" ]

                ( Nothing, _ ) ->
                    [ class "w-64 max-w-full", classList [ ( "aspect-4/3", not boxed ) ] ]

        thumbnail =
            case media.thumbnail of
                Just bytes ->
                    img
                        [ src (dataUrl "image/jpeg" bytes)
                        , alt ""
                        , class "scale-110 blur-sm"
                        , class
                            (if media.size == Nothing then
                                "block w-full"

                             else
                                "absolute inset-0 size-full object-cover"
                            )
                        ]
                        []

                Nothing ->
                    text ""

        badge inside =
            span [ class "absolute inset-0 grid place-items-center" ]
                [ span [ class "grid size-10 place-items-center rounded-full bg-foreground/60 text-background" ] [ inside ] ]

        ( name, action, front ) =
            case content of
                Media.Ready bytes ->
                    ( "Open photo"
                    , [ onClick (ClickedPicture entry) ]
                    , Html.Lazy.lazy4 viewPicture
                        (if boxed then
                            "absolute inset-0 size-full object-cover"

                         else
                            "block w-full"
                        )
                        (Maybe.withDefault "Photo" (caption entry media))
                        (Maybe.withDefault "image/jpeg" media.mimetype)
                        bytes
                    )

                Media.Remote ->
                    ( "Download photo", [ onClick (ClickedDownload entry) ], badge (glyphOf Phosphor.Regular "size-5" Phosphor.downloadSimple) )

                Media.Downloading ->
                    ( "Downloading photo", [ disabled True ], badge (Spinner.view [ class "size-5!" ]) )

                Media.Failed reason ->
                    ( "Try again: " ++ reason, [ onClick (ClickedDownload entry) ], badge (glyphOf Phosphor.Regular "size-5" Phosphor.arrowClockwise) )
    in
    button
        ([ type_ "button", attribute "aria-label" name, title name, class "relative block overflow-hidden rounded-md bg-muted" ] ++ action ++ frame)
        [ thumbnail, front ]


{-| A voice message: how loud it is along the way, which is also where to
click to play it from there, with how long it is, or how far it got.
-}
viewVoice : Maybe Player -> Chat.Entry -> String -> Message.Voice -> Media.Content -> Html Msg
viewVoice player entry mimetype voice content =
    let
        key =
            Media.key entry

        active =
            player
                |> Maybe.andThen
                    (\current ->
                        if current.key == key then
                            Just current

                        else
                            Nothing
                    )

        total =
            toFloat (max 1 voice.seconds)

        reached =
            active |> Maybe.map .at |> Maybe.withDefault 0

        bars =
            case levels voice.waveform of
                [] ->
                    List.repeat 48 0

                heard ->
                    heard

        control name weight glyph attrs =
            Button.new
                |> Button.icon (glyphOf weight "" glyph)
                |> Button.label name
                |> Button.ghost
                |> Button.small
                |> Button.rounded
                |> Button.toHtml attrs

        seek =
            case content of
                Media.Ready _ ->
                    [ class "cursor-pointer"
                    , on "click"
                        (Json.Decode.map2 (\x width -> Sought key (clamp 0 total (total * x / width)))
                            (Json.Decode.field "offsetX" Json.Decode.float)
                            (Json.Decode.at [ "currentTarget", "clientWidth" ] Json.Decode.float)
                        )
                    ]

                _ ->
                    []
    in
    div [ class "flex w-64 max-w-full items-center gap-1.5 pt-1" ]
        [ case content of
            Media.Ready _ ->
                if Maybe.map .playing active == Just True then
                    control "Pause voice message" Phosphor.Fill Phosphor.pause [ onClick (ClickedPlay key) ]

                else
                    control "Play voice message" Phosphor.Fill Phosphor.play [ onClick (ClickedPlay key) ]

            Media.Remote ->
                control "Download voice message" Phosphor.Regular Phosphor.downloadSimple [ onClick (ClickedDownload entry) ]

            Media.Downloading ->
                span [ class "grid size-8 shrink-0 place-items-center" ] [ Spinner.view [] ]

            Media.Failed reason ->
                control ("Try again: " ++ reason) Phosphor.Regular Phosphor.arrowClockwise [ onClick (ClickedDownload entry), title ("Try again: " ++ reason) ]
        , div [ class "grid min-w-0 flex-1 grid-cols-1 gap-0.5" ]
            [ div
                ([ attribute "role" "slider"
                 , attribute "aria-label" "Position"
                 , attribute "aria-valuemin" "0"
                 , attribute "aria-valuemax" (String.fromInt voice.seconds)
                 , attribute "aria-valuenow" (String.fromInt (floor reached))
                 , class "flex h-6 items-center gap-px"
                 ]
                    ++ seek
                )
                (List.indexedMap
                    (\index level ->
                        span
                            [ class "pointer-events-none flex-1 rounded-full"
                            , classList
                                [ ( "bg-primary", (toFloat index + 0.5) / toFloat (List.length bars) <= reached / total )
                                , ( "bg-foreground/30", (toFloat index + 0.5) / toFloat (List.length bars) > reached / total )
                                ]
                            , style "height" (String.fromInt (clamp 10 100 level) ++ "%")
                            ]
                            []
                    )
                    bars
                )
            , div [ class "flex h-5 items-center justify-between text-[10px] text-foreground/60 tabular-nums" ]
                (case active of
                    Just current ->
                        [ span [] [ text (minutes (floor current.at)) ]
                        , Button.new
                            |> Button.text
                                (if current.rate == 1 then
                                    "1×"

                                 else
                                    String.fromFloat current.rate ++ "×"
                                )
                            |> Button.outline
                            |> Button.extraSmall
                            |> Button.rounded
                            |> Button.toHtml [ onClick ClickedSpeed, attribute "aria-label" "Playback speed", class "h-5! px-1.5! text-[10px]!" ]
                        ]

                    Nothing ->
                        [ span [] [ text (minutes voice.seconds) ] ]
                )
            ]
        , case ( active, content ) of
            ( Just current, Media.Ready bytes ) ->
                if current.playing then
                    Html.Keyed.node "div"
                        [ class "hidden" ]
                        [ ( String.fromInt current.turn, Html.Lazy.lazy4 viewSound mimetype bytes current.from current.rate ) ]

                else
                    text ""

            _ ->
                text ""
        ]


{-| The sound of the voice message that plays: it starts by itself, `from`
there. `src` comes first: loading puts the speed back to the default one.
-}
viewSound : String -> Bytes.Bytes -> Float -> Float -> Html Msg
viewSound mimetype bytes from rate =
    audio
        [ src (dataUrl mimetype bytes)
        , autoplay True
        , property "currentTime" (Json.Encode.float from)
        , property "defaultPlaybackRate" (Json.Encode.float rate)
        , property "playbackRate" (Json.Encode.float rate)
        , on "timeupdate" (Json.Decode.map Played (Json.Decode.at [ "target", "currentTime" ] Json.Decode.float))
        , on "ended" (Json.Decode.succeed Ended)
        , on "error" (Json.Decode.succeed Ended)
        ]
        []


{-| A voice message's waveform: how loud each part of it is, from 0 to 100.
-}
levels : Bytes.Bytes -> List Int
levels bytes =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width bytes, [] )
            (\( left, heard ) ->
                if left <= 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done (List.reverse heard))

                else
                    Bytes.Decode.map (\level -> Bytes.Decode.Loop ( left - 1, level :: heard )) Bytes.Decode.unsignedInt8
            )
        )
        bytes
        |> Maybe.withDefault []


{-| Seconds as `1:09`.
-}
minutes : Int -> String
minutes seconds =
    String.fromInt (seconds // 60) ++ ":" ++ String.padLeft 2 '0' (String.fromInt (modBy 60 seconds))


{-| The photos of a chat, oldest first: what the viewer steps through.
-}
photos : Client.Client -> String -> List Chat.Entry
photos client jid =
    Chat.messages jid (Client.chats client)
        |> List.filter
            (\entry ->
                (entry.revision /= Chat.Deleted)
                    && (Client.attachment entry client |> Maybe.map (\{ media } -> media.kind == Message.Image) |> Maybe.withDefault False)
            )


{-| The entry `by` places after one, in a list.
-}
beside : Int -> Chat.Entry -> List Chat.Entry -> Maybe Chat.Entry
beside by entry entries =
    List.indexedMap Tuple.pair entries
        |> List.filter (\( _, other ) -> other.id == entry.id)
        |> List.head
        |> Maybe.andThen
            (\( index, _ ) ->
                if index + by < 0 then
                    Nothing

                else
                    List.head (List.drop (index + by) entries)
            )


{-| A photo over the whole page, with who sent it and when, its caption, a
link to save it and the way to the chat's photos before and after it (the
arrow keys too; Escape closes it).
-}
viewViewer : Client.Client -> When.Clock -> Chat.Entry -> Html Msg
viewViewer client clock entry =
    case Client.attachment entry client of
        Just { media, content } ->
            let
                mimetype =
                    Maybe.withDefault "image/jpeg" media.mimetype

                turn by name glyph =
                    case beside by entry (photos client entry.chat) of
                        Just other ->
                            iconButton name glyph [ onClick (ClickedPicture other) ]

                        Nothing ->
                            span [ class "size-8 shrink-0" ] []
            in
            div [ attribute "role" "dialog", attribute "aria-modal" "true", attribute "aria-label" "Photo", class "fixed inset-0 z-50 flex flex-col bg-background/95 backdrop-blur-sm" ]
                [ header [ class "flex h-12 shrink-0 items-center gap-2 px-3" ]
                    [ div [ class "grid min-w-0 flex-1 grid-cols-1 leading-tight" ]
                        [ span [ class "truncate text-sm font-medium" ] [ text (Name.author client entry) ]
                        , span [ class "truncate text-xs text-muted-foreground" ] [ text (When.seen clock entry.timestamp) ]
                        ]
                    , case content of
                        Media.Ready bytes ->
                            Html.Lazy.lazy2 viewSave mimetype bytes

                        _ ->
                            text ""
                    , iconButton "Close photo" Phosphor.x [ onClick ClosedViewer ]
                    ]
                , div [ class "flex min-h-0 flex-1 items-center gap-2 px-3" ]
                    [ turn -1 "Previous photo" Phosphor.caretLeft
                    , div [ class "relative flex h-full min-w-0 flex-1 items-center justify-center" ]
                        (case ( content, media.thumbnail ) of
                            ( Media.Ready bytes, _ ) ->
                                [ Html.Lazy.lazy4 viewPicture "max-h-full max-w-full rounded-md object-contain" (Maybe.withDefault "Photo" (caption entry media)) mimetype bytes ]

                            ( Media.Failed reason, _ ) ->
                                [ p [ class "text-muted-foreground" ] [ text ("Couldn't get the photo: " ++ reason) ] ]

                            ( _, Just bytes ) ->
                                [ img [ src (dataUrl "image/jpeg" bytes), alt "", class "h-full max-w-full rounded-md object-contain blur-md" ] []
                                , span [ class "absolute inset-0 grid place-items-center" ] [ Spinner.view [ class "size-6!" ] ]
                                ]

                            ( _, Nothing ) ->
                                [ Spinner.view [ class "size-6!" ] ]
                        )
                    , turn 1 "Next photo" Phosphor.caretRight
                    ]
                , p [ class "min-h-10 shrink-0 px-6 py-3 text-center break-words" ]
                    [ text (Maybe.withDefault "" (caption entry media) |> Name.mentions client) ]
                ]

        Nothing ->
            text ""


viewSave : String -> Bytes.Bytes -> Html msg
viewSave mimetype bytes =
    Button.new
        |> Button.icon (icon Phosphor.downloadSimple)
        |> Button.label "Save photo"
        |> Button.ghost
        |> Button.small
        |> Button.toAnchor [ href (dataUrl mimetype bytes), download "photo" ]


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
                                Just ( entry, Maybe.withDefault "image/jpeg" media.mimetype, bytes )

                            ( Message.Image, _, Just bytes ) ->
                                Just ( entry, "image/jpeg", bytes )

                            ( Message.Video, _, Just bytes ) ->
                                Just ( entry, "image/jpeg", bytes )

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
                                    |> List.map (\( entry, mimetype, bytes ) -> img [ src (dataUrl mimetype bytes), alt (Tuple.second (gist client entry)), title (When.seen clock entry.timestamp), class "aspect-square w-full rounded-md object-cover" ] [])
                                )
                            ]
                        ]
                   )
                ++ block "Documents" (List.map (\( entry, attachment ) -> viewAttachment Nothing entry attachment) documents)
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



-- VIEW: ASSISTANT


viewAssistant : WhatsApp -> Assistant -> Edges -> List (Html Msg)
viewAssistant whatsapp chat edges =
    let
        hurdle name explanation content =
            [ Empty.new
                |> Empty.icon (icon Phosphor.robot)
                |> Empty.title [ text name ]
                |> Empty.description explanation
                |> Empty.content content
                |> Empty.toHtml []
            ]
    in
    case chat.model of
        Unchecked ->
            []

        Checking ->
            [ viewWaiting "Looking for your ChatGPT sign-in…" ]

        SignedOut ->
            hurdle "Sign in with ChatGPT"
                [ text "What it reads and what you attach goes to OpenAI." ]
                [ Button.new
                    |> Button.text "Sign in"
                    |> Button.startIcon (icon Phosphor.signIn)
                    |> Button.toHtml [ onClick ClickedSignIn ]
                ]

        Requesting ->
            -- the next hurdle, with the code and its button still to come
            hurdle "Enter this code at OpenAI"
                [ text "Open "
                , a [ href Codex.verification, target "_blank", rel "noreferrer", class "underline" ] [ text "auth.openai.com/codex/device" ]
                , text ", sign in, and enter the code. It expires in 15 minutes."
                ]
                [ Skeleton.view [ class "h-8 w-44" ]
                , Skeleton.view [ class "h-7 w-28" ]
                , viewBusy "Asking OpenAI for a code…"
                ]

        Linking linking ->
            hurdle "Enter this code at OpenAI"
                [ text "Open "
                , a [ href Codex.verification, target "_blank", rel "noreferrer", class "underline" ] [ text "auth.openai.com/codex/device" ]
                , text ", sign in, and enter the code. It expires in 15 minutes."
                ]
                [ code [ class "font-mono text-2xl tracking-widest select-all" ] [ text linking.code.user ]
                , if linking.copied then
                    Button.new
                        |> Button.text "Copied"
                        |> Button.startIcon (icon Phosphor.check)
                        |> Button.outline
                        |> Button.small
                        |> Button.toHtml [ onClick ClickedCopyCode ]

                  else
                    Button.new
                        |> Button.text "Copy code"
                        |> Button.startIcon (icon Phosphor.copy)
                        |> Button.outline
                        |> Button.small
                        |> Button.toHtml [ onClick ClickedCopyCode ]
                , viewBusy "Waiting for you to sign in…"
                ]

        Exchanging ->
            [ viewWaiting "Signing in…" ]

        SignedIn _ ->
            [ viewConversation whatsapp chat edges ]


viewConversation : WhatsApp -> Assistant -> Edges -> Html Msg
viewConversation whatsapp chat edges =
    let
        idle =
            chat.turn == Idle

        reply =
            case chat.turn of
                Idle ->
                    []

                Renewing ->
                    [ viewAnswer True LanguageModel.nothing ]

                Starting _ ->
                    [ viewAnswer True LanguageModel.nothing ]

                Arriving { partial } ->
                    [ viewAnswer True partial ]

                Confirming { message } ->
                    [ viewProposal whatsapp message ]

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
                        )
                    ]
    in
    section [ class "flex min-w-0 flex-1 flex-col bg-wallpaper" ]
        [ viewBar
            [ h1 [ class "text-sm font-medium" ] [ text "Assistant" ]
            , Button.new
                |> Button.text "New chat"
                |> Button.startIcon (icon Phosphor.plus)
                |> Button.outline
                |> Button.small
                |> Button.toHtml [ onClick ClickedNewChat, disabled (not idle || List.isEmpty chat.history), class "ml-auto" ]
            ]
        , div [ class "min-h-0 flex-1" ]
            [ if List.isEmpty chat.history then
                Empty.new
                    |> Empty.icon (icon Phosphor.robot)
                    |> Empty.title [ text "Ask about your WhatsApp" ]
                    |> Empty.description
                        [ text "Ask “What's the last message I got?”, or have it send somebody a text or files you attach. You approve what it sends. It runs on Codex: what it looks up, and what you attach, goes to OpenAI." ]
                    |> Empty.toHtml [ class "h-full" ]

              else
                MessageScroller.new
                    |> MessageScroller.id transcript
                    |> MessageScroller.padding "0.75rem max(4%, calc(50% - 24rem))"
                    |> MessageScroller.gap "0.5rem"
                    |> MessageScroller.busy (not idle)
                    |> MessageScroller.items []
                        (List.filterMap identity (List.indexedMap (\at -> viewSaid (List.filter (.at >> (==) at) chat.files |> List.map .file)) chat.history ++ List.map Just reply)
                            |> List.indexedMap (\index row -> MessageScroller.item ("turn-" ++ String.fromInt index) [ class "flex" ] [ row ])
                        )
                    |> MessageScroller.endButton ClickedScrollToEnd
                    |> MessageScroller.onScroll Scrolled
                    |> MessageScroller.scrollable edges
                    |> MessageScroller.toHtml []
            ]
        , form [ onSubmit SentPrompt, class "grid shrink-0 gap-1.5 border-t bg-background p-2" ]
            [ if List.isEmpty chat.attached then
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
                        chat.attached
                    )
            , InputGroup.view [ class "items-end! ring-0!" ]
                [ InputGroup.textarea
                    [ id "prompt"
                    , attribute "aria-label" "Message"
                    , placeholder
                        (case chat.voice of
                            Listening _ ->
                                "Listening…"

                            _ ->
                                "Message"
                        )
                    , rows 1
                    , value chat.prompt
                    , onInput ChangedPrompt
                    , onKey SentPrompt Nothing
                    , class "max-h-40 min-h-8! scrollbar-thin overflow-y-auto py-1.5! text-[13px]!"
                    ]
                , InputGroup.start [ class "py-1!" ]
                    [ InputGroup.button
                        |> Button.icon (icon Phosphor.paperclip)
                        |> Button.label "Attach files"
                        |> Button.toHtml [ onClick ClickedAttachToPrompt, class "[&_svg]:size-4!" ]
                    ]
                , InputGroup.end [ class "py-1!" ]
                    [ case chat.voice of
                        Muted ->
                            InputGroup.button
                                |> Button.icon (icon Phosphor.microphone)
                                |> Button.label "Talk"
                                |> Button.toHtml [ onClick ClickedVoice, class "[&_svg]:size-4!" ]

                        Listening _ ->
                            InputGroup.button
                                |> Button.icon (icon Phosphor.microphone)
                                |> Button.label "Stop talking"
                                |> Button.toHtml [ onClick ClickedVoice, class "animate-pulse bg-primary! text-primary-foreground! [&_svg]:size-4!" ]

                        _ ->
                            InputGroup.button
                                |> Button.icon (icon Phosphor.microphone)
                                |> Button.label "Stop talking"
                                |> Button.toHtml [ onClick ClickedVoice, class "bg-primary! text-primary-foreground! [&_svg]:size-4!" ]
                    , let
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
viewSaid : List Tools.Attached -> LanguageModel.Message -> Maybe (Html Msg)
viewSaid files message =
    case message of
        LanguageModel.User user ->
            Just
                (div [ class "ml-auto grid max-w-[75%] justify-items-end gap-1 rounded-lg rounded-tr-none bg-bubble-own px-2.5 py-1.5 leading-5 shadow-xs" ]
                    [ if List.isEmpty files then
                        text ""

                      else
                        div [ class "flex flex-wrap justify-end gap-1" ] (List.map (Html.Lazy.lazy viewAttached) files)
                    , p [ class "min-w-0 justify-self-start break-words whitespace-pre-wrap" ] [ text user.content ]
                    ]
                )

        LanguageModel.Assistant answer ->
            Just (viewAnswer False answer)

        LanguageModel.ToolResult result ->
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
                    if List.isEmpty result.images && result.audio == Nothing then
                        Nothing

                    else
                        Just
                            (div [ class "grid max-w-[85%] min-w-0 gap-1 rounded-md bg-bubble px-2 py-1.5 shadow-xs" ]
                                [ if List.isEmpty result.images then
                                    text ""

                                  else
                                    div [ class "flex flex-wrap gap-1" ]
                                        (List.map (\image -> img [ src (dataUrl "image/png" image), alt "What the model saw", class "h-16 rounded-sm object-cover" ] []) result.images)
                                , case result.audio of
                                    Just sound ->
                                        div [ class "w-64 max-w-full" ] [ Html.Lazy.lazy2 viewPlayer "audio/wav" sound ]

                                    Nothing ->
                                        text ""
                                ]
                            )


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


{-| The model's answer, with what it looked up.
-}
viewAnswer : Bool -> LanguageModel.Answer -> Html Msg
viewAnswer arriving answer =
    div [ class "grid max-w-[85%] min-w-0 gap-1.5 rounded-lg rounded-tl-none bg-bubble px-2.5 py-1.5 leading-5 shadow-xs" ]
        [ if List.isEmpty answer.calls then
            text ""

          else
            ul [ class "grid gap-0.5 text-xs text-muted-foreground" ]
                (List.map (\call -> li [ class "flex items-center gap-1.5" ] [ glyphOf Phosphor.Regular "size-3.5" Phosphor.wrench, text (Tools.describe call) ]) answer.calls)
        , if String.isEmpty answer.content && not (arriving && List.isEmpty answer.calls) then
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


viewBootError : Json.Decode.Error -> Html msg
viewBootError error =
    div [ class "grid min-h-dvh place-content-center p-4 text-sm" ]
        [ Card.new
            |> Card.title [ text "The app couldn't start" ]
            |> Card.content []
                [ pre [ class "rounded-lg bg-muted p-3 font-mono text-xs break-words whitespace-pre-wrap" ] [ text (Json.Decode.errorToString error) ] ]
            |> Card.toHtml [ class "max-w-2xl" ]
        ]
