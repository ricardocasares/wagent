module Main exposing (Effect(..), Model, Msg(..), fromJs, fromResponse, init, main, update, view)

import Base64
import Browser
import Browser.Events
import Browser.Navigation as Nav
import Bytes
import Dict
import File
import File.Select
import Html exposing (Html, a, audio, button, div, form, h1, img, input, li, nav, p, pre, span, text, ul, video)
import Html.Attributes exposing (alt, attribute, class, classList, controls, download, href, id, placeholder, src, type_, value)
import Html.Events exposing (onClick, onInput, onSubmit)
import Http
import InteropDefinitions
import InteropPorts
import Json.Decode
import Process
import QRCode
import Route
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
    }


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
    | Defer Msg
    | Delay Float Msg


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

        Defer msg ->
            -- A timeout, so the browser renders before `msg`.
            Process.sleep 0 |> Task.perform (\_ -> msg)

        Delay ms msg ->
            Task.perform (\_ -> msg) (Process.sleep ms)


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
            ( Running (initApp server flags url)
            , Batch
                [ SendToJs (InteropDefinitions.ReadLocalStorage themeStorageKey)
                , SendToJs (InteropDefinitions.OpenDatabase { name = "ollapp.whatsapp" })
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
            ( { app | route = Route.fromUrl url }, NoEffect )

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
                            Just (Defer Resumed)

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
        [ div [ class "min-h-screen grid place-content-center gap-4 bg-slate-50 text-slate-900 p-8 dark:bg-slate-900 dark:text-slate-100" ]
            [ viewNav app.theme
            , viewPage app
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
    in
    div
        [ attribute "role" "alert"
        , class "fixed inset-x-4 bottom-4 mx-auto flex max-w-lg items-start gap-4 rounded-lg bg-red-600 p-4 text-white shadow-lg"
        ]
        [ div [ class "grid flex-1 gap-1" ]
            [ p [ class "font-medium" ] [ text summary ]
            , p [ class "text-sm text-red-100 break-words" ] [ text details ]
            ]
        , button
            [ onClick DismissedError
            , class "rounded-md px-2 py-1 text-sm hover:bg-red-500"
            ]
            [ text "Dismiss" ]
        ]


viewNav : Theme.Preference -> Html Msg
viewNav current =
    nav [ class "flex items-center justify-between gap-8" ]
        [ div [ class "flex gap-4 text-indigo-600 dark:text-indigo-400" ]
            [ a [ Route.href Route.Home, class "hover:underline" ] [ text "Home" ]
            , a [ Route.href Route.About, class "hover:underline" ] [ text "About" ]
            ]
        , viewThemePicker current
        ]


viewThemePicker : Theme.Preference -> Html Msg
viewThemePicker current =
    div [ class "flex rounded-lg bg-slate-200 p-1 text-sm dark:bg-slate-800" ]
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
        , class "rounded-md px-3 py-1 aria-pressed:bg-white aria-pressed:shadow-sm dark:aria-pressed:bg-slate-600"
        ]
        [ text (Theme.toString preference) ]


viewPage : App -> Html Msg
viewPage app =
    case app.route of
        Route.Home ->
            div [ class "grid justify-items-center gap-6" ]
                [ h1 [ class "text-4xl font-bold tracking-tight" ] [ text "ollapp" ]
                , viewWhatsApp app
                ]

        Route.About ->
            div [ class "grid gap-2" ]
                [ h1 [ class "text-4xl font-bold tracking-tight" ] [ text "About" ]
                , p [ class "text-slate-600 dark:text-slate-400" ] [ text "Elm + Vite + elm-ts-interop + Tailwind, run with Bun." ]
                ]

        Route.NotFound ->
            h1 [ class "text-4xl font-bold tracking-tight" ] [ text "Page not found" ]


viewWhatsApp : App -> Html Msg
viewWhatsApp app =
    case app.whatsapp of
        OpeningDatabase _ _ ->
            p [] [ text "Loading…" ]

        ReadingDatabase _ _ _ ->
            p [] [ text "Loading…" ]

        Unavailable reason ->
            p [ class "text-red-600" ] [ text ("WhatsApp is unavailable: " ++ reason) ]

        Ready { client } ->
            case Client.status client of
                Client.Online { jid, name } ->
                    viewChats app client jid (Maybe.withDefault jid name)

                Client.Unlinked ->
                    div [ class "grid justify-items-center gap-3" ]
                        [ linkButton "Link WhatsApp"
                        , codeForm app.phone
                        ]

                Client.Busy label ->
                    p [] [ text label ]

                Client.ShowQr data ->
                    div [ class "grid justify-items-center gap-3" ]
                        [ case QRCode.fromString data of
                            Ok qr ->
                                div [ class "rounded-lg bg-white p-4 [&_svg]:size-64" ] [ QRCode.toSvg [] qr ]

                            Err _ ->
                                p [] [ text "Couldn't draw the QR code." ]
                        , p [ class "text-sm text-slate-600 dark:text-slate-400" ] [ text "WhatsApp → Settings → Linked devices → Link a device" ]
                        ]

                Client.ShowCode code ->
                    div [ class "grid justify-items-center gap-3" ]
                        [ p [ id "pairing-code", class "rounded-lg bg-white px-6 py-4 font-mono text-4xl tracking-widest text-slate-900" ] [ text (String.left 4 code ++ "-" ++ String.dropLeft 4 code) ]
                        , p [ class "text-sm text-slate-600 dark:text-slate-400" ] [ text "Enter this code on your phone: WhatsApp → Settings → Linked devices → Link a device → Link with phone number instead" ]
                        ]

                Client.Failed reason ->
                    div [ class "grid justify-items-center gap-3" ]
                        [ p [ class "text-red-600" ] [ text reason ]
                        , linkButton "Try again"
                        , codeForm app.phone
                        ]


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
    div [ class "grid w-[min(48rem,90vw)] gap-3" ]
        [ div [ class "flex items-center justify-between gap-2" ]
            [ p [ class "text-sm text-emerald-600 dark:text-emerald-400" ] [ text ("Online as " ++ me) ]
            , form [ onSubmit SavedName, class "flex gap-1" ]
                [ input [ id "name", attribute "aria-label" "Your name", placeholder "Your name", value app.name, onInput ChangedName, class "w-32 rounded border border-slate-300 bg-transparent px-2 py-1 text-sm dark:border-slate-600" ] []
                , button [ class "rounded bg-slate-200 px-2 text-sm dark:bg-slate-700" ] [ text "Set name" ]
                ]
            ]
        , div [ class "grid min-h-96 grid-cols-[16rem_1fr] overflow-hidden rounded-lg border border-slate-200 dark:border-slate-700" ]
            [ div [ class "grid content-start border-r border-slate-200 dark:border-slate-700" ]
                [ form [ onSubmit StartedChat, class "flex gap-1 p-2" ]
                    [ input [ id "number", attribute "aria-label" "Phone number", type_ "tel", placeholder "Phone number", value app.number, onInput ChangedNumber, class "min-w-0 flex-1 rounded border border-slate-300 bg-transparent px-2 py-1 text-sm dark:border-slate-600" ] []
                    , button [ class "rounded bg-slate-200 px-2 text-sm dark:bg-slate-700" ] [ text "Chat" ]
                    ]
                , if app.archived || not (List.isEmpty archived) then
                    button [ onClick ToggledArchived, class "px-3 py-1 text-left text-sm text-slate-500 hover:underline" ]
                        [ text
                            (if app.archived then
                                "← Chats"

                             else
                                "Archived (" ++ String.fromInt (List.length archived) ++ ")"
                            )
                        ]

                  else
                    text ""
                , ul [ id "chats" ] (List.map (viewSummary client sync app.chat) shown)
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
                        , ul [ attribute "aria-label" "Messages", class "grid content-end gap-2 p-3" ] (List.map (viewEntry client sync (Jid.isGroup jid) account textOf) entries)
                        , div [ class "grid border-t border-slate-200 dark:border-slate-700" ]
                            [ case app.mode of
                                Writing ->
                                    text ""

                                Replying id ->
                                    viewComposing ("Replying to: " ++ Maybe.withDefault "…" (textOf id))

                                Editing _ ->
                                    viewComposing "Editing message"
                            , form [ onSubmit SentDraft, class "flex gap-2 p-2" ]
                                [ button [ type_ "button", onClick ClickedAttach, class "rounded bg-slate-200 px-3 py-1 dark:bg-slate-700" ] [ text "Attach" ]
                                , input [ id "draft", attribute "aria-label" "Message", placeholder "Message", value app.draft, onInput ChangedDraft, class "flex-1 rounded border border-slate-300 bg-transparent px-2 py-1 dark:border-slate-600" ] []
                                , button [ class "rounded bg-emerald-600 px-3 py-1 font-medium text-white hover:bg-emerald-500" ]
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
                    p [ class "grid place-content-center text-slate-500" ] [ text "Pick a chat" ]
            ]
        ]


{-| The open chat: who it is with and whether they are online, typing, or
when they were last seen.
-}
viewHeader : String -> Maybe Presence.Presence -> Html Msg
viewHeader name presence =
    div [ class "grid border-b border-slate-200 px-3 py-2 dark:border-slate-700" ]
        [ span [ class "font-medium" ] [ text name ]
        , span [ class "text-sm text-slate-500" ]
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
            , class "grid w-full gap-0.5 px-3 py-2 text-left hover:bg-slate-100 aria-[current=true]:bg-slate-200 dark:hover:bg-slate-800 dark:aria-[current=true]:bg-slate-700"
            ]
            [ span [ class "flex items-center gap-1 font-medium" ]
                [ span [ class "flex-1 truncate" ] [ text (chatName client sync summary.jid summary.name) ]
                , badge "Pinned" "📌" (settings.pinned /= Nothing)
                , badge "Muted" "🔇" (settings.muted /= Sync.Unmuted)
                , if summary.unread > 0 then
                    span [ attribute "aria-label" "Unread", class "rounded-full bg-emerald-600 px-1.5 text-xs font-medium text-white" ] [ text (String.fromInt summary.unread) ]

                  else
                    badge "Unread" "●" settings.unread
                ]
            , span [ class "truncate text-sm text-slate-500" ] [ text summary.last.text ]
            ]
        ]


{-| What sending the draft will do, with a way back to a new message.
-}
viewComposing : String -> Html Msg
viewComposing label =
    div [ class "flex items-center gap-2 px-2 pt-2 text-sm" ]
        [ p [ class "min-w-0 flex-1 truncate border-l-4 border-emerald-600 pl-2 text-slate-600 dark:text-slate-300" ] [ text label ]
        , button [ onClick ClickedCancel, class "rounded px-2 hover:bg-slate-200 dark:hover:bg-slate-700" ] [ text "Cancel" ]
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
                ([ onClick msg, class "rounded px-1 hover:bg-black/10" ]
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
            li [ class "justify-self-center rounded-full bg-slate-100 px-3 py-0.5 text-xs text-slate-500 dark:bg-slate-800 dark:text-slate-400" ] [ text entry.text ]

        ( _, Just _, _ ) ->
            li [ class "justify-self-center rounded bg-slate-100 px-2 py-0.5 text-xs text-slate-500 dark:bg-slate-800" ] [ text entry.text ]

        ( _, Nothing, Chat.Deleted ) ->
            li
                [ classList
                    [ ( "max-w-[75%] rounded-lg px-3 py-1.5 italic opacity-70", True )
                    , ( "justify-self-end bg-emerald-600 text-white", entry.fromMe )
                    , ( "justify-self-start bg-slate-200 dark:bg-slate-700", not entry.fromMe )
                    ]
                ]
                [ text entry.text ]

        _ ->
            li
                [ classList
                    [ ( "group grid max-w-[75%] gap-1 rounded-lg px-3 py-1.5", True )
                    , ( "justify-self-end bg-emerald-600 text-white", entry.fromMe )
                    , ( "justify-self-start bg-slate-200 dark:bg-slate-700", not entry.fromMe )
                    ]
                ]
                [ case entry.quote of
                    Just quote ->
                        p [ class "truncate border-l-4 border-black/20 pl-2 text-sm opacity-80" ]
                            [ text (quote.text |> Maybe.withDefault (textOf quote.id |> Maybe.withDefault "…")) ]

                    Nothing ->
                        text ""
                , if inGroup && not entry.fromMe then
                    span [ class "block text-xs font-medium text-emerald-700 dark:text-emerald-400" ]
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
                                span [ class "rounded-full bg-black/10 px-1.5" ]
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
                    ( "Pending", "…", "text-emerald-100" )

                Chat.Sent ->
                    ( "Sent", "✓", "text-emerald-100" )

                Chat.Delivered ->
                    ( "Delivered", "✓✓", "text-emerald-100" )

                Chat.Read ->
                    ( "Read", "✓✓", "text-sky-300" )

                Chat.Played ->
                    ( "Played", "✓✓", "text-sky-300" )

                Chat.Failed ->
                    ( "Failed", "!", "text-red-200" )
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
                    img [ src (dataUrl "image/jpeg" bytes), alt "Thumbnail", class "max-w-64 rounded blur-sm" ] []

                Nothing ->
                    text ""

        fetch label =
            button [ onClick (ClickedDownload entry), class "rounded bg-black/10 px-2 py-0.5 text-sm" ] [ text label ]
    in
    div [ class "grid gap-1 py-1" ]
        (case attachment.content of
            Media.Ready bytes ->
                [ case m.kind of
                    Message.Image ->
                        img [ src (dataUrl mimetype bytes), alt entry.text, class "max-w-64 rounded" ] []

                    Message.Sticker ->
                        img [ src (dataUrl mimetype bytes), alt entry.text, class "size-32" ] []

                    Message.Video ->
                        video [ src (dataUrl mimetype bytes), controls True, class "max-w-64 rounded" ] []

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
            button [ onClick (ModifiedChat jid modification), class "rounded bg-slate-200 px-2 py-0.5 text-xs dark:bg-slate-700" ] [ text label ]

        last =
            Sync.last jid chats
    in
    div [ class "flex flex-wrap gap-1 border-b border-slate-200 p-2 dark:border-slate-700" ]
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
    form [ onSubmit RequestedCode, class "flex gap-2" ]
        [ input [ id "phone", attribute "aria-label" "Your phone number", type_ "tel", placeholder "Your phone number", value phone, onInput ChangedPhone, class "rounded border border-slate-300 bg-transparent px-2 py-1 dark:border-slate-600" ] []
        , button [ class "rounded-lg bg-slate-200 px-3 py-1 dark:bg-slate-700" ] [ text "Link with phone number" ]
        ]


linkButton : String -> Html Msg
linkButton label =
    button
        [ onClick ClickedLinkWhatsApp
        , class "rounded-lg bg-emerald-600 px-4 py-2 font-medium text-white hover:bg-emerald-500"
        ]
        [ text label ]


viewBootError : Json.Decode.Error -> Html msg
viewBootError error =
    div [ class "min-h-screen grid place-content-center gap-4 bg-red-50 text-red-900 p-8" ]
        [ h1 [ class "text-2xl font-bold" ] [ text "The app couldn't start" ]
        , pre [ class "whitespace-pre-wrap text-sm" ] [ text (Json.Decode.errorToString error) ]
        ]
