module Main exposing (Effect(..), Model, Msg(..), fromJs, init, main, update, view)

import Browser
import Browser.Navigation as Nav
import Bytes
import Dict
import Html exposing (Html, a, button, div, form, h1, input, li, nav, p, pre, span, text, ul)
import Html.Attributes exposing (attribute, class, classList, id, placeholder, type_, value)
import Html.Events exposing (onClick, onInput, onSubmit)
import InteropDefinitions
import InteropPorts
import Json.Decode
import QRCode
import Route
import Theme
import Time
import Url
import WhatsApp.AppState as AppState
import WhatsApp.Chat as Chat
import WhatsApp.Client as Client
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
    , number : String
    , archived : Bool
    }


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
    , number = ""
    , archived = False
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
    | ToggledArchived
    | ModifiedChat String AppState.Modification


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
                    step (Client.received data) ready app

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
            ( { app | chat = Just jid }, NoEffect )

        ChangedDraft draft ->
            ( { app | draft = draft }, NoEffect )

        SentDraft ->
            case ( app.whatsapp, app.chat, String.trim app.draft ) of
                ( Ready ready, Just chat, draft ) ->
                    if draft == "" then
                        ( app, NoEffect )

                    else
                        step (Client.sendText { chat = chat, text = draft }) ready { app | draft = "" }

                _ ->
                    ( app, NoEffect )

        ChangedNumber number ->
            ( { app | number = number }, NoEffect )

        StartedChat ->
            case String.filter Char.isDigit app.number of
                "" ->
                    ( app, NoEffect )

                digits ->
                    ( { app | chat = Just (digits ++ "@s.whatsapp.net"), number = "" }, NoEffect )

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


{-| Feeds an input to the client and carries out what it asks for.
-}
step : (Client.Client -> ( Client.Client, List Client.Out )) -> { db : Json.Decode.Value, client : Client.Client, socket : Socket } -> App -> ( App, Effect )
step input ready app =
    let
        ( client, outs ) =
            input ready.client
    in
    run outs { ready | client = client } app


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

        ( final, sent, written ) =
            List.foldl carryOut ( ready, [], [] ) outs

        write =
            if List.isEmpty written then
                []

            else
                [ InteropDefinitions.WriteDatabase { db = final.db, entries = written } ]
    in
    ( { app | whatsapp = Ready final }, Batch (List.map SendToJs (List.reverse sent ++ write)) )


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Running app ->
            Sub.batch
                [ InteropPorts.toElm fromJs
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
                    viewChats app client (Maybe.withDefault jid name)

                Client.Unlinked ->
                    linkButton "Link WhatsApp"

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

                Client.Failed reason ->
                    div [ class "grid justify-items-center gap-3" ]
                        [ p [ class "text-red-600" ] [ text reason ]
                        , linkButton "Try again"
                        ]


viewChats : App -> Client.Client -> String -> Html Msg
viewChats app client me =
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
        [ p [ class "text-sm text-emerald-600 dark:text-emerald-400" ] [ text ("Online as " ++ me) ]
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
                , ul [ id "chats" ] (List.map (viewSummary sync app.chat) shown)
                ]
            , case app.chat of
                Just jid ->
                    div [ class "grid grid-rows-[auto_1fr_auto]" ]
                        [ case sync.own of
                            -- without an app-state key, changes can't be published
                            Just _ ->
                                viewChatActions jid chats (Sync.settings jid sync)

                            Nothing ->
                                div [] []
                        , ul [ class "grid content-end gap-2 p-3" ] (List.map (viewEntry sync) (Chat.messages jid chats))
                        , form [ onSubmit SentDraft, class "flex gap-2 border-t border-slate-200 p-2 dark:border-slate-700" ]
                            [ input [ id "draft", attribute "aria-label" "Message", placeholder "Message", value app.draft, onInput ChangedDraft, class "flex-1 rounded border border-slate-300 bg-transparent px-2 py-1 dark:border-slate-600" ] []
                            , button [ class "rounded bg-emerald-600 px-3 py-1 font-medium text-white hover:bg-emerald-500" ] [ text "Send" ]
                            ]
                        ]

                Nothing ->
                    p [ class "grid place-content-center text-slate-500" ] [ text "Pick a chat" ]
            ]
        ]


viewSummary : Sync.Sync -> Maybe String -> Chat.Summary -> Html Msg
viewSummary sync selected summary =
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
                [ span [ class "flex-1 truncate" ] [ text (Sync.contact summary.jid sync |> orElse summary.name |> Maybe.withDefault summary.jid) ]
                , badge "Pinned" "📌" (settings.pinned /= Nothing)
                , badge "Muted" "🔇" (settings.muted /= Sync.Unmuted)
                , badge "Unread" "●" settings.unread
                ]
            , span [ class "truncate text-sm text-slate-500" ] [ text summary.last.text ]
            ]
        ]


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


viewEntry : Sync.Sync -> Chat.Entry -> Html Msg
viewEntry sync entry =
    li
        [ classList
            [ ( "max-w-[75%] rounded-lg px-3 py-1.5", True )
            , ( "justify-self-end bg-emerald-600 text-white", entry.fromMe )
            , ( "justify-self-start bg-slate-200 dark:bg-slate-700", not entry.fromMe )
            ]
        ]
        [ if Sync.starred entry sync then
            span [ attribute "aria-label" "Starred" ] [ text "★ " ]

          else
            text ""
        , text entry.text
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
