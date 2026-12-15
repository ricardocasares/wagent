module WhatsApp.Sync exposing
    ( Sync, Contact, Settings, Mute(..)
    , empty, load, stored, share
    , Jobs, Fetching, idle, Round, start, query, Outcome, receive, merge
    , Sent, publish, published
    , contact, settings, starred, last
    , learn, number, person, address, named, called
    )

{-| What app-state sync keeps on this device, and the client's side of it:
the app-state keys the phone shared, each collection's state, and what the
records say (saved contacts, chat settings, starred messages, our push
name). The client asks the server in rounds and publishes our own changes;
this module turns replies into state, chats and storage writes.

@docs Sync, Contact, Settings, Mute
@docs empty, load, stored, share
@docs Jobs, Fetching, idle, Round, start, query, Outcome, receive, merge
@docs Sent, publish, published
@docs contact, settings, starred, last
@docs learn, number, person, address, named, called

-}

import Base64
import Bytes
import Dict
import Json.Decode
import Json.Encode
import Set
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Jid as Jid
import WhatsApp.Message as Message


{-| `keys` are the app-state keys by id (base64), `own` the one we write
with (the newest the phone shared). `states` are by collection name,
`contacts` and `chats` by JID, `starred` holds `chat:id` message keys,
`numbers` the phone numbers' JIDs by LID, `lids` the other way around, and
`names` what people call themselves by the user JID they did it from, and what
groups were called when the phone sent their history.
-}
type alias Sync =
    { keys : Dict.Dict String Bytes.Bytes
    , own : Maybe String
    , states : Dict.Dict String AppState.State
    , contacts : Dict.Dict String Contact
    , chats : Dict.Dict String Settings
    , starred : Set.Set String
    , pushName : Maybe String
    , numbers : Dict.Dict String String
    , lids : Dict.Dict String String
    , names : Dict.Dict String String
    }


{-| A saved contact, as the phone's address book names it.
-}
type alias Contact =
    { name : Maybe String, firstName : Maybe String }


{-| How a chat is kept: pinned (since when, in milliseconds), archived,
muted, marked unread, locked.
-}
type alias Settings =
    { pinned : Maybe Int
    , archived : Bool
    , muted : Mute
    , unread : Bool
    , locked : Bool
    }


{-| `Muted Nothing` is forever; `Muted (Just t)` until `t` (milliseconds).
-}
type Mute
    = Unmuted
    | Muted (Maybe Int)


type alias Saves =
    List ( String, Maybe String )


empty : Sync
empty =
    { keys = Dict.empty, own = Nothing, states = Dict.empty, contacts = Dict.empty, chats = Dict.empty, starred = Set.empty, pushName = Nothing, numbers = Dict.empty, lids = Dict.empty, names = Dict.empty }


plain : Settings
plain =
    { pinned = Nothing, archived = False, muted = Unmuted, unread = False, locked = False }



-- STORAGE


{-| What IndexedDB holds: `app-state-key:<id>` (base64 key data),
`app-state-own` (the id we write with), `app-state:<collection>`,
`contact:<jid>`, `chat:<jid>`, `star:<chat>:<id>`, `push-name`,
`number:<lid>` and `name:<jid>`. `contact-numbers` says that the contacts were read for their
numbers: without it, their collection is forgotten to be read again.
-}
load : Dict.Dict String String -> Sync
load entries =
    let
        forgetful sync =
            if Dict.member "contact-numbers" entries then
                sync

            else
                { sync | states = Dict.remove (AppState.name AppState.CriticalUnblockLow) sync.states }
    in
    Dict.foldl
        (\k value sync ->
            let
                after prefix =
                    if String.startsWith prefix k then
                        Just (String.dropLeft (String.length prefix) k)

                    else
                        Nothing

                decode decoder =
                    Json.Decode.decodeString decoder value |> Result.toMaybe
            in
            case ( ( after "app-state-key:", after "app-state:", after "contact:" ), ( after "chat:", after "star:" ) ) of
                ( ( Just id, _, _ ), _ ) ->
                    Base64.toBytes value |> Maybe.map (\b -> { sync | keys = Dict.insert id b sync.keys }) |> Maybe.withDefault sync

                ( ( _, Just c, _ ), _ ) ->
                    decode AppState.stateDecoder |> Maybe.map (\s -> { sync | states = Dict.insert c s sync.states }) |> Maybe.withDefault sync

                ( ( _, _, Just jid ), _ ) ->
                    decode contactDecoder |> Maybe.map (\c -> { sync | contacts = Dict.insert jid c sync.contacts }) |> Maybe.withDefault sync

                ( _, ( Just jid, _ ) ) ->
                    decode settingsDecoder |> Maybe.map (\s -> { sync | chats = Dict.insert jid s sync.chats }) |> Maybe.withDefault sync

                ( _, ( _, Just message ) ) ->
                    { sync | starred = Set.insert message sync.starred }

                _ ->
                    if k == "app-state-own" then
                        { sync | own = Just value }

                    else if k == "push-name" then
                        { sync | pushName = Just value }

                    else
                        case ( after "number:", after "name:" ) of
                            ( Just lid, _ ) ->
                                { sync | numbers = Dict.insert lid value sync.numbers, lids = Dict.insert value lid sync.lids }

                            ( _, Just jid ) ->
                                { sync | names = Dict.insert jid value sync.names }

                            _ ->
                                sync
        )
        empty
        entries
        |> forgetful


{-| Every storage key this sync wrote, to forget them.
-}
stored : Sync -> List String
stored sync =
    List.concat
        [ List.map ((++) "app-state-key:") (Dict.keys sync.keys)
        , List.map ((++) "app-state:") (Dict.keys sync.states)
        , List.map ((++) "contact:") (Dict.keys sync.contacts)
        , List.map ((++) "chat:") (Dict.keys sync.chats)
        , List.map ((++) "star:") (Set.toList sync.starred)
        , List.map ((++) "number:") (Dict.keys sync.numbers)
        , List.map ((++) "name:") (Dict.keys sync.names)
        , [ "app-state-own", "push-name", "contact-numbers" ]
        ]


saveState : AppState.Collection -> AppState.State -> ( String, Maybe String )
saveState c state =
    ( "app-state:" ++ AppState.name c, Just (Json.Encode.encode 0 (AppState.encodeState state)) )


{-| The phone shared app-state keys: they are stored, and the last one
becomes the key we write with.
-}
share : List Message.SharedKey -> Sync -> ( Sync, Saves )
share shared sync =
    case List.reverse shared of
        newest :: _ ->
            ( { sync
                | keys = List.foldl (\k -> Dict.insert (Base64.fromBytes k.id) k.data) sync.keys shared
                , own = Just (Base64.fromBytes newest.id)
              }
            , List.map (\k -> ( "app-state-key:" ++ Base64.fromBytes k.id, Just (Base64.fromBytes k.data) )) shared
                ++ [ ( "app-state-own", Just (Base64.fromBytes newest.id) ) ]
            )

        [] ->
            ( sync, [] )



-- SYNCING


{-| The client's app-state work on one connection: whether a sync or patch
query is out (one at a time: both read and write the stored versions),
collections and our own changes waiting their turn, collections parked
until the phone shares the key they need, the key ids already asked for,
whether every collection was synced on this connection, and the blobs a
sync reply is waiting for.
-}
type alias Jobs =
    { busy : Bool
    , queued : List AppState.Collection
    , patches : List AppState.Input
    , blocked : List AppState.Collection
    , requested : List String
    , synced : Bool
    , fetching : Maybe Fetching
    }


{-| A sync reply whose snapshots or patches are on the media CDN: the
collections that need them (`round`), the reply to apply them to once
`wanted` is empty, the blobs downloaded so far by direct path, whether one
could not be had, and the round to go on with afterwards.
-}
type alias Fetching =
    { round : Round
    , reply : BinaryNode.Node
    , wanted : List AppState.Blob
    , downloaded : Dict.Dict String Bytes.Bytes
    , failed : Bool
    , next : Maybe Round
    }


idle : Jobs
idle =
    { busy = False, queued = [], patches = [], blocked = [], requested = [], synced = False, fetching = Nothing }


{-| One sync query's worth of collections: for each, the version it had when
the sync started (only changes after it are applied as news), how often it
failed, and whether to ask for a snapshot. `count` limits the rounds a
`has_more_patches` loop takes.
-}
type alias Round =
    { pending : List { collection : AppState.Collection, since : Int, attempts : Int, snapshot : Bool }
    , count : Int
    }


stateOf : AppState.Collection -> Sync -> AppState.State
stateOf c sync =
    Dict.get (AppState.name c) sync.states |> Maybe.withDefault AppState.empty


start : List AppState.Collection -> Sync -> Round
start cs sync =
    { pending =
        AppState.collections
            |> List.filter (\c -> List.member c cs)
            |> List.map (\c -> { collection = c, since = (stateOf c sync).version, attempts = 0, snapshot = False })
    , count = 0
    }


{-| Asks for each collection from its stored version (a snapshot for one
never synced).
-}
query : Round -> Sync -> String -> BinaryNode.Node
query round sync =
    AppState.syncQuery
        (List.map
            (\p ->
                let
                    version =
                        (stateOf p.collection sync).version
                in
                { collection = p.collection, version = version, snapshot = p.snapshot || version == 0 }
            )
            round.pending
        )


{-| What a sync reply did: the new sync and chats, what to store, the next
round (collections with more patches, or to retry from a snapshot), the key
ids to ask the phone for, the collections waiting for them, and the blobs to
download from the media CDN for the collections in `waiting`.
-}
type alias Outcome =
    { sync : Sync
    , chats : Chat.Chats
    , saves : Saves
    , next : Maybe Round
    , missing : List String
    , blocked : List AppState.Collection
    , blobs : List AppState.Blob
    , waiting : Maybe Round
    }


{-| Applies a sync reply, with the blobs downloaded for it so far (by direct
path). A collection whose data does not verify is tried once more from a
snapshot, then given up on; one that needs a key we lack waits for it; one
that needs blobs not downloaded yet waits for them: apply the same reply
again to the `waiting` round once they are.
-}
receive : Round -> Dict.Dict String Bytes.Bytes -> BinaryNode.Node -> Chat.Chats -> Sync -> Outcome
receive round downloaded reply chats sync =
    let
        nothing =
            { sync = sync, chats = chats, saves = [], next = Nothing, missing = [], blocked = [], blobs = [], waiting = Nothing }
    in
    case AppState.replies reply of
        Ok collections ->
            let
                keys =
                    Dict.map (\_ data -> AppState.expand data) sync.keys

                step p ( outcome, again ) =
                    case List.filter (\r -> r.collection == p.collection) collections |> List.head |> Maybe.map .outcome of
                        Just (AppState.Served served) ->
                            case AppState.resolve downloaded served |> Result.andThen (AppState.apply p.collection keys p.since (stateOf p.collection outcome.sync)) of
                                Ok decoded ->
                                    let
                                        current =
                                            outcome.sync

                                        applied =
                                            List.foldl apply { sync = { current | states = Dict.insert (AppState.name p.collection) decoded.state current.states }, chats = outcome.chats, saves = [] } decoded.mutations
                                    in
                                    ( { outcome | sync = applied.sync, chats = applied.chats, saves = outcome.saves ++ saveState p.collection decoded.state :: contactsRead p.collection ++ applied.saves }
                                    , if served.more then
                                        again ++ [ { p | snapshot = False } ]

                                      else
                                        again
                                    )

                                Err (AppState.MissingKey id) ->
                                    ( { outcome | missing = outcome.missing ++ [ id ], blocked = outcome.blocked ++ [ p.collection ] }, again )

                                Err (AppState.MissingBlobs blobs) ->
                                    ( { outcome
                                        | blobs = outcome.blobs ++ blobs
                                        , waiting =
                                            Just
                                                { pending = (outcome.waiting |> Maybe.map .pending |> Maybe.withDefault []) ++ [ p ]
                                                , count = round.count
                                                }
                                      }
                                    , again
                                    )

                                Err _ ->
                                    if p.attempts + 1 >= 2 then
                                        ( outcome, again )

                                    else
                                        ( outcome, again ++ [ { p | attempts = p.attempts + 1, snapshot = True } ] )

                        _ ->
                            ( outcome, again )

                ( final, remaining ) =
                    List.foldl step ( nothing, [] ) round.pending
            in
            { final
                | next =
                    if List.isEmpty remaining || round.count + 1 >= 10 then
                        Nothing

                    else
                        Just { pending = remaining, count = round.count + 1 }
            }

        Err _ ->
            nothing


contactsRead : AppState.Collection -> Saves
contactsRead c =
    if c == AppState.CriticalUnblockLow then
        [ ( "contact-numbers", Just "1" ) ]

    else
        []


{-| Both rounds' collections in one (the first's attempts win).
-}
merge : Maybe Round -> Maybe Round -> Maybe Round
merge first second =
    case ( first, second ) of
        ( Just a, Just b ) ->
            Just
                { pending = a.pending ++ List.filter (\p -> not (List.any (\q -> q.collection == p.collection) a.pending)) b.pending
                , count = max a.count b.count
                }

        ( Just _, Nothing ) ->
            first

        ( Nothing, _ ) ->
            second



-- PUBLISHING


{-| A patch of ours on its way: the state and mutation it makes once the
server accepts it.
-}
type alias Sent =
    { collection : AppState.Collection, state : AppState.State, mutation : AppState.Mutation }


{-| Our change as a patch on the collection's stored version, under our key
(`iv` is 16 random bytes): what to remember, and the query.
-}
publish : AppState.Input -> Bytes.Bytes -> Sync -> Maybe ( Sent, String -> BinaryNode.Node )
publish input iv sync =
    sync.own
        |> Maybe.andThen (\id -> Maybe.map2 (\wire data -> { id = wire, keys = AppState.expand data }) (Base64.toBytes id) (Dict.get id sync.keys))
        |> Maybe.andThen
            (\key ->
                let
                    before =
                        stateOf input.collection sync
                in
                AppState.encodePatch input key before iv
                    |> Maybe.map
                        (\encoded ->
                            ( { collection = input.collection, state = encoded.state, mutation = encoded.mutation }
                            , AppState.patchQuery input.collection before.version encoded.patch
                            )
                        )
            )


{-| The server accepted our patch.
-}
published : Sent -> Chat.Chats -> Sync -> { sync : Sync, chats : Chat.Chats, saves : Saves }
published sent chats sync =
    apply sent.mutation { sync = { sync | states = Dict.insert (AppState.name sent.collection) sent.state sync.states }, chats = chats, saves = [ saveState sent.collection sent.state ] }



-- APPLYING


type alias Applied =
    { sync : Sync, chats : Chat.Chats, saves : Saves }


{-| What a record means to the app. A removed record undoes its kind of
setting.
-}
apply : AppState.Mutation -> Applied -> Applied
apply m applied =
    let
        sync =
            applied.sync

        set =
            m.operation == AppState.Set

        chat jid f =
            let
                next =
                    f (settings jid sync)
            in
            { applied
                | sync =
                    { sync
                        | chats =
                            if next == plain then
                                Dict.remove jid sync.chats

                            else
                                Dict.insert jid next sync.chats
                    }
                , saves =
                    applied.saves
                        ++ [ ( "chat:" ++ jid
                             , if next == plain then
                                Nothing

                               else
                                Just (Json.Encode.encode 0 (encodeSettings next))
                             )
                           ]
            }

        drop jid ids =
            { applied
                | chats = List.foldl (Chat.remove jid) applied.chats (List.map .id ids)
                , saves = applied.saves ++ List.map (\e -> ( Chat.key e, Nothing )) ids
            }
    in
    case m.action of
        AppState.Archive { jid, archived } ->
            chat jid (\s -> { s | archived = archived && set })

        AppState.Pin { jid, pinned } ->
            chat jid
                (\s ->
                    { s
                        | pinned =
                            if pinned && set then
                                Just m.timestamp

                            else
                                Nothing
                    }
                )

        AppState.Mute { jid, muted, until } ->
            chat jid
                (\s ->
                    { s
                        | muted =
                            if muted && set then
                                Muted until

                            else
                                Unmuted
                    }
                )

        AppState.MarkRead { jid, read } ->
            chat jid (\s -> { s | unread = not read && set })

        AppState.Lock { jid, locked } ->
            chat jid (\s -> { s | locked = locked && set })

        AppState.Star star ->
            let
                k =
                    star.key.jid ++ ":" ++ star.key.id
            in
            if star.starred && set then
                { applied | sync = { sync | starred = Set.insert k sync.starred }, saves = applied.saves ++ [ ( "star:" ++ k, Just "1" ) ] }

            else
                { applied | sync = { sync | starred = Set.remove k sync.starred }, saves = applied.saves ++ [ ( "star:" ++ k, Nothing ) ] }

        AppState.DeleteMessage key ->
            drop key.jid (List.filter (\e -> e.id == key.id) (Chat.messages key.jid applied.chats))

        AppState.ClearChat jid ->
            drop jid (Chat.messages jid applied.chats)

        AppState.DeleteChat jid ->
            let
                dropped =
                    drop jid (Chat.messages jid applied.chats)
            in
            { dropped | sync = { sync | chats = Dict.remove jid sync.chats }, saves = dropped.saves ++ [ ( "chat:" ++ jid, Nothing ) ] }

        AppState.Contact c ->
            let
                jids =
                    c.jid :: (c.pn |> Maybe.map List.singleton |> Maybe.withDefault []) |> unique
            in
            if set then
                let
                    saved =
                        { name = c.name, firstName = c.firstName }

                    ( numbered, saves ) =
                        learn (Maybe.map2 Jid.numbered c.lid c.pn |> Maybe.andThen identity |> Maybe.map List.singleton |> Maybe.withDefault []) sync
                in
                { applied
                    | sync = { numbered | contacts = List.foldl (\jid -> Dict.insert jid saved) sync.contacts jids }
                    , saves = applied.saves ++ saves ++ List.map (\jid -> ( "contact:" ++ jid, Just (Json.Encode.encode 0 (encodeContact saved)) )) jids
                }

            else
                { applied
                    | sync = { sync | contacts = List.foldl Dict.remove sync.contacts jids }
                    , saves = applied.saves ++ List.map (\jid -> ( "contact:" ++ jid, Nothing )) jids
                }

        AppState.LidMapping { lid, pn } ->
            let
                ( numbered, saves ) =
                    learn (List.filterMap identity [ Jid.numbered lid pn ]) sync
            in
            { applied | sync = numbered, saves = applied.saves ++ saves }

        AppState.PushName pushName ->
            { applied | sync = { sync | pushName = Just pushName }, saves = applied.saves ++ [ ( "push-name", Just pushName ) ] }

        _ ->
            applied


unique : List comparable -> List comparable
unique =
    List.foldl
        (\x acc ->
            if List.member x acc then
                acc

            else
                acc ++ [ x ]
        )
        []



-- READING


{-| The name the address book gives somebody, by their LID or their number:
the full name, else the first name.
-}
contact : String -> Sync -> Maybe String
contact jid sync =
    known sync.contacts jid sync |> Maybe.andThen (\c -> orElse c.firstName c.name)


{-| What somebody is called: as the address book has them, else as they call
themselves.
-}
called : String -> Sync -> Maybe String
called jid sync =
    contact jid sync |> orElse (known sync.names jid sync)


{-| What a dictionary by user JID has for an account, which may be in it
under its LID or its number.
-}
known : Dict.Dict String a -> String -> Sync -> Maybe a
known dict jid sync =
    let
        user =
            userOf jid
    in
    [ Just user, Dict.get user sync.numbers, Dict.get user sync.lids ]
        |> List.filterMap (Maybe.andThen (\key -> Dict.get key dict))
        |> List.head


{-| Keeps what people call themselves, and what the phone calls groups.
-}
named : List ( String, String ) -> Sync -> ( Sync, Saves )
named pairs sync =
    let
        new =
            pairs
                |> List.map (Tuple.mapFirst userOf)
                |> List.filter (\( jid, name ) -> name /= "" && Dict.get jid sync.names /= Just name)
    in
    ( { sync | names = List.foldl (\( jid, name ) -> Dict.insert jid name) sync.names new }
    , List.map (\( jid, name ) -> ( "name:" ++ jid, Just name )) new
    )


{-| Keeps the phone numbers of these LIDs.
-}
learn : List ( String, String ) -> Sync -> ( Sync, Saves )
learn pairs sync =
    let
        new =
            List.filter (\( lid, phone ) -> Dict.get lid sync.numbers /= Just phone) pairs
    in
    ( { sync
        | numbers = List.foldl (\( lid, phone ) -> Dict.insert lid phone) sync.numbers new
        , lids = List.foldl (\( lid, phone ) -> Dict.insert phone lid) sync.lids new
      }
    , List.map (\( lid, phone ) -> ( "number:" ++ lid, Just phone )) new
    )


{-| The phone number's JID of an account, which may already be one.
-}
number : String -> Sync -> Maybe String
number jid sync =
    Jid.parse jid
        |> Maybe.andThen
            (\parsed ->
                if parsed.server == Jid.server then
                    Just (Jid.user parsed)

                else
                    Dict.get (Jid.user parsed) sync.numbers
            )


{-| The one JID to tell an account by, whichever of its two it goes by here:
its number's when we know it.
-}
person : String -> Sync -> String
person jid sync =
    number jid sync |> Maybe.withDefault (userOf jid)


{-| An account or group as people read it: a phone number as one, when it has
one we know, else the user part of its JID.
-}
address : String -> Sync -> String
address jid sync =
    Jid.readable (person jid sync)


userOf : String -> String
userOf jid =
    Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid


settings : String -> Sync -> Settings
settings jid sync =
    Dict.get jid sync.chats |> Maybe.withDefault plain


starred : Chat.Entry -> Sync -> Bool
starred entry sync =
    Set.member (entry.chat ++ ":" ++ entry.id) sync.starred


{-| The chat's newest message, as a change to the chat names it.
-}
last : String -> Chat.Chats -> List AppState.LastMessage
last jid chats =
    Chat.messages jid chats
        |> List.reverse
        |> List.take 1
        |> List.map
            (\e ->
                { key =
                    { jid = jid
                    , fromMe = e.fromMe
                    , id = e.id
                    , participant =
                        if Maybe.map .server (Jid.parse jid) == Just "g.us" && not e.fromMe then
                            Just e.sender

                        else
                            Nothing
                    }
                , timestamp = e.timestamp
                }
            )


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback



-- JSON


encodeContact : Contact -> Json.Encode.Value
encodeContact c =
    Json.Encode.object
        (List.filterMap identity
            [ c.name |> Maybe.map (\n -> ( "name", Json.Encode.string n ))
            , c.firstName |> Maybe.map (\n -> ( "firstName", Json.Encode.string n ))
            ]
        )


contactDecoder : Json.Decode.Decoder Contact
contactDecoder =
    Json.Decode.map2 Contact
        (Json.Decode.maybe (Json.Decode.field "name" Json.Decode.string))
        (Json.Decode.maybe (Json.Decode.field "firstName" Json.Decode.string))


encodeSettings : Settings -> Json.Encode.Value
encodeSettings s =
    Json.Encode.object
        (List.filterMap identity
            [ s.pinned |> Maybe.map (\t -> ( "pinned", Json.Encode.int t ))
            , Just ( "archived", Json.Encode.bool s.archived )
            , case s.muted of
                Unmuted ->
                    Nothing

                Muted until ->
                    Just ( "muted", until |> Maybe.map Json.Encode.int |> Maybe.withDefault (Json.Encode.string "forever") )
            , Just ( "unread", Json.Encode.bool s.unread )
            , Just ( "locked", Json.Encode.bool s.locked )
            ]
        )


settingsDecoder : Json.Decode.Decoder Settings
settingsDecoder =
    Json.Decode.map5 Settings
        (Json.Decode.maybe (Json.Decode.field "pinned" Json.Decode.int))
        (Json.Decode.field "archived" Json.Decode.bool)
        (Json.Decode.maybe (Json.Decode.field "muted" (Json.Decode.oneOf [ Json.Decode.map Just Json.Decode.int, Json.Decode.succeed Nothing ]))
            |> Json.Decode.map (Maybe.map Muted >> Maybe.withDefault Unmuted)
        )
        (Json.Decode.field "unread" Json.Decode.bool)
        (Json.Decode.field "locked" Json.Decode.bool)
