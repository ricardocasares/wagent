module WhatsApp.Messages exposing
    ( Store, Me, load, preKey, addPreKeys, clear, address
    , Received, receive, numbers, text
    , Outgoing, devicesQuery, devices, bundlesQuery, bundles, start, lacking, encrypt
    , membersQuery, recipients, encryptGroup, rekey
    , peer
    )

{-| End-to-end messages: the Signal keys we hold, decrypting what arrives and
encrypting what we send, as pure steps. The client chains them with its
queries.

@docs Store, Me, load, preKey, addPreKeys, clear, address
@docs Received, receive, numbers, text
@docs Outgoing, devicesQuery, devices, bundlesQuery, bundles, start, lacking, encrypt
@docs membersQuery, recipients, encryptGroup, rekey
@docs peer

-}

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode
import Dict
import Drbg
import Json.Decode
import Json.Encode
import Set
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Change as Change
import WhatsApp.Chat as Chat
import WhatsApp.Creds as Creds
import WhatsApp.Device as Device
import WhatsApp.Group as Group
import WhatsApp.Jid as Jid
import WhatsApp.Message as Message
import WhatsApp.Proto as Proto
import WhatsApp.SenderKey as SenderKey
import WhatsApp.Signal as Signal


{-| Our one-time pre-keys by id, our Signal sessions by address
(`user[_domain].device`), and other members' group sender keys by
`group::address`. `mine` is our own sender key by group, `holders` the
devices (JIDs) we have handed it to.
-}
type alias Store =
    { preKeys : Dict.Dict Int Creds.KeyPair
    , sessions : Dict.Dict String Signal.Session
    , senderKeys : Dict.Dict String SenderKey.Theirs
    , mine : Dict.Dict String SenderKey.Mine
    , holders : Dict.Dict String (Set.Set String)
    }


{-| Who we are: our keys and the account that linked us.
-}
type alias Me =
    { creds : Creds.Creds, account : Device.Account }


type alias Saves =
    List ( String, Maybe String )



-- STORAGE


{-| The store from what IndexedDB holds.
-}
load : Dict.Dict String String -> Store
load entries =
    Dict.foldl
        (\key value store ->
            case String.split ":" key of
                [ "pre-key", id ] ->
                    case ( String.toInt id, Json.Decode.decodeString keyPairDecoder value ) of
                        ( Just n, Ok keys ) ->
                            { store | preKeys = Dict.insert n keys store.preKeys }

                        _ ->
                            store

                "session" :: rest ->
                    case Base64.toBytes value |> Maybe.andThen Signal.decode of
                        Just session ->
                            { store | sessions = Dict.insert (String.join ":" rest) session store.sessions }

                        Nothing ->
                            store

                "sender-key" :: rest ->
                    case Base64.toBytes value |> Maybe.andThen SenderKey.decodeTheirs of
                        Just theirs ->
                            { store | senderKeys = Dict.insert (String.join ":" rest) theirs store.senderKeys }

                        Nothing ->
                            store

                "own-sender-key" :: rest ->
                    case Base64.toBytes value |> Maybe.andThen SenderKey.decodeMine of
                        Just mine ->
                            { store | mine = Dict.insert (String.join ":" rest) mine store.mine }

                        Nothing ->
                            store

                "sender-key-memory" :: rest ->
                    case Json.Decode.decodeString (Json.Decode.list Json.Decode.string) value of
                        Ok jids ->
                            { store | holders = Dict.insert (String.join ":" rest) (Set.fromList jids) store.holders }

                        Err _ ->
                            store

                _ ->
                    store
        )
        clear
        entries


clear : Store
clear =
    { preKeys = Dict.empty, sessions = Dict.empty, senderKeys = Dict.empty, mine = Dict.empty, holders = Dict.empty }


preKey : Int -> String
preKey id =
    "pre-key:" ++ String.fromInt id


{-| Adds freshly generated one-time pre-keys and what to save for them.
-}
addPreKeys : List ( Int, Creds.KeyPair ) -> Store -> ( Store, Saves )
addPreKeys keys store =
    ( { store | preKeys = List.foldl (\( id, k ) -> Dict.insert id k) store.preKeys keys }
    , List.map (\( id, k ) -> ( preKey id, Just (Json.Encode.encode 0 (encodeKeyPair k)) )) keys
    )


saveSession : String -> Signal.Session -> ( String, Maybe String )
saveSession addr session =
    ( "session:" ++ addr, Just (Base64.fromBytes (Signal.encode session)) )


saveSenderKey : String -> SenderKey.Theirs -> ( String, Maybe String )
saveSenderKey key theirs =
    ( "sender-key:" ++ key, Just (Base64.fromBytes (SenderKey.encodeTheirs theirs)) )


saveMine : String -> SenderKey.Mine -> ( String, Maybe String )
saveMine group mine =
    ( "own-sender-key:" ++ group, Just (Base64.fromBytes (SenderKey.encodeMine mine)) )


saveHolders : String -> Set.Set String -> ( String, Maybe String )
saveHolders group jids =
    ( "sender-key-memory:" ++ group, Just (Json.Encode.encode 0 (Json.Encode.list Json.Encode.string (Set.toList jids))) )


{-| The Signal address of a device JID: `user.device`, with the domain for
LID (`_1`) and hosted (`_128`, `_129`) accounts.
-}
address : String -> Maybe String
address jid =
    Jid.parse jid
        |> Maybe.andThen
            (\j ->
                if j.user == "" then
                    Nothing

                else
                    Just
                        ((case j.server of
                            "lid" ->
                                j.user ++ "_1"

                            "hosted" ->
                                j.user ++ "_128"

                            "hosted.lid" ->
                                j.user ++ "_129"

                            _ ->
                                j.user
                         )
                            ++ "."
                            ++ String.fromInt j.device
                        )
            )



-- RECEIVING


{-| What a `<message>` stanza amounts to: the entry to show (if it says
something) and its media, or the change it makes to an earlier one (a
reaction, an edit, a revoke, a vote), a history-sync chunk and the app-state keys our
own phone shared in it, whether any part decrypted, the receipt to send, and
the changed keys.
-}
type alias Received =
    { entry : Maybe Chat.Entry
    , media : Maybe Message.MediaMessage
    , change : Maybe Change.Change
    , history : Maybe Message.History
    , keys : List Message.SharedKey
    , decrypted : Bool
    , receipt : Maybe BinaryNode.Node
    , store : Store
    , drbg : Drbg.Drbg
    , saves : Saves
    }


type alias Route =
    { chat : String, author : String, fromMe : Bool }


receive : Me -> BinaryNode.Node -> Drbg.Drbg -> Store -> Received
receive me node drbg store =
    let
        attr name =
            BinaryNode.attr name node

        nothing =
            { entry = Nothing, media = Nothing, change = Nothing, history = Nothing, keys = [], decrypted = False, receipt = Nothing, store = store, drbg = drbg, saves = [] }
    in
    case ( attr "id", attr "from", Maybe.andThen (route me node) (attr "from") ) of
        ( Just id, Just _, Just r ) ->
            let
                parts =
                    List.foldl (decryptPart me r) { store = store, drbg = drbg, saves = [], message = Nothing } (BinaryNode.children "enc" node)

                timestamp =
                    attr "t" |> Maybe.andThen String.toInt |> Maybe.withDefault 0
            in
            case parts.message of
                Just message ->
                    let
                        chat =
                            if r.fromMe then
                                Maybe.withDefault r.chat message.destination

                            else
                                r.chat
                    in
                    { entry =
                        text message.body
                            |> Maybe.map
                                (\t ->
                                    { chat = chat
                                    , id = id
                                    , sender = r.author
                                    , name =
                                        if r.fromMe then
                                            Nothing

                                        else
                                            attr "notify"
                                    , fromMe = r.fromMe
                                    , timestamp = timestamp
                                    , text = t
                                    , kind = Chat.Said
                                    , status =
                                        if r.fromMe then
                                            Chat.Sent

                                        else
                                            Chat.Delivered
                                    , quote =
                                        message.context.quote
                                            |> Maybe.map (\q -> { id = q.id, sender = q.participant, text = Maybe.andThen text q.message })
                                    , reactions = Dict.empty
                                    , revision = Chat.Original
                                    , timer =
                                        case message.body of
                                            Message.Disappearing seconds ->
                                                Just seconds

                                            _ ->
                                                Nothing
                                    }
                                )
                    , change = change me node r chat message.body
                    , media =
                        case message.body of
                            Message.Media m ->
                                Just m

                            _ ->
                                Nothing
                    , history =
                        if r.fromMe then
                            message.history

                        else
                            Nothing
                    , keys =
                        if r.fromMe then
                            Maybe.withDefault [] message.keyShare

                        else
                            []
                    , decrypted = True
                    , receipt = Just (receipt id r node)
                    , store = parts.store
                    , drbg = parts.drbg
                    , saves = parts.saves
                    }

                Nothing ->
                    { nothing | store = parts.store, drbg = parts.drbg, saves = parts.saves }

        _ ->
            nothing


{-| Which chat a message belongs to and who wrote it. A message from one of
our own devices to someone else names them as `recipient`.
-}
route : Me -> BinaryNode.Node -> String -> Maybe Route
route me node from =
    let
        mine jid =
            sameUser jid me.account.jid || Maybe.withDefault False (Maybe.map (sameUser jid) me.account.lid)
    in
    Jid.parse from
        |> Maybe.andThen
            (\{ server } ->
                if server == "g.us" then
                    BinaryNode.attr "participant" node
                        |> Maybe.map (\participant -> { chat = from, author = participant, fromMe = mine participant })

                else if List.member server [ "s.whatsapp.net", "lid", "hosted", "hosted.lid" ] then
                    case BinaryNode.attr "recipient" node of
                        Just recipient ->
                            if mine from then
                                Just { chat = recipient, author = from, fromMe = True }

                            else
                                Nothing

                        Nothing ->
                            Just { chat = from, author = from, fromMe = mine from }

                else
                    Nothing
            )


{-| The LIDs a `<message>` names with their phone numbers: its author, and
whom one of our own went to.
-}
numbers : BinaryNode.Node -> List ( String, String )
numbers node =
    let
        attr name =
            BinaryNode.attr name node

        pairs jid names =
            List.filterMap (\name -> Maybe.map2 Jid.numbered jid (attr name) |> Maybe.andThen identity) names
    in
    case attr "participant" of
        Just author ->
            pairs (Just author) [ "participant_pn", "participant_lid" ]

        Nothing ->
            pairs (attr "from") [ "sender_pn", "sender_lid" ]
                ++ pairs (attr "recipient") [ "peer_recipient_pn", "peer_recipient_lid" ]


sameUser : String -> String -> Bool
sameUser a b =
    case ( Jid.parse a, Jid.parse b ) of
        ( Just x, Just y ) ->
            x.user == y.user && x.server == y.server

        _ ->
            False


type alias Parts =
    { store : Store, drbg : Drbg.Drbg, saves : Saves, message : Maybe Message.Message }


{-| Decrypts one `<enc>`: `pkmsg`/`msg` with the author's session, `skmsg`
with their sender key for the group. A sender key distribution inside a
message is stored for the group's later messages.
-}
decryptPart : Me -> Route -> BinaryNode.Node -> Parts -> Parts
decryptPart me r enc parts =
    let
        ciphertext =
            case enc.content of
                BinaryNode.Data b ->
                    Just b

                _ ->
                    Nothing

        authorAddress =
            address r.author

        store =
            parts.store
    in
    case ( BinaryNode.attr "type" enc, ciphertext, authorAddress ) of
        ( Just kind, Just bytes, Just addr ) ->
            if kind == "pkmsg" || kind == "msg" then
                let
                    message =
                        if kind == "pkmsg" then
                            Signal.Pkmsg bytes

                        else
                            Signal.Msg bytes
                in
                case Signal.decrypt me.creds (\id -> Dict.get id store.preKeys) message parts.drbg (Dict.get addr store.sessions) of
                    Ok d ->
                        let
                            consumed =
                                case d.preKey of
                                    Just id ->
                                        { preKeys = Dict.remove id store.preKeys, saves = [ ( preKey id, Nothing ) ] }

                                    Nothing ->
                                        { preKeys = store.preKeys, saves = [] }

                            next =
                                { parts
                                    | store = { store | sessions = Dict.insert addr d.session store.sessions, preKeys = consumed.preKeys }
                                    , drbg = d.drbg
                                    , saves = parts.saves ++ saveSession addr d.session :: consumed.saves
                                }
                        in
                        withMessage addr d.plaintext next

                    Err _ ->
                        parts

            else if kind == "skmsg" then
                let
                    key =
                        r.chat ++ "::" ++ addr
                in
                case Dict.get key store.senderKeys of
                    Just theirs ->
                        case SenderKey.decrypt bytes theirs of
                            Ok ( plaintext, updated ) ->
                                withMessage addr
                                    plaintext
                                    { parts
                                        | store = { store | senderKeys = Dict.insert key updated store.senderKeys }
                                        , saves = parts.saves ++ [ saveSenderKey key updated ]
                                    }

                            Err _ ->
                                parts

                    Nothing ->
                        parts

            else
                parts

        _ ->
            parts


withMessage : String -> Bytes.Bytes -> Parts -> Parts
withMessage addr plaintext parts =
    case Message.unpad plaintext |> Maybe.andThen Message.decode of
        Just message ->
            let
                store =
                    parts.store

                withKey =
                    case message.distribution of
                        Just d ->
                            let
                                key =
                                    d.groupId ++ "::" ++ addr
                            in
                            case SenderKey.process d.bytes (Dict.get key store.senderKeys) of
                                Ok theirs ->
                                    { parts
                                        | store = { store | senderKeys = Dict.insert key theirs store.senderKeys }
                                        , saves = parts.saves ++ [ saveSenderKey key theirs ]
                                    }

                                Err _ ->
                                    parts

                        Nothing ->
                            parts
            in
            { withKey
                | message =
                    case ( message.body, parts.message ) of
                        ( Message.Unsupported, Just earlier ) ->
                            Just earlier

                        _ ->
                            Just message
            }

        Nothing ->
            parts


{-| What to show for a message body; `Nothing` for what isn't shown (protocol
messages, sender key handovers) and for what changes an earlier message
(reactions, edits, revokes, votes).
-}
text : Message.Body -> Maybe String
text body =
    case body of
        Message.Text t ->
            Just t

        Message.Media m ->
            Just ("[" ++ Message.kindToString m.kind ++ "]" ++ (orElse m.name m.caption |> Maybe.map ((++) " ") |> Maybe.withDefault ""))

        Message.Disappearing 0 ->
            Just "Disappearing messages turned off"

        Message.Disappearing seconds ->
            Just ("Disappearing messages turned on: " ++ duration seconds)

        Message.Reaction _ ->
            Nothing

        Message.Edit _ ->
            Nothing

        Message.Revoke _ ->
            Nothing

        Message.Vote _ ->
            Nothing

        Message.Unsupported ->
            Nothing


duration : Int -> String
duration seconds =
    let
        unit size name =
            String.fromInt (seconds // size)
                ++ " "
                ++ name
                ++ (if seconds // size == 1 then
                        ""

                    else
                        "s"
                   )
    in
    if modBy 86400 seconds == 0 then
        unit 86400 "day"

    else if modBy 3600 seconds == 0 then
        unit 3600 "hour"

    else
        unit 1 "second"


{-| What a reaction, edit, revoke or vote does to the message its key names in
`chat`, by the stanza's author.
-}
change : Me -> BinaryNode.Node -> Route -> String -> Message.Body -> Maybe Change.Change
change me node r chat body =
    let
        user jid =
            Jid.parse jid |> Maybe.map Jid.user |> Maybe.withDefault jid

        by =
            user
                (if r.fromMe then
                    me.account.jid

                 else
                    r.author
                )

        mine =
            List.filterMap (Maybe.map user) [ Just me.account.jid, me.account.lid ]

        -- The author by number and by LID: the stanza names them both ways.
        names =
            if r.fromMe then
                mine

            else
                by :: List.filterMap (\name -> BinaryNode.attr name node |> Maybe.map user) [ "participant_pn", "participant_lid", "sender_pn", "sender_lid" ]

        on key action =
            Just { chat = chat, id = key.id, by = by, fromMe = r.fromMe, action = action }
    in
    case body of
        Message.Reaction reaction ->
            on reaction.key (Change.React reaction.text)

        Message.Edit edit ->
            on edit.key (Change.Edit edit.text)

        Message.Revoke key ->
            on key Change.Revoke

        Message.Vote vote ->
            on vote.key (Change.Vote { name = BinaryNode.attr "notify" node, creators = mine, voters = names, payload = vote.payload, iv = vote.iv })
                -- One vote each, and contacts are known by number.
                |> Maybe.map (\voted -> { voted | by = List.filter (String.endsWith ("@" ++ Jid.server)) names |> List.head |> Maybe.withDefault by })

        _ ->
            Nothing


{-| The delivery receipt. Our own message from another device gets a `sender`
receipt addressed to that device; a peer message from our phone (protocol
messages such as key shares and history sync notifications) a `peer_msg`
one, as robotina's `deliveryReceipt`.
-}
receipt : String -> Route -> BinaryNode.Node -> BinaryNode.Node
receipt id r node =
    let
        participant =
            BinaryNode.attr "participant" node

        direct =
            case Jid.parse r.chat |> Maybe.map .server of
                Just "g.us" ->
                    False

                _ ->
                    True
    in
    { tag = "receipt"
    , attrs =
        ( "id", id )
            :: (if BinaryNode.attr "category" node == Just "peer" then
                    List.filterMap identity [ Just ( "to", r.chat ), Maybe.map (Tuple.pair "participant") participant, Just ( "type", "peer_msg" ) ]

                else if r.fromMe && direct then
                    [ ( "recipient", r.chat ), ( "to", r.author ), ( "type", "sender" ) ]

                else if r.fromMe then
                    List.filterMap identity [ Just ( "to", r.chat ), Maybe.map (Tuple.pair "participant") participant, Just ( "type", "sender" ) ]

                else
                    List.filterMap identity [ Just ( "to", r.chat ), Maybe.map (Tuple.pair "participant") participant ]
               )
    , content = BinaryNode.Empty
    }



-- SENDING


{-| A message on its way to a chat: a text, a reaction, an edit, …
-}
type alias Outgoing =
    { chat : String, id : String, message : Message.Encoded }


{-| Asks which devices the chat's user and we ourselves have.
-}
devicesQuery : Me -> String -> String -> BinaryNode.Node
devicesQuery me chat id =
    let
        ownUser =
            if Maybe.map .server (Jid.parse chat) == Just "lid" then
                Maybe.withDefault me.account.jid me.account.lid

            else
                me.account.jid
    in
    membersQuery [ chat, ownUser ] id


{-| Asks which devices these users have: a group's members, us among them.
-}
membersQuery : List String -> String -> BinaryNode.Node
membersQuery jids id =
    let
        users =
            List.foldr
                (\u acc ->
                    if List.member u acc then
                        acc

                    else
                        u :: acc
                )
                []
                (List.filterMap (Jid.parse >> Maybe.map Jid.user) jids)
    in
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", "get" ), ( "xmlns", "usync" ) ]
    , content =
        BinaryNode.Nodes
            [ { tag = "usync"
              , attrs = [ ( "context", "message" ), ( "mode", "query" ), ( "sid", id ), ( "last", "true" ), ( "index", "0" ) ]
              , content =
                    BinaryNode.Nodes
                        [ { tag = "query", attrs = [], content = BinaryNode.Nodes [ { tag = "devices", attrs = [ ( "version", "2" ) ], content = BinaryNode.Empty } ] }
                        , { tag = "list", attrs = [], content = BinaryNode.Nodes (List.map (\u -> { tag = "user", attrs = [ ( "jid", u ) ], content = BinaryNode.Empty }) users) }
                        ]
              }
            ]
    }


{-| The device JIDs in a usync reply, without this device. A companion
(device > 0) needs a key index to count.
-}
devices : Me -> BinaryNode.Node -> List String
devices me reply =
    let
        ours =
            List.filterMap Jid.parse (me.account.jid :: Maybe.withDefault [] (Maybe.map List.singleton me.account.lid))

        ownDevice =
            Jid.parse me.account.jid |> Maybe.map .device |> Maybe.withDefault 0
    in
    reply
        |> BinaryNode.child "usync"
        |> Maybe.andThen (BinaryNode.child "list")
        |> Maybe.map (BinaryNode.children "user")
        |> Maybe.withDefault []
        |> List.concatMap
            (\user ->
                case BinaryNode.attr "jid" user |> Maybe.andThen Jid.parse of
                    Just jid ->
                        user
                            |> BinaryNode.child "devices"
                            |> Maybe.andThen (BinaryNode.child "device-list")
                            |> Maybe.map (BinaryNode.children "device")
                            |> Maybe.withDefault []
                            |> List.filterMap
                                (\d ->
                                    BinaryNode.attr "id" d
                                        |> Maybe.andThen String.toInt
                                        |> Maybe.andThen
                                            (\n ->
                                                let
                                                    keyIndex =
                                                        BinaryNode.attr "key-index" d |> Maybe.andThen String.toInt |> Maybe.withDefault 0

                                                    isOurs =
                                                        n == ownDevice && List.any (\o -> o.user == jid.user && o.server == jid.server) ours
                                                in
                                                if n >= 0 && (n == 0 || keyIndex > 0) && not isOurs then
                                                    Just (Jid.toString { jid | device = n })

                                                else
                                                    Nothing
                                            )
                                )

                    Nothing ->
                        []
            )


{-| The devices we have no session with yet.
-}
lacking : List String -> Store -> List String
lacking jids store =
    List.filter (\jid -> address jid |> Maybe.map (\a -> not (Dict.member a store.sessions)) |> Maybe.withDefault False) jids


bundlesQuery : List String -> String -> BinaryNode.Node
bundlesQuery jids id =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", "get" ), ( "xmlns", "encrypt" ) ]
    , content =
        BinaryNode.Nodes
            [ { tag = "key", attrs = [], content = BinaryNode.Nodes (List.map (\j -> { tag = "user", attrs = [ ( "jid", j ) ], content = BinaryNode.Empty }) jids) } ]
    }


{-| The pre-key bundles in an `encrypt` reply, by device JID.
-}
bundles : BinaryNode.Node -> List ( String, Signal.Bundle )
bundles reply =
    reply
        |> BinaryNode.child "list"
        |> Maybe.map (BinaryNode.children "user")
        |> Maybe.withDefault []
        |> List.filterMap
            (\user ->
                let
                    bytesOf tag parent =
                        BinaryNode.child tag parent
                            |> Maybe.andThen
                                (\n ->
                                    case n.content of
                                        BinaryNode.Data b ->
                                            Just b

                                        _ ->
                                            Nothing
                                )

                    numberOf tag parent =
                        bytesOf tag parent |> Maybe.andThen bigEndian

                    signed =
                        BinaryNode.child "skey" user

                    oneTime =
                        BinaryNode.child "key" user
                            |> Maybe.andThen (\k -> Maybe.map2 (\id public -> { id = id, public = public }) (numberOf "id" k) (bytesOf "value" k))
                in
                Maybe.map5
                    (\jid registrationId identity signedId ( public, signature ) ->
                        ( jid
                        , { registrationId = registrationId
                          , identity = identity
                          , signedPreKey = { id = signedId, public = public, signature = signature }
                          , preKey = oneTime
                          }
                        )
                    )
                    (BinaryNode.attr "jid" user)
                    (numberOf "registration" user)
                    (bytesOf "identity" user)
                    (signed |> Maybe.andThen (numberOf "id"))
                    (signed |> Maybe.andThen (\s -> Maybe.map2 Tuple.pair (bytesOf "value" s) (bytesOf "signature" s)))
            )


{-| Starts sessions from fetched bundles; a bundle that doesn't verify is
skipped.
-}
start : Me -> List ( String, Signal.Bundle ) -> Drbg.Drbg -> Store -> ( Store, Drbg.Drbg, Saves )
start me fetched drbg store =
    List.foldl
        (\( jid, bundle ) ( s, d, saves ) ->
            case address jid of
                Just addr ->
                    case Signal.initiate me.creds bundle d (Dict.get addr s.sessions) of
                        Ok ( session, next ) ->
                            ( { s | sessions = Dict.insert addr session s.sessions }, next, saves ++ [ saveSession addr session ] )

                        Err _ ->
                            ( s, d, saves )

                Nothing ->
                    ( s, d, saves )
        )
        ( store, drbg, [] )
        fetched


{-| The `<message>` stanza for a message, encrypted for every device we have a
session with. Our own devices get it as a `deviceSentMessage` naming the
chat. A first message to a device carries our account-signed identity.
-}
encrypt : Me -> Outgoing -> List String -> Drbg.Drbg -> Store -> { stanza : BinaryNode.Node, store : Store, drbg : Drbg.Drbg, saves : Saves }
encrypt me outgoing targets drbg store =
    let
        message =
            outgoing.message.bytes

        own jid =
            sameUser jid me.account.jid || Maybe.withDefault False (Maybe.map (sameUser jid) me.account.lid)

        fanned =
            fanOut me
                (\jid ->
                    if own jid then
                        Message.deviceSent outgoing.chat message

                    else
                        message
                )
                outgoing.message.enc
                targets
                drbg
                store
    in
    { stanza =
        { tag = "message"
        , attrs = [ ( "id", outgoing.id ), ( "to", outgoing.chat ) ] ++ outgoing.message.attrs
        , content = BinaryNode.Nodes ({ tag = "participants", attrs = [], content = BinaryNode.Nodes fanned.nodes } :: fanned.identity ++ meta outgoing)
        }
    , store = fanned.store
    , drbg = fanned.drbg
    , saves = fanned.saves
    }


{-| The devices a text goes to one by one, over its 1:1 session: all of them
in a direct chat; in a group, those that don't hold our sender key yet
(hosted devices take no sender keys).
-}
recipients : Outgoing -> List String -> Store -> List String
recipients outgoing targets store =
    if Jid.isGroup outgoing.chat then
        let
            held =
                Dict.get outgoing.chat store.holders |> Maybe.withDefault Set.empty
        in
        List.filter
            (\jid -> not (Set.member jid held) && not (List.member (Maybe.map .server (Jid.parse jid)) [ Just "hosted", Just "hosted.lid" ]))
            targets

    else
        targets


{-| The `<message>` stanza for a text to a group: one `skmsg` under our
sender key for everybody (made on first use), plus the key itself, as a
`SenderKeyDistributionMessage` over 1:1 sessions, for the devices that don't
hold it yet. Those are remembered, so the next message is just the `skmsg`.
A first message to a device carries our account-signed identity.
-}
encryptGroup : Me -> Group.Addressing -> Outgoing -> List String -> Drbg.Drbg -> Store -> { stanza : BinaryNode.Node, store : Store, drbg : Drbg.Drbg, saves : Saves }
encryptGroup me addressing outgoing targets drbg store =
    let
        group =
            outgoing.chat

        ( key, drbg1 ) =
            case Dict.get group store.mine of
                Just existing ->
                    ( existing, drbg )

                Nothing ->
                    SenderKey.create drbg

        handover =
            Message.distribution { groupId = group, bytes = SenderKey.distribution key } (Bytes.Encode.encode (Bytes.Encode.sequence []))

        ( random, drbg2 ) =
            Drbg.bytes 1 drbg1

        ( ciphertext, advanced, drbg3 ) =
            SenderKey.encrypt (Message.pad (firstByte random) outgoing.message.bytes) drbg2 key

        fanned =
            fanOut me (always handover) outgoing.message.enc (recipients outgoing targets store) drbg3 store

        holders =
            Set.union (Set.fromList fanned.sent) (Dict.get group store.holders |> Maybe.withDefault Set.empty)

        final =
            fanned.store
    in
    { stanza =
        { tag = "message"
        , attrs = [ ( "addressing_mode", Group.mode addressing ), ( "id", outgoing.id ), ( "to", group ) ] ++ outgoing.message.attrs
        , content =
            BinaryNode.Nodes
                ({ tag = "enc", attrs = [ ( "v", "2" ), ( "type", "skmsg" ) ] ++ outgoing.message.enc, content = BinaryNode.Data ciphertext }
                    :: (if List.isEmpty fanned.nodes then
                            []

                        else
                            [ { tag = "participants", attrs = [], content = BinaryNode.Nodes fanned.nodes } ]
                       )
                    ++ fanned.identity
                    ++ meta outgoing
                )
        }
    , store = { final | mine = Dict.insert group advanced final.mine, holders = Dict.insert group holders final.holders }
    , drbg = fanned.drbg
    , saves = fanned.saves ++ [ saveMine group advanced, saveHolders group holders ]
    }


{-| What the server has to know about a message it can't read.
-}
meta : Outgoing -> List BinaryNode.Node
meta outgoing =
    if List.isEmpty outgoing.message.meta then
        []

    else
        [ { tag = "meta", attrs = outgoing.message.meta, content = BinaryNode.Empty } ]


{-| Forgets our sender key for a group and who holds it: someone left, so
the next message goes out under a new key, handed to everybody still there.
-}
rekey : String -> Store -> ( Store, Saves )
rekey group store =
    ( { store | mine = Dict.remove group store.mine, holders = Dict.remove group store.holders }
    , [ ( "own-sender-key:" ++ group, Nothing ), ( "sender-key-memory:" ++ group, Nothing ) ]
    )


{-| Pads and encrypts a payload for each device we have a session with (its
`<enc>` carrying `encAttrs` too): the `<to>` nodes, the devices they are for, and our `<device-identity>` when one
of them starts a session (`pkmsg`).
-}
fanOut : Me -> (String -> Bytes.Bytes) -> List ( String, String ) -> List String -> Drbg.Drbg -> Store -> { nodes : List BinaryNode.Node, sent : List String, identity : List BinaryNode.Node, store : Store, drbg : Drbg.Drbg, saves : Saves }
fanOut me payload encAttrs targets drbg store =
    let
        ( participants, final ) =
            List.foldl
                (\jid ( nodes, acc ) ->
                    case address jid |> Maybe.andThen (\a -> Dict.get a acc.store.sessions |> Maybe.map (Tuple.pair a)) of
                        Just ( addr, session ) ->
                            let
                                ( random, nextDrbg ) =
                                    Drbg.bytes 1 acc.drbg

                                ( encrypted, updated ) =
                                    Signal.encrypt me.creds (Message.pad (firstByte random) (payload jid)) session

                                ( kind, ciphertext ) =
                                    case encrypted of
                                        Signal.Pkmsg b ->
                                            ( "pkmsg", b )

                                        Signal.Msg b ->
                                            ( "msg", b )

                                accStore =
                                    acc.store
                            in
                            ( nodes ++ [ ( jid, kind, { tag = "to", attrs = [ ( "jid", jid ) ], content = BinaryNode.Nodes [ { tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ) ] ++ encAttrs, content = BinaryNode.Data ciphertext } ] } ) ]
                            , { store = { accStore | sessions = Dict.insert addr updated accStore.sessions }
                              , drbg = nextDrbg
                              , saves = acc.saves ++ [ saveSession addr updated ]
                              }
                            )

                        Nothing ->
                            ( nodes, acc )
                )
                ( [], { store = store, drbg = drbg, saves = [] } )
                targets
    in
    { nodes = List.map (\( _, _, node ) -> node) participants
    , sent = List.map (\( jid, _, _ ) -> jid) participants
    , identity =
        if List.any (\( _, kind, _ ) -> kind == "pkmsg") participants then
            [ { tag = "device-identity"
              , attrs = []
              , content =
                    BinaryNode.Data
                        (Proto.encodeSignedDeviceIdentity
                            { details = me.account.details
                            , accountSignatureKey = Just me.account.signatureKey
                            , accountSignature = me.account.signature
                            , deviceSignature = me.account.deviceSignature
                            }
                        )
              }
            ]

        else
            []
    , store = final.store
    , drbg = final.drbg
    , saves = final.saves
    }


{-| A peer message: a request to our own phone (`recipient`, its device 0),
encrypted on our session with it alone and sent with its `<enc>` directly
under the stanza, addressed `to` our account. `Nothing` without a session.
-}
peer : Me -> { recipient : String, to : String, id : String, attrs : List ( String, String ), message : Bytes.Bytes } -> Drbg.Drbg -> Store -> Maybe { stanza : BinaryNode.Node, store : Store, drbg : Drbg.Drbg, saves : Saves }
peer me request drbg store =
    address request.recipient
        |> Maybe.andThen (\addr -> Dict.get addr store.sessions |> Maybe.map (Tuple.pair addr))
        |> Maybe.map
            (\( addr, session ) ->
                let
                    ( random, nextDrbg ) =
                        Drbg.bytes 1 drbg

                    ( encrypted, updated ) =
                        Signal.encrypt me.creds (Message.pad (firstByte random) request.message) session

                    ( kind, ciphertext, identity ) =
                        case encrypted of
                            Signal.Pkmsg b ->
                                ( "pkmsg"
                                , b
                                , [ { tag = "device-identity"
                                    , attrs = []
                                    , content =
                                        BinaryNode.Data
                                            (Proto.encodeSignedDeviceIdentity
                                                { details = me.account.details
                                                , accountSignatureKey = Just me.account.signatureKey
                                                , accountSignature = me.account.signature
                                                , deviceSignature = me.account.deviceSignature
                                                }
                                            )
                                    }
                                  ]
                                )

                            Signal.Msg b ->
                                ( "msg", b, [] )
                in
                { stanza =
                    { tag = "message"
                    , attrs = [ ( "id", request.id ), ( "to", request.to ), ( "type", "text" ), ( "category", "peer" ) ] ++ request.attrs
                    , content =
                        BinaryNode.Nodes
                            ({ tag = "enc", attrs = [ ( "v", "2" ), ( "type", kind ) ], content = BinaryNode.Data ciphertext }
                                :: identity
                                ++ [ { tag = "meta", attrs = [ ( "appdata", "default" ) ], content = BinaryNode.Empty } ]
                            )
                    }
                , store = { store | sessions = Dict.insert addr updated store.sessions }
                , drbg = nextDrbg
                , saves = [ saveSession addr updated ]
                }
            )



-- BYTES


orElse : Maybe a -> Maybe a -> Maybe a
orElse first second =
    case first of
        Just _ ->
            first

        Nothing ->
            second


firstByte : Bytes.Bytes -> Int
firstByte bytes =
    Bytes.Decode.decode Bytes.Decode.unsignedInt8 bytes |> Maybe.withDefault 0


bigEndian : Bytes.Bytes -> Maybe Int
bigEndian bytes =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width bytes, 0 )
            (\( n, acc ) ->
                if n == 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done acc)

                else
                    Bytes.Decode.map (\b -> Bytes.Decode.Loop ( n - 1, acc * 256 + b )) Bytes.Decode.unsignedInt8
            )
        )
        bytes


encodeKeyPair : Creds.KeyPair -> Json.Encode.Value
encodeKeyPair keys =
    Json.Encode.object [ ( "public", Json.Encode.string (Base64.fromBytes keys.public) ), ( "private", Json.Encode.string (Base64.fromBytes keys.private) ) ]


keyPairDecoder : Json.Decode.Decoder Creds.KeyPair
keyPairDecoder =
    let
        b64 =
            Json.Decode.string
                |> Json.Decode.andThen
                    (\s ->
                        case Base64.toBytes s of
                            Just b ->
                                Json.Decode.succeed b

                            Nothing ->
                                Json.Decode.fail "invalid base64"
                    )
    in
    Json.Decode.map2 Creds.KeyPair (Json.Decode.field "public" b64) (Json.Decode.field "private" b64)
