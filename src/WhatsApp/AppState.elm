module WhatsApp.AppState exposing
    ( Collection(..), collections, name, collection
    , Keys, expand, valueMac, indexMac, snapshotMac, patchMac, encryptValue, decryptValue
    , State, empty, encodeState, stateDecoder
    , Operation(..), Record, Patch, Snapshot, Blob, Reply, Outcome(..), Resolved, Error(..)
    , replies, serverSync, resolve, patchFromBytes, patchToBytes, snapshotFromBytes, mutationsFromBytes
    , Decoded, Mutation, decodeSnapshot, decodePatches, apply, mutation
    , Input, encodePatch, syncQuery, patchQuery
    , keyRequest
    , Action(..), Setting(..), MessageKey
    , Modification(..), LastMessage, patchFor
    )

{-| App-state sync ("syncd"): how every device of an account keeps the same
chat settings (archived, pinned, muted, read), saved contacts, the user's
push name and a few account settings. All pure; the client does the
querying and storing. A port of robotina's `AppState.ts`.

  - The state is five **collections**, each a set of records keyed by an
    **index** (a JSON array such as `["archive", "<jid>"]`) whose value is a
    `SyncActionValue`, versioned by an integer. A device asks for the patches
    after its version, or a snapshot, with `syncQuery`, and publishes a change
    as a one-mutation patch with `patchQuery`.
  - Records are encrypted and authenticated with the account's **app-state
    keys** (32 bytes, shared by the phone), each expanded with HKDF into an
    index MAC key, a value encryption key (AES-256-CBC, IV in front), a value
    MAC key (HMAC-SHA512 cut to 32 bytes), a snapshot MAC key and a patch MAC
    key (both HMAC-SHA256).
  - A collection's integrity is an LT-hash over the value MACs of its live
    records, kept in `State` with each live index MAC's value MAC, so a
    removal can subtract what it replaces. Every patch carries the MAC of the
    hash after it and a MAC of itself; a snapshot carries the former.
  - Big snapshots and patches live on the media CDN (`Blob`): `resolve` says
    which it needs and takes them once downloaded.

@docs Collection, collections, name, collection
@docs Keys, expand, valueMac, indexMac, snapshotMac, patchMac, encryptValue, decryptValue
@docs State, empty, encodeState, stateDecoder
@docs Operation, Record, Patch, Snapshot, Blob, Reply, Outcome, Resolved, Error
@docs replies, serverSync, resolve, patchFromBytes, patchToBytes, snapshotFromBytes, mutationsFromBytes
@docs Decoded, Mutation, decodeSnapshot, decodePatches, apply, mutation
@docs Input, encodePatch, syncQuery, patchQuery
@docs keyRequest
@docs Action, Setting, MessageKey
@docs Modification, LastMessage, patchFor

-}

import Base64
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Dict
import Json.Decode
import Json.Encode
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode
import Protobuf.Types.Int64 as Int64
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Jid as Jid
import WhatsApp.LtHash as LtHash



-- COLLECTIONS


type Collection
    = CriticalBlock
    | CriticalUnblockLow
    | RegularHigh
    | RegularLow
    | Regular


collections : List Collection
collections =
    [ CriticalBlock, CriticalUnblockLow, RegularHigh, RegularLow, Regular ]


{-| The collection's name on the wire (and in storage).
-}
name : Collection -> String
name c =
    case c of
        CriticalBlock ->
            "critical_block"

        CriticalUnblockLow ->
            "critical_unblock_low"

        RegularHigh ->
            "regular_high"

        RegularLow ->
            "regular_low"

        Regular ->
            "regular"


collection : String -> Maybe Collection
collection wire =
    List.filter (\c -> name c == wire) collections |> List.head



-- KEYS AND MACS


{-| An app-state key expanded for use.
-}
type alias Keys =
    { index : Bytes.Bytes
    , value : Bytes.Bytes
    , mac : Bytes.Bytes
    , snapshot : Bytes.Bytes
    , patch : Bytes.Bytes
    }


{-| HKDF-SHA256 of the key data, 160 bytes, no salt, info `"WhatsApp
Mutation Keys"`.
-}
expand : Bytes.Bytes -> Keys
expand keyData =
    let
        expanded =
            Crypto.hkdf { salt = none, info = utf8 "WhatsApp Mutation Keys", length = 160 } keyData
    in
    { index = slice 0 32 expanded
    , value = slice 32 32 expanded
    , mac = slice 64 32 expanded
    , snapshot = slice 96 32 expanded
    , patch = slice 128 32 expanded
    }


type Operation
    = Set
    | Remove


{-| HMAC-SHA512 over `op ‖ keyId ‖ ciphertext ‖ u64be(len(op ‖ keyId))`,
cut to 32 bytes. `op` is 1 for a set, 2 for a removal.
-}
valueMac : Operation -> Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
valueMac operation ciphertext keyId key =
    let
        prefix =
            concat
                [ bytes
                    [ case operation of
                        Set ->
                            1

                        Remove ->
                            2
                    ]
                , keyId
                ]
    in
    slice 0 32 (Crypto.hmacSha512 key (concat [ prefix, ciphertext, u64be (Bytes.width prefix) ]))


indexMac : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes
indexMac index key =
    Crypto.hmacSha256 key index


{-| The MAC of a collection's LT-hash at a version.
-}
snapshotMac : LtHash.LtHash -> Int -> Collection -> Bytes.Bytes -> Bytes.Bytes
snapshotMac hash version c key =
    Crypto.hmacSha256 key (concat [ LtHash.toBytes hash, u64be version, utf8 (name c) ])


{-| The MAC of a patch: its snapshot MAC and value MACs.
-}
patchMac : Bytes.Bytes -> List Bytes.Bytes -> Int -> Collection -> Bytes.Bytes -> Bytes.Bytes
patchMac snapshot valueMacs version c key =
    Crypto.hmacSha256 key (concat (snapshot :: valueMacs ++ [ u64be version, utf8 (name c) ]))


{-| `iv ‖ AES-256-CBC(plaintext)`.
-}
encryptValue : Bytes.Bytes -> Bytes.Bytes -> Bytes.Bytes -> Maybe Bytes.Bytes
encryptValue key iv plaintext =
    Crypto.aesCbcEncrypt { key = key, iv = iv } plaintext |> Maybe.map (\c -> concat [ iv, c ])


decryptValue : Bytes.Bytes -> Bytes.Bytes -> Maybe Bytes.Bytes
decryptValue key ciphertext =
    if Bytes.width ciphertext < 16 then
        Nothing

    else
        Crypto.aesCbcDecrypt { key = key, iv = slice 0 16 ciphertext } (drop 16 ciphertext)



-- STATE


{-| What a device remembers about a collection: its version, the LT-hash of
its live records, and each live index MAC's (base64) value MAC.
-}
type alias State =
    { version : Int
    , hash : LtHash.LtHash
    , values : Dict.Dict String Bytes.Bytes
    }


{-| A collection nobody has written to yet.
-}
empty : State
empty =
    { version = 0, hash = LtHash.empty, values = Dict.empty }


encodeState : State -> Json.Encode.Value
encodeState state =
    Json.Encode.object
        [ ( "version", Json.Encode.int state.version )
        , ( "hash", Json.Encode.string (Base64.fromBytes (LtHash.toBytes state.hash)) )
        , ( "values", Json.Encode.dict identity (Base64.fromBytes >> Json.Encode.string) state.values )
        ]


stateDecoder : Json.Decode.Decoder State
stateDecoder =
    let
        base64 =
            Json.Decode.string |> Json.Decode.andThen (Base64.toBytes >> Maybe.map Json.Decode.succeed >> Maybe.withDefault (Json.Decode.fail "invalid base64"))
    in
    Json.Decode.map3 State
        (Json.Decode.field "version" Json.Decode.int)
        (Json.Decode.field "hash" (base64 |> Json.Decode.andThen (LtHash.fromBytes >> Maybe.map Json.Decode.succeed >> Maybe.withDefault (Json.Decode.fail "bad LT-hash"))))
        (Json.Decode.field "values" (Json.Decode.dict base64))



-- WIRE


{-| One record of a collection: the MAC of its index, its encrypted value
followed by the value MAC, and the id of the key both were made with.
-}
type alias Record =
    { index : Bytes.Bytes, value : Bytes.Bytes, keyId : Bytes.Bytes }


{-| One version step of a collection. `version` is the version it brings the
collection to (sync replies leave it out: it follows the previous one).
Its mutations are inline, or `external` on the CDN.
-}
type alias Patch =
    { version : Maybe Int
    , mutations : List ( Operation, Record )
    , external : Maybe Blob
    , snapshotMac : Bytes.Bytes
    , patchMac : Bytes.Bytes
    , keyId : Bytes.Bytes
    }


{-| A whole collection at one version.
-}
type alias Snapshot =
    { version : Int, records : List Record, mac : Bytes.Bytes, keyId : Bytes.Bytes }


{-| An `ExternalBlobReference`: a blob on the media CDN (media type
`app-state`), encrypted like media with `mediaKey`.
-}
type alias Blob =
    { mediaKey : Bytes.Bytes
    , directPath : String
    , size : Maybe Int
    , sha256 : Maybe Bytes.Bytes
    , encSha256 : Maybe Bytes.Bytes
    }


{-| One collection of a sync reply.
-}
type alias Reply =
    { collection : Collection, outcome : Outcome }


{-| The server refused the collection (`<error code text/>`), or served it:
a snapshot to download first, the patches after it, and whether it has more
patches than it sent.
-}
type Outcome
    = Refused { code : String, text : String }
    | Served { snapshot : Maybe Blob, patches : List Patch, more : Bool }


{-| Why app-state data could not be used: a key the phone has not shared (by
store id), a MAC that does not verify (local state diverged, or tampering),
data that is not what it should be, or blobs still to download.
-}
type Error
    = MissingKey String
    | Mac String
    | Malformed String
    | MissingBlobs (List Blob)


{-| The collections of a sync reply (`<iq><sync><collection…/>…</sync></iq>`).
-}
replies : BinaryNode.Node -> Result Error (List Reply)
replies reply =
    case BinaryNode.child "sync" reply of
        Just sync ->
            BinaryNode.children "collection" sync
                |> List.map parseCollection
                |> combine

        Nothing ->
            Err (Malformed "the sync reply has no <sync>")


parseCollection : BinaryNode.Node -> Result Error Reply
parseCollection node =
    let
        wire =
            BinaryNode.attr "name" node |> Maybe.withDefault ""
    in
    case ( collection wire, BinaryNode.child "error" node ) of
        ( Nothing, _ ) ->
            Err (Malformed ("unknown collection " ++ wire))

        ( Just c, Just error ) ->
            Ok { collection = c, outcome = Refused { code = BinaryNode.attr "code" error |> Maybe.withDefault "", text = BinaryNode.attr "text" error |> Maybe.withDefault "" } }

        ( Just c, Nothing ) ->
            let
                patches =
                    BinaryNode.child "patches" node
                        |> Maybe.withDefault node
                        |> BinaryNode.children "patch"
                        |> List.filterMap data
                        |> List.map (\b -> patchFromBytes b |> Result.fromMaybe (Malformed ("a " ++ wire ++ " patch does not decode")))
                        |> combine

                snapshot =
                    case BinaryNode.child "snapshot" node |> Maybe.andThen data of
                        Just b ->
                            Decode.decode blobDecoder b |> Maybe.andThen identity |> Maybe.map Just |> Result.fromMaybe (Malformed ("the " ++ wire ++ " snapshot reference does not decode"))

                        Nothing ->
                            Ok Nothing
            in
            Result.map2 (\ps s -> { collection = c, outcome = Served { snapshot = s, patches = ps, more = BinaryNode.attr "has_more_patches" node == Just "true" } }) patches snapshot


{-| The collections a `<notification type="server_sync">` says changed.
-}
serverSync : BinaryNode.Node -> List Collection
serverSync notification =
    BinaryNode.children "collection" notification
        |> List.filterMap (BinaryNode.attr "name" >> Maybe.andThen collection)


{-| A served collection with its blobs in place: the snapshot decoded, and
each patch with its mutations (the external ones included).
-}
type alias Resolved =
    { snapshot : Maybe Snapshot, patches : List ( Patch, List ( Operation, Record ) ) }


{-| Puts in the blobs a served collection needs: downloaded and decrypted,
by direct path. Fails with `MissingBlobs` naming the ones not supplied.
-}
resolve : Dict.Dict String Bytes.Bytes -> { a | snapshot : Maybe Blob, patches : List Patch } -> Result Error Resolved
resolve downloaded served =
    let
        needed =
            List.filterMap identity (served.snapshot :: List.map .external served.patches)

        missing =
            List.filter (\blob -> not (Dict.member blob.directPath downloaded)) needed

        get blob =
            Dict.get blob.directPath downloaded |> Maybe.withDefault none
    in
    if not (List.isEmpty missing) then
        Err (MissingBlobs missing)

    else
        Result.map2 Resolved
            (case served.snapshot of
                Just blob ->
                    snapshotFromBytes (get blob) |> Maybe.map Just |> Result.fromMaybe (Malformed "a snapshot does not decode")

                Nothing ->
                    Ok Nothing
            )
            (served.patches
                |> List.map
                    (\patch ->
                        case patch.external of
                            Just blob ->
                                mutationsFromBytes (get blob)
                                    |> Maybe.map (\external -> ( patch, patch.mutations ++ external ))
                                    |> Result.fromMaybe (Malformed "external mutations do not decode")

                            Nothing ->
                                Ok ( patch, patch.mutations )
                    )
                |> combine
            )



-- DECODING


{-| A decoded record: its index (`["archive", "<jid>"]`), what it means, when
it was written (milliseconds) and the app-state API version of the writer.
-}
type alias Mutation =
    { operation : Operation
    , index : List String
    , action : Action
    , timestamp : Int
    , version : Maybe Int
    }


{-| What decoding yields: the state after the data, the mutations (oldest
first, one per index: a later one replaces an earlier one, keeping its
place), and how many records were skipped because they did not verify.
-}
type alias Decoded =
    { state : State, mutations : List Mutation, skipped : Int }


{-| The mutation a record's decrypted value (`SyncActionData`) holds.
-}
mutation : Operation -> Bytes.Bytes -> Maybe Mutation
mutation operation plaintext =
    Decode.decode dataDecoder plaintext
        |> Maybe.andThen
            (\d ->
                d.index
                    |> Maybe.andThen text
                    |> Maybe.andThen (Json.Decode.decodeString (Json.Decode.list Json.Decode.string) >> Result.toMaybe)
                    |> Maybe.map (\index -> { operation = operation, index = index, action = d.value.action index, timestamp = d.value.timestamp, version = d.version })
            )


{-| Verifies the value MAC, decrypts and verifies the index MAC; `Nothing`
when the record does not verify or decrypt. Only a missing key fails.
-}
decodeRecord : Dict.Dict String Keys -> Operation -> Record -> Result Error (Maybe Mutation)
decodeRecord keys operation record =
    lookup keys record.keyId
        |> Result.map
            (\key ->
                let
                    width =
                        Bytes.width record.value

                    ciphertext =
                        slice 0 (width - 32) record.value
                in
                if width < 48 || not (same (drop (width - 32) record.value) (valueMac operation ciphertext record.keyId key.mac)) then
                    Nothing

                else
                    decryptValue key.value ciphertext
                        |> Maybe.andThen
                            (\plaintext ->
                                Decode.decode dataDecoder plaintext
                                    |> Maybe.andThen .index
                                    |> Maybe.andThen
                                        (\index ->
                                            if same (indexMac index key.index) record.index then
                                                mutation operation plaintext

                                            else
                                                Nothing
                                        )
                            )
            )


lookup : Dict.Dict String Keys -> Bytes.Bytes -> Result Error Keys
lookup keys id =
    Dict.get (Base64.fromBytes id) keys |> Result.fromMaybe (MissingKey (Base64.fromBytes id))


{-| Mixes a record's index and value MACs into the state. Removing a record
we never had subtracts nothing, as WhatsApp Web does.
-}
mix : Operation -> Bytes.Bytes -> Bytes.Bytes -> State -> State
mix operation index value state =
    let
        k =
            Base64.fromBytes index

        removed =
            Dict.get k state.values |> Maybe.map List.singleton |> Maybe.withDefault []
    in
    case operation of
        Remove ->
            { state | values = Dict.remove k state.values, hash = LtHash.subtractThenAdd state.hash removed [] }

        Set ->
            { state | values = Dict.insert k value state.values, hash = LtHash.subtractThenAdd state.hash removed [ value ] }


type alias Working =
    { state : State, mutations : Latest, skipped : Int }


{-| Every record is mixed into the hash, decodable or not: the server's MAC
covers them all.
-}
decodeRecords : Dict.Dict String Keys -> Bool -> List ( Operation, Record ) -> Working -> Result Error Working
decodeRecords keys report records working =
    case records of
        [] ->
            Ok working

        ( operation, record ) :: rest ->
            -- A `case`, not `Result.andThen`: the call below has to be a tail call, or a big account's snapshot overflows the stack.
            case decodeRecord keys operation record of
                Err error ->
                    Err error

                Ok decoded ->
                    let
                        mixed =
                            { working | state = mix operation record.index (drop (Bytes.width record.value - 32) record.value) working.state }
                    in
                    decodeRecords keys
                        report
                        rest
                        (case decoded of
                            Just m ->
                                if report then
                                    { mixed | mutations = upsert m mixed.mutations }

                                else
                                    mixed

                            Nothing ->
                                { mixed | skipped = mixed.skipped + 1 }
                        )


{-| The latest mutation of each index, numbered in the order the indexes
first came.
-}
type alias Latest =
    { count : Int, mutations : Dict.Dict String ( Int, Mutation ) }


fresh : Latest
fresh =
    { count = 0, mutations = Dict.empty }


upsert : Mutation -> Latest -> Latest
upsert m latest =
    let
        k =
            Json.Encode.encode 0 (Json.Encode.list Json.Encode.string m.index)
    in
    case Dict.get k latest.mutations of
        Just ( at, _ ) ->
            { latest | mutations = Dict.insert k ( at, m ) latest.mutations }

        Nothing ->
            { count = latest.count + 1, mutations = Dict.insert k ( latest.count, m ) latest.mutations }


ordered : Latest -> List Mutation
ordered latest =
    Dict.values latest.mutations |> List.sortBy Tuple.first |> List.map Tuple.second


{-| A whole collection from a snapshot: a fresh state at its version, whose
MAC must match. Mutations are reported only when the snapshot is newer than
`since`.
-}
decodeSnapshot : Collection -> Snapshot -> Dict.Dict String Keys -> Int -> Result Error Decoded
decodeSnapshot c snapshot keys since =
    decodeRecords keys (snapshot.version > since) (List.map (Tuple.pair Set) snapshot.records) { state = empty, mutations = fresh, skipped = 0 }
        |> Result.andThen
            (\working ->
                lookup keys snapshot.keyId
                    |> Result.andThen
                        (\key ->
                            if same (snapshotMac working.state.hash snapshot.version c key.snapshot) snapshot.mac then
                                Ok { state = { version = snapshot.version, hash = working.state.hash, values = working.state.values }, mutations = ordered working.mutations, skipped = working.skipped }

                            else
                                Err (Mac ("the " ++ name c ++ " snapshot at version " ++ String.fromInt snapshot.version ++ " does not verify"))
                        )
            )


{-| Applies patches, oldest first: each patch's MAC and the snapshot MAC
after it must verify. Only mutations from versions after `since` are
reported.
-}
decodePatches : Collection -> List ( Patch, List ( Operation, Record ) ) -> State -> Dict.Dict String Keys -> Int -> Result Error Decoded
decodePatches c patches initial keys since =
    let
        step ( patch, records ) result =
            Result.andThen
                (\working ->
                    let
                        version =
                            Maybe.withDefault (working.state.version + 1) patch.version

                        steps =
                            String.fromInt version
                    in
                    lookup keys patch.keyId
                        |> Result.andThen
                            (\key ->
                                if not (same (patchMac patch.snapshotMac (List.map (\( _, r ) -> drop (max 0 (Bytes.width r.value - 32)) r.value) records) version c key.patch) patch.patchMac) then
                                    Err (Mac ("the " ++ name c ++ " patch to version " ++ steps ++ " does not verify"))

                                else
                                    decodeRecords keys (version > since) records working
                                        |> Result.andThen
                                            (\decoded ->
                                                if same (snapshotMac decoded.state.hash version c key.snapshot) patch.snapshotMac then
                                                    let
                                                        state =
                                                            decoded.state
                                                    in
                                                    Ok { decoded | state = { state | version = version } }

                                                else
                                                    Err (Mac ("the " ++ name c ++ " state after version " ++ steps ++ " does not match the server's"))
                                            )
                            )
                )
                result
    in
    List.foldl step (Ok { state = initial, mutations = fresh, skipped = 0 }) patches
        |> Result.map (\working -> { state = working.state, mutations = ordered working.mutations, skipped = working.skipped })


{-| A resolved collection on top of `state`: the snapshot first, then the
patches.
-}
apply : Collection -> Dict.Dict String Keys -> Int -> State -> Resolved -> Result Error Decoded
apply c keys since state resolved =
    (case resolved.snapshot of
        Just snapshot ->
            decodeSnapshot c snapshot keys since

        Nothing ->
            Ok { state = state, mutations = [], skipped = 0 }
    )
        |> Result.andThen
            (\first ->
                if List.isEmpty resolved.patches then
                    Ok first

                else
                    decodePatches c resolved.patches first.state keys since
                        |> Result.map
                            (\next ->
                                { state = next.state
                                , mutations = List.foldl upsert (List.foldl upsert fresh first.mutations) next.mutations |> ordered
                                , skipped = first.skipped + next.skipped
                                }
                            )
            )



-- ENCODING A CHANGE


{-| A change to publish: one record of one collection, its value an encoded
`SyncActionValue`, and the app-state API version WhatsApp Web writes it with.
-}
type alias Input =
    { collection : Collection
    , index : List String
    , value : Bytes.Bytes
    , operation : Operation
    , version : Int
    }


{-| `input` as a patch on top of `state` under our key (`id` is its wire
id, `iv` 16 random bytes): the patch, the state after it (version + 1), and
the mutation it makes.
-}
encodePatch : Input -> { id : Bytes.Bytes, keys : Keys } -> State -> Bytes.Bytes -> Maybe { patch : Patch, state : State, mutation : Mutation }
encodePatch input key state iv =
    let
        index =
            utf8 (Json.Encode.encode 0 (Json.Encode.list Json.Encode.string input.index))

        plaintext =
            Encode.encode
                (Encode.message
                    [ ( 1, Encode.bytes index )
                    , ( 2, Encode.bytes input.value )
                    , ( 3, Encode.bytes none )
                    , ( 4, Encode.int32 input.version )
                    ]
                )
    in
    Maybe.map2
        (\ciphertext m ->
            let
                mac =
                    valueMac input.operation ciphertext key.id key.keys.mac

                indexBlob =
                    indexMac index key.keys.index

                mixed =
                    mix input.operation indexBlob mac state

                version =
                    state.version + 1

                snapshot =
                    snapshotMac mixed.hash version input.collection key.keys.snapshot
            in
            { patch =
                { version = Just version
                , mutations = [ ( input.operation, { index = indexBlob, value = concat [ ciphertext, mac ], keyId = key.id } ) ]
                , external = Nothing
                , snapshotMac = snapshot
                , patchMac = patchMac snapshot [ mac ] version input.collection key.keys.patch
                , keyId = key.id
                }
            , state = { mixed | version = version }
            , mutation = m
            }
        )
        (encryptValue key.keys.value iv plaintext)
        (mutation input.operation plaintext)



-- STANZAS


{-| `<iq type="set" xmlns="w:sync:app:state"><sync><collection name version
return_snapshot/>…</sync></iq>`.
-}
syncQuery : List { collection : Collection, version : Int, snapshot : Bool } -> String -> BinaryNode.Node
syncQuery requests id =
    iq id (List.map (\r -> collectionNode r.collection r.version r.snapshot BinaryNode.Empty) requests)


{-| The same iq carrying one patch, with the version before it.
-}
patchQuery : Collection -> Int -> Patch -> String -> BinaryNode.Node
patchQuery c versionBefore patch id =
    iq id [ collectionNode c versionBefore False (BinaryNode.Nodes [ { tag = "patch", attrs = [], content = BinaryNode.Data (patchToBytes patch) } ]) ]


iq : String -> List BinaryNode.Node -> BinaryNode.Node
iq id children =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", "set" ), ( "xmlns", "w:sync:app:state" ) ]
    , content = BinaryNode.Nodes [ { tag = "sync", attrs = [], content = BinaryNode.Nodes children } ]
    }


collectionNode : Collection -> Int -> Bool -> BinaryNode.Content -> BinaryNode.Node
collectionNode c version snapshot content =
    { tag = "collection"
    , attrs =
        [ ( "name", name c )
        , ( "version", String.fromInt version )
        , ( "return_snapshot"
          , if snapshot then
                "true"

            else
                "false"
          )
        ]
    , content = content
    }


{-| The peer message (`protocolMessage` of type `APP_STATE_SYNC_KEY_REQUEST`)
that asks our phone for the keys with these wire ids.
-}
keyRequest : List Bytes.Bytes -> Bytes.Bytes
keyRequest ids =
    Encode.encode
        (Encode.message
            [ ( 12
              , Encode.message
                    [ ( 2, Encode.int32 7 )
                    , ( 8, Encode.message [ ( 1, Encode.list (\id -> Encode.message [ ( 1, Encode.bytes id ) ]) ids ) ] )
                    ]
              )
            ]
        )



-- PROTOBUF


patchFromBytes : Bytes.Bytes -> Maybe Patch
patchFromBytes =
    Decode.decode
        (Decode.message { version = Nothing, mutations = [], external = Nothing, snapshotMac = Nothing, patchMac = Nothing, keyId = Nothing }
            [ Decode.optional 1 versionDecoder (\v r -> { r | version = v })
            , Decode.repeated 2 mutationDecoder .mutations (\v r -> { r | mutations = v })
            , Decode.optional 3 blobDecoder (\v r -> { r | external = Just v })
            , Decode.optional 4 (Decode.map Just Decode.bytes) (\v r -> { r | snapshotMac = v })
            , Decode.optional 5 (Decode.map Just Decode.bytes) (\v r -> { r | patchMac = v })
            , Decode.optional 6 (field 1 Decode.bytes) (\v r -> { r | keyId = v })
            ]
        )
        >> Maybe.andThen
            (\r ->
                Maybe.map5 (Patch r.version)
                    (all r.mutations)
                    (case r.external of
                        Just blob ->
                            Maybe.map Just blob

                        Nothing ->
                            Just Nothing
                    )
                    r.snapshotMac
                    r.patchMac
                    r.keyId
            )


patchToBytes : Patch -> Bytes.Bytes
patchToBytes patch =
    Encode.encode
        (Encode.message
            (List.filterMap identity
                [ patch.version |> Maybe.map (\v -> ( 1, Encode.message [ ( 1, Encode.uint64 (int64 v) ) ] ))
                , Just ( 2, Encode.list encodeMutation patch.mutations )
                , patch.external |> Maybe.map (\blob -> ( 3, encodeBlob blob ))
                , Just ( 4, Encode.bytes patch.snapshotMac )
                , Just ( 5, Encode.bytes patch.patchMac )
                , Just ( 6, Encode.message [ ( 1, Encode.bytes patch.keyId ) ] )
                ]
            )
        )


encodeMutation : ( Operation, Record ) -> Encode.Encoder
encodeMutation ( operation, record ) =
    Encode.message
        [ ( 1
          , Encode.int32
                (case operation of
                    Set ->
                        0

                    Remove ->
                        1
                )
          )
        , ( 2
          , Encode.message
                [ ( 1, Encode.message [ ( 1, Encode.bytes record.index ) ] )
                , ( 2, Encode.message [ ( 1, Encode.bytes record.value ) ] )
                , ( 3, Encode.message [ ( 1, Encode.bytes record.keyId ) ] )
                ]
          )
        ]


encodeBlob : Blob -> Encode.Encoder
encodeBlob blob =
    Encode.message
        (List.filterMap identity
            [ Just ( 1, Encode.bytes blob.mediaKey )
            , Just ( 2, Encode.string blob.directPath )
            , blob.size |> Maybe.map (\s -> ( 4, Encode.uint64 (int64 s) ))
            , blob.sha256 |> Maybe.map (\h -> ( 5, Encode.bytes h ))
            , blob.encSha256 |> Maybe.map (\h -> ( 6, Encode.bytes h ))
            ]
        )


snapshotFromBytes : Bytes.Bytes -> Maybe Snapshot
snapshotFromBytes =
    Decode.decode
        (Decode.message { version = Nothing, records = [], mac = Nothing, keyId = Nothing }
            [ Decode.optional 1 versionDecoder (\v r -> { r | version = v })
            , Decode.repeated 2 recordDecoder .records (\v r -> { r | records = v })
            , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | mac = v })
            , Decode.optional 4 (field 1 Decode.bytes) (\v r -> { r | keyId = v })
            ]
        )
        >> Maybe.andThen (\r -> Maybe.map4 Snapshot r.version (all r.records) r.mac r.keyId)


{-| The mutations of an external blob (`SyncdMutations`), once downloaded.
-}
mutationsFromBytes : Bytes.Bytes -> Maybe (List ( Operation, Record ))
mutationsFromBytes =
    Decode.decode (Decode.message [] [ Decode.repeated 1 mutationDecoder identity always ])
        >> Maybe.andThen all


versionDecoder : Decode.Decoder (Maybe Int)
versionDecoder =
    field 1 (Decode.map toInt Decode.uint64)


mutationDecoder : Decode.Decoder (Maybe ( Operation, Record ))
mutationDecoder =
    Decode.message { operation = Set, record = Nothing }
        [ Decode.optional 1
            (Decode.map
                (\n ->
                    if n == 1 then
                        Remove

                    else
                        Set
                )
                Decode.int32
            )
            (\v r -> { r | operation = v })
        , Decode.optional 2 recordDecoder (\v r -> { r | record = v })
        ]
        |> Decode.map (\r -> Maybe.map (Tuple.pair r.operation) r.record)


recordDecoder : Decode.Decoder (Maybe Record)
recordDecoder =
    Decode.message { index = Nothing, value = Nothing, keyId = Nothing }
        [ Decode.optional 1 (field 1 Decode.bytes) (\v r -> { r | index = v })
        , Decode.optional 2 (field 1 Decode.bytes) (\v r -> { r | value = v })
        , Decode.optional 3 (field 1 Decode.bytes) (\v r -> { r | keyId = v })
        ]
        |> Decode.map (\r -> Maybe.map3 Record r.index r.value r.keyId)


blobDecoder : Decode.Decoder (Maybe Blob)
blobDecoder =
    Decode.message { mediaKey = Nothing, directPath = Nothing, size = Nothing, sha256 = Nothing, encSha256 = Nothing }
        [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | mediaKey = v })
        , Decode.optional 2 (Decode.map Just Decode.string) (\v r -> { r | directPath = v })
        , Decode.optional 4 (Decode.map (toInt >> Just) Decode.uint64) (\v r -> { r | size = v })
        , Decode.optional 5 (Decode.map Just Decode.bytes) (\v r -> { r | sha256 = v })
        , Decode.optional 6 (Decode.map Just Decode.bytes) (\v r -> { r | encSha256 = v })
        ]
        |> Decode.map (\r -> Maybe.map2 (\key path -> { mediaKey = key, directPath = path, size = r.size, sha256 = r.sha256, encSha256 = r.encSha256 }) r.mediaKey r.directPath)


{-| A message's one field `n`, when present.
-}
field : Int -> Decode.Decoder a -> Decode.Decoder (Maybe a)
field n decoder =
    Decode.message Nothing [ Decode.optional n (Decode.map Just decoder) always ]



-- ACTIONS


{-| A message a record names: its chat, whether we sent it, its id, and its
author in a group.
-}
type alias MessageKey =
    { jid : String, fromMe : Bool, id : String, participant : Maybe String }


{-| What a mutation means. Chats are named by the JID in the record's index;
times are in milliseconds. `Unknown` is a record this client does not
interpret.
-}
type Action
    = Archive { jid : String, archived : Bool }
    | Pin { jid : String, pinned : Bool }
    | Mute { jid : String, muted : Bool, until : Maybe Int }
    | MarkRead { jid : String, read : Bool }
    | Star { key : MessageKey, starred : Bool }
    | DeleteMessage MessageKey
    | ClearChat String
    | DeleteChat String
    | Lock { jid : String, locked : Bool }
    | Contact { jid : String, name : Maybe String, firstName : Maybe String, username : Maybe String, lid : Maybe String, pn : Maybe String }
    | PushName String
    | LidMapping { lid : String, pn : String }
    | Setting Setting
    | Label { id : String, name : Maybe String, color : Maybe Int, deleted : Bool }
    | LabelAssociation { label : String, jid : String, message : Maybe String, labeled : Bool }
    | Unknown


type Setting
    = Locale String
    | TimeFormat24h Bool
    | UnarchiveChats Bool


{-| A decoded `SyncActionValue`: its time, and what it means given the
record's index.
-}
type alias Value =
    { timestamp : Int, action : List String -> Action }


dataDecoder : Decode.Decoder { index : Maybe Bytes.Bytes, value : Value, version : Maybe Int }
dataDecoder =
    Decode.message { index = Nothing, value = { timestamp = 0, action = \_ -> Unknown }, version = Nothing }
        [ Decode.optional 1 (Decode.map Just Decode.bytes) (\v r -> { r | index = v })
        , Decode.optional 2 valueDecoder (\v r -> { r | value = v })
        , Decode.optional 4 (Decode.map Just Decode.int32) (\v r -> { r | version = v })
        ]


valueDecoder : Decode.Decoder Value
valueDecoder =
    let
        action n decoder interpret =
            Decode.optional n decoder (\v r -> { r | action = interpret v })

        flag n =
            Decode.message False [ Decode.optional n Decode.bool always ]

        anything =
            Decode.message () []

        string n =
            field n Decode.string |> Decode.map (Maybe.andThen nonEmpty)

        chat f index =
            case index of
                _ :: jid :: _ ->
                    f jid

                _ ->
                    Unknown

        message f index =
            case index of
                _ :: jid :: id :: rest ->
                    f
                        { jid = jid
                        , id = id
                        , fromMe = List.head rest == Just "1"
                        , participant =
                            List.drop 1 rest
                                |> List.head
                                |> Maybe.andThen nonEmpty
                                |> Maybe.andThen
                                    (\p ->
                                        if p == "0" then
                                            Nothing

                                        else
                                            Just p
                                    )
                        }

                _ ->
                    Unknown

        contact =
            Decode.message { name = Nothing, firstName = Nothing, lid = Nothing, pn = Nothing, username = Nothing }
                [ Decode.optional 1 (Decode.map nonEmpty Decode.string) (\v r -> { r | name = v })
                , Decode.optional 2 (Decode.map nonEmpty Decode.string) (\v r -> { r | firstName = v })
                , Decode.optional 3 (Decode.map nonEmpty Decode.string) (\v r -> { r | lid = v })
                , Decode.optional 5 (Decode.map nonEmpty Decode.string) (\v r -> { r | pn = v })
                , Decode.optional 6 (Decode.map nonEmpty Decode.string) (\v r -> { r | username = v })
                ]

        suffix end jid =
            if String.endsWith end jid then
                Just jid

            else
                Nothing

        mute =
            Decode.message { muted = False, until = Nothing }
                [ Decode.optional 1 Decode.bool (\v r -> { r | muted = v })
                , Decode.optional 2
                    (Decode.map toInt Decode.int64)
                    (\v r ->
                        { r
                            | until =
                                if v == 0 then
                                    Nothing

                                else
                                    Just v
                        }
                    )
                ]

        label =
            Decode.message { name = Nothing, color = Nothing, deleted = False }
                [ Decode.optional 1 (Decode.map nonEmpty Decode.string) (\v r -> { r | name = v })
                , Decode.optional 2 (Decode.map Just Decode.int32) (\v r -> { r | color = v })
                , Decode.optional 4 Decode.bool (\v r -> { r | deleted = v })
                ]
    in
    Decode.message { timestamp = 0, action = \_ -> Unknown }
        [ Decode.optional 1 (Decode.map toInt Decode.int64) (\v r -> { r | timestamp = v })
        , action 2 (flag 1) (\starred -> message (\key -> Star { key = key, starred = starred }))
        , action 3 contact (\c -> chat (\jid -> Contact { jid = jid, name = c.name, firstName = c.firstName, username = c.username, lid = orElse (suffix "@lid" jid) c.lid, pn = orElse (suffix "@s.whatsapp.net" jid) c.pn }))
        , action 4 mute (\m -> chat (\jid -> Mute { jid = jid, muted = m.muted, until = m.until }))
        , action 5 (flag 1) (\pinned -> chat (\jid -> Pin { jid = jid, pinned = pinned }))
        , action 7 (string 1) (\n _ -> Maybe.map PushName n |> Maybe.withDefault Unknown)
        , action 14 label (\l -> chat (\id -> Label { id = id, name = l.name, color = l.color, deleted = l.deleted }))
        , action 15
            (flag 1)
            (\labeled index ->
                case index of
                    _ :: labelId :: jid :: rest ->
                        LabelAssociation { label = labelId, jid = jid, message = List.head rest, labeled = labeled }

                    _ ->
                        Unknown
            )
        , action 16 (string 1) (\l _ -> Maybe.map (Locale >> Setting) l |> Maybe.withDefault Unknown)
        , action 17 (flag 1) (\archived -> chat (\jid -> Archive { jid = jid, archived = archived }))
        , action 18 anything (\_ -> message DeleteMessage)
        , action 20 (flag 1) (\read -> chat (\jid -> MarkRead { jid = jid, read = read }))
        , action 21 anything (\_ -> chat ClearChat)
        , action 22 anything (\_ -> chat DeleteChat)
        , action 23 (flag 1) (\b _ -> Setting (UnarchiveChats b))
        , action 30 (flag 1) (\b _ -> Setting (TimeFormat24h b))
        , action 37 (string 1) (\pn -> chat (\lid -> Maybe.map (\p -> LidMapping { lid = lid, pn = p }) pn |> Maybe.withDefault Unknown))
        , action 50 (flag 1) (\locked -> chat (\jid -> Lock { jid = jid, locked = locked }))
        , action 61 contact (\c -> chat (\jid -> Contact { jid = jid, name = c.name, firstName = c.firstName, username = c.username, lid = suffix "@lid" jid, pn = Nothing }))
        ]



-- CHANGES WE MAKE


{-| A message a chat change applies up to: its key and timestamp (seconds).
-}
type alias LastMessage =
    { key : MessageKey, timestamp : Int }


{-| A change to a chat. Archiving, reading, clearing and deleting take the
chat's latest messages, newest last, so other devices know which messages the
change covers. A mute `until` is in milliseconds; `Nothing` is forever.
-}
type Modification
    = ArchiveChat { archived : Bool, last : List LastMessage }
    | PinChat Bool
    | MuteChat { muted : Bool, until : Maybe Int }
    | MarkChatRead { read : Bool, last : List LastMessage }
    | StarMessage { key : MessageKey, starred : Bool }
    | DeleteMessageForMe { key : MessageKey, timestamp : Int }
    | ClearChatMessages (List LastMessage)
    | DeleteWholeChat (List LastMessage)
    | SaveContact { name : String, firstName : Maybe String }


{-| The record a change to `jid` writes, with the collection and API version
WhatsApp Web uses for it. `timestamp` is the change's time in milliseconds.
-}
patchFor : String -> Modification -> Int -> Input
patchFor jid modification time =
    let
        value n fields =
            Encode.encode (Encode.message [ ( 1, Encode.int64 (int64 time) ), ( n, Encode.message fields ) ])

        set c index n fields version =
            { collection = c, index = index, value = value n fields, operation = Set, version = version }

        messageIndex kind key =
            [ kind
            , jid
            , key.id
            , if key.fromMe then
                "1"

              else
                "0"
            , Maybe.withDefault "0" key.participant
            ]
    in
    case modification of
        ArchiveChat { archived, last } ->
            set RegularLow [ "archive", jid ] 17 [ ( 1, Encode.bool archived ), ( 2, range last ) ] 3

        PinChat pinned ->
            set RegularLow [ "pin_v1", jid ] 5 [ ( 1, Encode.bool pinned ) ] 5

        MuteChat { muted, until } ->
            set RegularHigh
                [ "mute", jid ]
                4
                (( 1, Encode.bool muted )
                    :: (case ( muted, until ) of
                            ( True, Just end ) ->
                                [ ( 2, Encode.int64 (int64 end) ) ]

                            _ ->
                                []
                       )
                )
                2

        MarkChatRead { read, last } ->
            set RegularLow [ "markChatAsRead", jid ] 20 [ ( 1, Encode.bool read ), ( 2, range last ) ] 3

        StarMessage { key, starred } ->
            set RegularLow (messageIndex "star" key) 2 [ ( 1, Encode.bool starred ) ] 2

        DeleteMessageForMe { key, timestamp } ->
            set RegularHigh (messageIndex "deleteMessageForMe" key) 18 [ ( 1, Encode.bool False ), ( 2, Encode.int64 (int64 timestamp) ) ] 3

        ClearChatMessages last ->
            set RegularHigh [ "clearChat", jid, "1", "0" ] 21 [ ( 1, range last ) ] 6

        DeleteWholeChat last ->
            set RegularHigh [ "deleteChat", jid, "1" ] 22 [ ( 1, range last ) ] 6

        SaveContact contact ->
            set CriticalUnblockLow
                [ "contact", jid ]
                3
                (( 1, Encode.string contact.name )
                    :: (contact.firstName |> Maybe.map (\f -> [ ( 2, Encode.string f ) ]) |> Maybe.withDefault [])
                    ++ [ ( 4, Encode.bool True ) ]
                )
                2


{-| `SyncActionMessageRange`: the newest message's timestamp and the latest
messages.
-}
range : List LastMessage -> Encode.Encoder
range last =
    Encode.message
        (List.filterMap identity
            [ List.reverse last |> List.head |> Maybe.map (\newest -> ( 1, Encode.int64 (int64 newest.timestamp) ))
            , if List.isEmpty last then
                Nothing

              else
                Just
                    ( 3
                    , Encode.list
                        (\m ->
                            Encode.message
                                [ ( 1
                                  , Encode.message
                                        ([ ( 1, Encode.string m.key.jid ), ( 2, Encode.bool m.key.fromMe ), ( 3, Encode.string m.key.id ) ]
                                            ++ (m.key.participant |> Maybe.map (\p -> [ ( 4, Encode.string p ) ]) |> Maybe.withDefault [])
                                        )
                                  )
                                , ( 2, Encode.int64 (int64 m.timestamp) )
                                ]
                        )
                        last
                    )
            ]
        )



-- HELPERS


combine : List (Result e a) -> Result e (List a)
combine =
    List.foldr (Result.map2 (::)) (Ok [])


all : List (Maybe a) -> Maybe (List a)
all =
    List.foldr (Maybe.map2 (::)) (Just [])


orElse : Maybe a -> Maybe a -> Maybe a
orElse fallback first =
    case first of
        Just _ ->
            first

        Nothing ->
            fallback


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s


data : BinaryNode.Node -> Maybe Bytes.Bytes
data node =
    case node.content of
        BinaryNode.Data b ->
            Just b

        _ ->
            Nothing


toInt : Int64.Int64 -> Int
toInt n =
    let
        ( high, low ) =
            Int64.toInts n
    in
    high
        * 4294967296
        + (if low < 0 then
            low + 4294967296

           else
            low
          )


int64 : Int -> Int64.Int64
int64 n =
    let
        high =
            floor (toFloat n / 4294967296)
    in
    Int64.fromInts high (n - high * 4294967296)


u64be : Int -> Bytes.Bytes
u64be n =
    let
        high =
            floor (toFloat n / 4294967296)
    in
    Bytes.Encode.encode
        (Bytes.Encode.sequence
            [ Bytes.Encode.unsignedInt32 Bytes.BE high
            , Bytes.Encode.unsignedInt32 Bytes.BE (n - high * 4294967296)
            ]
        )


same : Bytes.Bytes -> Bytes.Bytes -> Bool
same a b =
    Base64.fromBytes a == Base64.fromBytes b


utf8 : String -> Bytes.Bytes
utf8 s =
    Bytes.Encode.encode (Bytes.Encode.string s)


text : Bytes.Bytes -> Maybe String
text b =
    Bytes.Decode.decode (Bytes.Decode.string (Bytes.width b)) b


bytes : List Int -> Bytes.Bytes
bytes list =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 list))


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


none : Bytes.Bytes
none =
    concat []


slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length b =
    Bytes.Decode.decode (Bytes.Decode.bytes offset |> Bytes.Decode.andThen (\_ -> Bytes.Decode.bytes length)) b
        |> Maybe.withDefault none


drop : Int -> Bytes.Bytes -> Bytes.Bytes
drop n b =
    slice n (Bytes.width b - n) b
