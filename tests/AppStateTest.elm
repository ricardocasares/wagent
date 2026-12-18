module AppStateTest exposing (suite)

{-| robotina's `AppState.test.ts` and `proto/appState.test.ts`, with their
vectors (`fixtures/appState.ts`: key expansion, LT-hash and MACs from the
`whatsapp-rust-bridge` Baileys uses, protobufs from protobufjs).
-}

import Base64
import Bytes
import Bytes.Encode
import Dict
import Expect
import Hex
import Protobuf.Decode
import Protobuf.Encode
import Test
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.LtHash as LtHash
import WhatsApp.Message as Message


{-| `n` bytes counting up from `start`.
-}
run : Int -> Int -> Bytes.Bytes
run n start =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map (\i -> Bytes.Encode.unsignedInt8 (modBy 256 (start + i))) (List.range 0 (n - 1))))


keyData : Bytes.Bytes
keyData =
    Hex.toBytes "303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f"


keys : AppState.Keys
keys =
    AppState.expand keyData


keyId : Bytes.Bytes
keyId =
    Hex.toBytes "010203"


keyring : Dict.Dict String AppState.Keys
keyring =
    Dict.singleton "AQID" keys


bob : String
bob =
    "5511999998888@s.whatsapp.net"


bobLid : String
bobLid =
    "98765432109876@lid"


archive : String -> Bool -> AppState.Input
archive jid archived =
    AppState.patchFor jid (AppState.ArchiveChat { archived = archived, last = [] }) 1700000000000


type alias Encoded =
    { patch : AppState.Patch, state : AppState.State, mutation : AppState.Mutation }


{-| Encodes with a deterministic IV per patch.
-}
encode : Int -> AppState.Input -> AppState.State -> Encoded
encode n input state =
    case AppState.encodePatch input { id = keyId, keys = keys } state (run 16 (0x80 + n)) of
        Just encoded ->
            encoded

        Nothing ->
            Debug.todo "encodePatch"


resolved : AppState.Patch -> ( AppState.Patch, List ( AppState.Operation, AppState.Record ) )
resolved patch =
    ( patch, patch.mutations )


decodePatches : List AppState.Patch -> AppState.State -> Int -> Result AppState.Error AppState.Decoded
decodePatches list state since =
    AppState.decodePatches AppState.RegularLow (List.map resolved list) state keyring since


{-| A state as comparable data.
-}
summary : AppState.State -> ( Int, String, List ( String, String ) )
summary state =
    ( state.version, Hex.fromBytes (LtHash.toBytes state.hash), Dict.toList state.values |> List.map (Tuple.mapSecond Hex.fromBytes) )


indexes : AppState.Decoded -> List ( AppState.Operation, String )
indexes decoded =
    List.map (\m -> ( m.operation, List.drop 1 m.index |> List.head |> Maybe.withDefault "" )) decoded.mutations


isMac : Result AppState.Error a -> Bool
isMac result =
    case result of
        Err (AppState.Mac _) ->
            True

        _ ->
            False


{-| A snapshot of the live records after some patches, as a server builds it.
-}
snapshotAfter : List Encoded -> AppState.Snapshot
snapshotAfter encoded =
    let
        live =
            List.foldl
                (\e acc ->
                    List.foldl
                        (\( operation, record ) d ->
                            case operation of
                                AppState.Set ->
                                    Dict.insert (Hex.fromBytes record.index) record d

                                AppState.Remove ->
                                    Dict.remove (Hex.fromBytes record.index) d
                        )
                        acc
                        e.patch.mutations
                )
                Dict.empty
                encoded

        last =
            List.reverse encoded |> List.head |> Maybe.map .state |> Maybe.withDefault AppState.empty
    in
    { version = last.version, records = Dict.values live, mac = AppState.snapshotMac last.hash last.version AppState.RegularLow keys.snapshot, keyId = keyId }


{-| `SyncActionData` with a value made of `fields` (after the timestamp).
-}
plaintext : List String -> List ( Int, Protobuf.Encode.Encoder ) -> Bytes.Bytes
plaintext index fields =
    Protobuf.Encode.encode
        (Protobuf.Encode.message
            [ ( 1, Protobuf.Encode.string ("[" ++ String.join "," (List.map (\s -> "\"" ++ s ++ "\"") index) ++ "]") )
            , ( 2, Protobuf.Encode.message fields )
            ]
        )


actionOf : List String -> List ( Int, Protobuf.Encode.Encoder ) -> Maybe AppState.Action
actionOf index fields =
    AppState.mutation AppState.Set (plaintext index fields) |> Maybe.map .action


bool : Int -> Bool -> ( Int, Protobuf.Encode.Encoder )
bool n value =
    ( n, Protobuf.Encode.message [ ( 1, Protobuf.Encode.bool value ) ] )


string : Int -> String -> ( Int, Protobuf.Encode.Encoder )
string n value =
    ( n, Protobuf.Encode.message [ ( 1, Protobuf.Encode.string value ) ] )


lastMessages : List AppState.LastMessage
lastMessages =
    [ { key = { jid = bob, fromMe = False, id = "M1", participant = Nothing }, timestamp = 1700000000 }
    , { key = { jid = bob, fromMe = True, id = "M2", participant = Nothing }, timestamp = 1700000010 }
    ]


syncdPatch : String
syncdPatch =
    "0a02080812730800126f0a220a20606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f12420a40707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeaf1a050a0301020312630801125f0a220a20808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f12320a30909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebf1a050a030102032220505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f2a205152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f7032050a030102034002"


syncdPatchExternal : String
syncdPatchExternal =
    "0a0208091a8e010a201112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f3012232f762f7436322e312d32342f6170702d73746174653f6363623d31312d34266f683d7820d2092a2012131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f30313220131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132222052535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f70712a20535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f70717232050a03010203"


syncdMutations : String
syncdMutations =
    "0a630801125f0a220a20808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f12320a30909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebf1a050a03010203"


{-| The `ExternalBlobReference` inside `syncdPatchExternal`.
-}
blobReference : Bytes.Bytes
blobReference =
    Protobuf.Decode.decode (Protobuf.Decode.message Nothing [ Protobuf.Decode.optional 3 (Protobuf.Decode.map Just Protobuf.Decode.bytes) always ]) (Hex.toBytes syncdPatchExternal)
        |> Maybe.andThen identity
        |> Maybe.withDefault (run 0 0)


node : String -> List ( String, String ) -> BinaryNode.Content -> BinaryNode.Node
node tag attrs content =
    { tag = tag, attrs = attrs, content = content }


suite : Test.Test
suite =
    Test.describe "WhatsApp.AppState"
        [ keysAndMacs
        , patches
        , snapshots
        , stanzas
        , blobs
        , keyMessages
        , actions
        , modifications
        ]


keysAndMacs : Test.Test
keysAndMacs =
    Test.describe "keys and macs"
        [ Test.test "expands a key like WhatsApp Web" <|
            \() ->
                List.map Hex.fromBytes [ keys.index, keys.value, keys.mac, keys.snapshot, keys.patch ]
                    |> Expect.equal
                        [ "008f723c49ffe2a58135750f2e3183edcaef6b407172ce92fbdd3dbca25f1053"
                        , "fbe8180ceea34170562de43972dc4be02ef3a28eb9c5150172709c1f0650a9d4"
                        , "308c184e15bcadf52d27ee0c814e6abb01e434f1b2136090f99b4dee8e60edd0"
                        , "52d4ec5f2fbecdcffda19d6684a335e67187d1db47106dab73978f371b99961f"
                        , "294a31b77613bb7cdb1233b0e4d991c484c05756c65c3cfc0871442223ba65df"
                        ]
        , Test.test "computes the value mac for both operations" <|
            \() ->
                [ AppState.valueMac AppState.Set (run 40 0x10) keyId keys.mac, AppState.valueMac AppState.Remove (run 40 0x10) keyId keys.mac ]
                    |> List.map Hex.fromBytes
                    |> Expect.equal
                        [ "ddfd03cbc9fa666fb606a3863635ab67b5facd8196ff8f6efdd3af88cc5d1c3e"
                        , "aafbd661750d05fa6dffe6cbf40b7c7f50de2528f8d05394929e6b5f81e10e76"
                        ]
        , Test.test "computes the index mac" <|
            \() ->
                AppState.indexMac (Bytes.Encode.encode (Bytes.Encode.string ("[\"archive\",\"" ++ bob ++ "\"]"))) keys.index
                    |> Hex.fromBytes
                    |> Expect.equal "51a7b28f999a8018da27af625b67210d1e8265548c1187a09dda23b46a81edc4"
        , Test.test "computes the snapshot and patch macs" <|
            \() ->
                [ LtHash.fromBytes (Hex.toBytes "a1e0fda3a227dc9fb901bb00002070b2c1a1507786e3126daff4231a8a873f6a3fe0d9fbb36fda56a49b8a8323f3214b8d44c48c7a3ccff34e97f645ce6e10281b07bcfc0f4804e73d99cebc6c5d74c9b840a63f7f97952877bdeca19b5299dc2ed4d181754dc13d2b5ec6245e4cfd80563e8fe166fcbe9971f31155b55a0d44")
                    |> Maybe.map (\h -> Hex.fromBytes (AppState.snapshotMac h 7 AppState.RegularHigh keys.snapshot))
                , Just (Hex.fromBytes (AppState.patchMac (run 32 0x50) [ run 32 0x60, run 32 0x70 ] 8 AppState.RegularLow keys.patch))
                ]
                    |> Expect.equal
                        [ Just "5e9457a7b891ba6e7b7c718815395b1a2ca24982bfb2e6aa812a3622b18969ef"
                        , Just "d5d72969c31d7f429e8d73821702800c5fe270a9837e4d6769298a4e1310c2d1"
                        ]
        , Test.test "encrypts a value with the iv in front and decrypts it back" <|
            \() ->
                AppState.encryptValue keys.value (run 16 0x80) (run 5 0x41)
                    |> Maybe.map (\c -> ( Hex.fromBytes c |> String.left 32, AppState.decryptValue keys.value c |> Maybe.map Hex.fromBytes ))
                    |> Expect.equal (Just ( Hex.fromBytes (run 16 0x80), Just (Hex.fromBytes (run 5 0x41)) ))
        ]


patches : Test.Test
patches =
    Test.describe "patches"
        [ Test.test "encodes a patch that decodes to the same mutation and state" <|
            \() ->
                let
                    encoded =
                        encode 1 (archive bob True) AppState.empty
                in
                AppState.patchToBytes encoded.patch
                    |> AppState.patchFromBytes
                    |> Result.fromMaybe (AppState.Malformed "does not decode")
                    |> Result.andThen (\patch -> decodePatches [ patch ] AppState.empty 0)
                    |> Result.map (\d -> ( summary d.state, d.skipped, List.map (\m -> ( m.index, m.action, m.version )) d.mutations ))
                    |> Expect.equal (Ok ( summary encoded.state, 0, [ ( [ "archive", bob ], AppState.Archive { jid = bob, archived = True }, Just 3 ) ] ))
        , Test.test "replaces a record, removes one, and reports the last mutation per index" <|
            \() ->
                let
                    first =
                        encode 1 (archive bob True) AppState.empty

                    second =
                        encode 2 (archive bob False) first.state

                    other =
                        encode 3 (archive bobLid True) second.state

                    archiveRemoval =
                        archive bob False

                    removed =
                        encode 4 { archiveRemoval | operation = AppState.Remove } other.state
                in
                decodePatches (List.map .patch [ first, second, other, removed ]) AppState.empty 0
                    |> Result.map (\d -> ( summary d.state, Dict.size d.state.values, indexes d ))
                    |> Expect.equal (Ok ( summary removed.state, 1, [ ( AppState.Remove, bob ), ( AppState.Set, bobLid ) ] ))
        , Test.test "continues from a stored state and only reports newer versions" <|
            \() ->
                let
                    first =
                        encode 1 (archive bob True) AppState.empty

                    second =
                        encode 2 (archive bobLid True) first.state
                in
                [ decodePatches [ second.patch ] first.state 1, decodePatches [ second.patch ] first.state 2 ]
                    |> List.map (Result.map (\d -> ( summary d.state, indexes d )))
                    |> Expect.equal [ Ok ( summary second.state, [ ( AppState.Set, bobLid ) ] ), Ok ( summary second.state, [] ) ]
        , Test.test "numbers patches without a version after the previous one" <|
            \() ->
                let
                    patch =
                        (encode 1 (archive bob True) AppState.empty).patch
                in
                decodePatches [ { patch | version = Nothing } ] AppState.empty 0
                    |> Result.map (.state >> .version)
                    |> Expect.equal (Ok 1)
        , Test.test "fails with MissingKey, naming the key, when a patch uses an unknown key" <|
            \() ->
                AppState.decodePatches AppState.RegularLow [ resolved (encode 1 (archive bob True) AppState.empty).patch ] AppState.empty Dict.empty 0
                    |> Result.map (always ())
                    |> Expect.equal (Err (AppState.MissingKey "AQID"))
        , Test.test "fails with Mac when the patch mac does not match" <|
            \() ->
                let
                    patch =
                        (encode 1 (archive bob True) AppState.empty).patch
                in
                decodePatches [ { patch | patchMac = run 32 0 } ] AppState.empty 0
                    |> isMac
                    |> Expect.equal True
        , Test.test "fails with Mac when the local state diverged from the server" <|
            \() ->
                let
                    first =
                        encode 1 (archive bob True) AppState.empty

                    second =
                        encode 2 (archive bobLid True) first.state
                in
                decodePatches [ second.patch ] AppState.empty 0
                    |> Result.map (always ())
                    |> Expect.equal (Err (AppState.Mac "the regular_low state after version 2 does not match the server's"))
        , Test.test "skips a record whose value does not verify but keeps the hash right" <|
            \() ->
                let
                    first =
                        encode 1 (archive bob True) AppState.empty

                    patch =
                        first.patch

                    corrupt ( operation, record ) =
                        -- a different ciphertext byte, the same value mac
                        ( operation, { record | value = Bytes.Encode.encode (Bytes.Encode.sequence [ Bytes.Encode.bytes (run 20 0), Bytes.Encode.bytes (dropBytes 20 record.value) ]) } )
                in
                decodePatches [ { patch | mutations = List.map corrupt patch.mutations } ] AppState.empty 0
                    |> Result.map (\d -> ( summary d.state, d.skipped, d.mutations |> List.length ))
                    |> Expect.equal (Ok ( summary first.state, 1, 0 ))
        , Test.test "decodes robotina's patches and external mutations" <|
            \() ->
                [ AppState.patchFromBytes (Hex.toBytes syncdPatch) |> Maybe.map (\p -> ( p.version, List.map Tuple.first p.mutations, Maybe.map .directPath p.external ))
                , AppState.patchFromBytes (Hex.toBytes syncdPatchExternal) |> Maybe.map (\p -> ( p.version, List.map Tuple.first p.mutations, Maybe.map .directPath p.external ))
                , AppState.mutationsFromBytes (Hex.toBytes syncdMutations) |> Maybe.map (\ms -> ( Nothing, List.map Tuple.first ms, Nothing ))
                , AppState.mutationsFromBytes (run 5 0xFF) |> Maybe.map (\ms -> ( Nothing, List.map Tuple.first ms, Nothing ))
                ]
                    |> Expect.equal
                        [ Just ( Just 8, [ AppState.Set, AppState.Remove ], Nothing )
                        , Just ( Just 9, [], Just "/v/t62.1-24/app-state?ccb=11-4&oh=x" )
                        , Just ( Nothing, [ AppState.Remove ], Nothing )
                        , Nothing
                        ]
        ]


snapshots : Test.Test
snapshots =
    let
        first =
            encode 1 (archive bob True) AppState.empty

        second =
            encode 2 (archive bobLid True) first.state

        removal =
            archive bob True

        third =
            encode 3 { removal | operation = AppState.Remove } second.state
    in
    Test.describe "snapshots"
        [ Test.test "decodes a snapshot into the state the patches lead to, and patches continue from it" <|
            \() ->
                AppState.decodeSnapshot AppState.RegularLow (snapshotAfter [ first, second, third ]) keyring 0
                    |> Result.andThen
                        (\d ->
                            decodePatches [ (encode 4 (archive bob False) d.state).patch ] d.state 0
                                |> Result.map (\after -> ( summary d.state, indexes d, after.state.version ))
                        )
                    |> Expect.equal (Ok ( summary third.state, [ ( AppState.Set, bobLid ) ], 4 ))
        , Test.test "keeps quiet about a snapshot no newer than the stored version" <|
            \() ->
                AppState.decodeSnapshot AppState.RegularLow (snapshotAfter [ first, second ]) keyring 2
                    |> Result.map (\d -> ( d.state.version, indexes d ))
                    |> Expect.equal (Ok ( 2, [] ))
        , Test.test "fails with Mac on a tampered snapshot and MissingKey without the key" <|
            \() ->
                let
                    snapshot =
                        snapshotAfter [ first, second ]
                in
                ( isMac (AppState.decodeSnapshot AppState.RegularLow { snapshot | mac = run 32 0 } keyring 0)
                , AppState.decodeSnapshot AppState.RegularLow snapshot Dict.empty 0 |> Result.map (always ())
                )
                    |> Expect.equal ( True, Err (AppState.MissingKey "AQID") )
        , Test.test "decodes a snapshot of thousands of records" <|
            \() ->
                let
                    snapshot =
                        snapshotAfter [ first ]
                in
                -- Setting a record again leaves the state as it was.
                AppState.decodeSnapshot AppState.RegularLow { snapshot | records = List.concat (List.repeat 20000 snapshot.records) } keyring 1
                    |> Result.map (.state >> summary)
                    |> Expect.equal (Ok (summary first.state))
        , Test.test "decodes robotina's snapshot blob" <|
            \() ->
                AppState.snapshotFromBytes (Hex.toBytes "0a020805126f0a220a20606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f12420a40707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeaf1a050a030102031a205455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f7071727322050a03010203")
                    |> Maybe.map (\s -> ( s.version, List.length s.records, Hex.fromBytes s.keyId ))
                    |> Expect.equal (Just ( 5, 1, "010203" ))
        ]


stanzas : Test.Test
stanzas =
    Test.describe "stanzas"
        [ Test.test "builds the sync query" <|
            \() ->
                AppState.syncQuery [ { collection = AppState.RegularHigh, version = 0, snapshot = True }, { collection = AppState.Regular, version = 12, snapshot = False } ] "q1"
                    |> (\q -> ( q.attrs, BinaryNode.child "sync" q |> Maybe.map (BinaryNode.children "collection" >> List.map .attrs) ))
                    |> Expect.equal
                        ( [ ( "id", "q1" ), ( "to", "s.whatsapp.net" ), ( "type", "set" ), ( "xmlns", "w:sync:app:state" ) ]
                        , Just
                            [ [ ( "name", "regular_high" ), ( "version", "0" ), ( "return_snapshot", "true" ) ]
                            , [ ( "name", "regular" ), ( "version", "12" ), ( "return_snapshot", "false" ) ]
                            ]
                        )
        , Test.test "builds the patch query with the version before the patch" <|
            \() ->
                let
                    encoded =
                        encode 1 (archive bob True) { version = 4, hash = LtHash.empty, values = Dict.empty }

                    collectionNode =
                        AppState.patchQuery AppState.RegularLow 4 encoded.patch "q2" |> BinaryNode.child "sync" |> Maybe.andThen (BinaryNode.child "collection")
                in
                ( collectionNode |> Maybe.map .attrs
                , collectionNode
                    |> Maybe.andThen (BinaryNode.child "patch")
                    |> Maybe.andThen
                        (\p ->
                            case p.content of
                                BinaryNode.Data b ->
                                    Just (Hex.fromBytes b)

                                _ ->
                                    Nothing
                        )
                )
                    |> Expect.equal ( Just [ ( "name", "regular_low" ), ( "version", "4" ), ( "return_snapshot", "false" ) ], Just (Hex.fromBytes (AppState.patchToBytes encoded.patch)) )
        , Test.test "parses a sync reply with patches, a snapshot and an error" <|
            \() ->
                node "iq"
                    [ ( "type", "result" ) ]
                    (BinaryNode.Nodes
                        [ node "sync"
                            []
                            (BinaryNode.Nodes
                                [ node "collection" [ ( "name", "regular_low" ), ( "version", "3" ), ( "has_more_patches", "true" ) ] (BinaryNode.Nodes [ node "patches" [] (BinaryNode.Nodes [ node "patch" [] (BinaryNode.Data (Hex.toBytes syncdPatch)), node "patch" [] (BinaryNode.Data (Hex.toBytes syncdPatchExternal)) ]) ])
                                , node "collection" [ ( "name", "regular_high" ), ( "version", "0" ) ] (BinaryNode.Nodes [ node "snapshot" [] (BinaryNode.Data blobReference) ])
                                , node "collection" [ ( "name", "critical_block" ), ( "version", "0" ) ] (BinaryNode.Nodes [ node "error" [ ( "code", "404" ), ( "text", "not-found" ) ] BinaryNode.Empty ])
                                ]
                            )
                        ]
                    )
                    |> AppState.replies
                    |> Result.map
                        (List.map
                            (\r ->
                                case r.outcome of
                                    AppState.Served served ->
                                        ( AppState.name r.collection, ( List.length served.patches, served.more ), served.snapshot |> Maybe.map .directPath |> Maybe.withDefault "" )

                                    AppState.Refused { code, text } ->
                                        ( AppState.name r.collection, ( 0, False ), code ++ " " ++ text )
                            )
                        )
                    |> Expect.equal
                        (Ok
                            [ ( "regular_low", ( 2, True ), "" )
                            , ( "regular_high", ( 0, False ), "/v/t62.1-24/app-state?ccb=11-4&oh=x" )
                            , ( "critical_block", ( 0, False ), "404 not-found" )
                            ]
                        )
        , Test.test "rejects a reply without <sync> or with an unknown collection" <|
            \() ->
                [ AppState.replies (node "iq" [] BinaryNode.Empty) |> Result.map (always ())
                , AppState.replies (node "iq" [] (BinaryNode.Nodes [ node "sync" [] (BinaryNode.Nodes [ node "collection" [ ( "name", "nope" ) ] BinaryNode.Empty ]) ])) |> Result.map (always ())
                ]
                    |> Expect.equal [ Err (AppState.Malformed "the sync reply has no <sync>"), Err (AppState.Malformed "unknown collection nope") ]
        , Test.test "reads the collections of a server_sync notification" <|
            \() ->
                node "notification" [ ( "type", "server_sync" ) ] (BinaryNode.Nodes [ node "collection" [ ( "name", "regular" ), ( "version", "9" ) ] BinaryNode.Empty, node "collection" [ ( "name", "bogus" ) ] BinaryNode.Empty ])
                    |> AppState.serverSync
                    |> Expect.equal [ AppState.Regular ]
        ]


{-| The seam for the media CDN: what a reply needs downloaded, and the reply
once the blobs are supplied.
-}
blobs : Test.Test
blobs =
    let
        first =
            encode 1 (archive bob True) AppState.empty

        blob =
            { mediaKey = run 32 0x11, directPath = "/v/app-state/1", size = Nothing, sha256 = Nothing, encSha256 = Nothing }

        external =
            first.patch

        served =
            { snapshot = Nothing, patches = [ { external | mutations = [], external = Just blob } ] }

        downloaded =
            Protobuf.Encode.encode
                (Protobuf.Encode.message
                    [ ( 1
                      , Protobuf.Encode.list
                            (\( _, record ) ->
                                Protobuf.Encode.message
                                    [ ( 1, Protobuf.Encode.int32 0 )
                                    , ( 2, Protobuf.Encode.message [ ( 1, Protobuf.Encode.message [ ( 1, Protobuf.Encode.bytes record.index ) ] ), ( 2, Protobuf.Encode.message [ ( 1, Protobuf.Encode.bytes record.value ) ] ), ( 3, Protobuf.Encode.message [ ( 1, Protobuf.Encode.bytes record.keyId ) ] ) ] )
                                    ]
                            )
                            first.patch.mutations
                      )
                    ]
                )
    in
    Test.describe "external blobs"
        [ Test.test "a patch whose mutations are on the CDN needs its blob" <|
            \() ->
                AppState.resolve Dict.empty served
                    |> Result.map (always ())
                    |> Expect.equal (Err (AppState.MissingBlobs [ blob ]))
        , Test.test "with the blob downloaded, the patch applies" <|
            \() ->
                AppState.resolve (Dict.singleton blob.directPath downloaded) served
                    |> Result.andThen (AppState.apply AppState.RegularLow keyring 0 AppState.empty)
                    |> Result.map (\d -> ( summary d.state, indexes d ))
                    |> Expect.equal (Ok ( summary first.state, [ ( AppState.Set, bob ) ] ))
        , Test.test "a snapshot on the CDN is decoded once downloaded" <|
            \() ->
                AppState.resolve (Dict.singleton blob.directPath (run 3 0xFF)) { snapshot = Just blob, patches = [] }
                    |> Result.map (always ())
                    |> Expect.equal (Err (AppState.Malformed "a snapshot does not decode"))
        ]


keyMessages : Test.Test
keyMessages =
    Test.describe "key messages"
        [ Test.test "reads robotina's key share" <|
            \() ->
                Message.decode (Hex.toBytes "624310063a3f0a3d0a050a0301020312340a20303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f1209080710011a030001031880d095ffbc31")
                    |> Maybe.andThen .keyShare
                    |> Maybe.map (List.map (\k -> ( Base64.fromBytes k.id, Hex.fromBytes k.data )))
                    |> Expect.equal (Just [ ( "AQID", Hex.fromBytes keyData ) ])
        , Test.test "other messages share no keys" <|
            \() ->
                [ Message.decode (Hex.toBytes "62121007420e0a050a030102030a050a03040506") |> Maybe.map .keyShare
                , Base64.toBytes "CgpoZWxsbyDwn5GL" |> Maybe.andThen Message.decode |> Maybe.map .keyShare
                ]
                    |> Expect.equal [ Just Nothing, Just Nothing ]
        , Test.test "builds robotina's key request" <|
            \() ->
                AppState.keyRequest [ keyId, Hex.toBytes "040506" ]
                    |> Hex.fromBytes
                    |> Expect.equal "62121007420e0a050a030102030a050a03040506"
        ]


actions : Test.Test
actions =
    Test.describe "actions"
        [ Test.test "decodes robotina's archive, mute and contact records" <|
            \() ->
                [ "0a2a5b2261726368697665222c223535313139393939393838383840732e77686174736170702e6e6574225d124308fbd095ffbc318a0139080112350880e2cfaa061a2d0a250a1c3535313139393939393838383840732e77686174736170702e6e657410001a034142431080e2cfaa061a002003"
                , "0a275b226d757465222c223535313139393939393838383840732e77686174736170702e6e6574225d121208e8d795ffbc3122090801108088afa8bd311a002003"
                , "0a2a5b22636f6e74616374222c223535313139393939393838383840732e77686174736170702e6e6574225d122f08d0df95ffbc311a260a0b426f62204578616d706c651203426f621a123938373635343332313039383736406c69642003"
                ]
                    |> List.map (Hex.toBytes >> AppState.mutation AppState.Set >> Maybe.map (\m -> ( m.action, m.timestamp, m.version )))
                    |> Expect.equal
                        [ Just ( AppState.Archive { jid = bob, archived = True }, 1700000000123, Just 3 )
                        , Just ( AppState.Mute { jid = bob, muted = True, until = Just 1700086400000 }, 1700000001000, Just 3 )
                        , Just ( AppState.Contact { jid = bob, name = Just "Bob Example", firstName = Just "Bob", username = Nothing, lid = Just bobLid, pn = Just bob }, 1700000002000, Just 3 )
                        ]
        , Test.test "interprets chat actions" <|
            \() ->
                [ actionOf [ "pin_v1", bob ] [ bool 5 True ]
                , actionOf [ "mute", bob ] [ bool 4 False ]
                , actionOf [ "markChatAsRead", bob ] [ bool 20 True ]
                , actionOf [ "star", bob, "MSG1", "1", "0" ] [ bool 2 True ]
                , actionOf [ "deleteMessageForMe", "g@g.us", "MSG2", "0", bob ] [ bool 18 False ]
                , actionOf [ "clearChat", bob, "1", "0" ] [ ( 21, Protobuf.Encode.message [] ) ]
                , actionOf [ "deleteChat", bob, "1" ] [ ( 22, Protobuf.Encode.message [] ) ]
                , actionOf [ "lock_chat", bob ] [ bool 50 True ]
                ]
                    |> Expect.equal
                        (List.map Just
                            [ AppState.Pin { jid = bob, pinned = True }
                            , AppState.Mute { jid = bob, muted = False, until = Nothing }
                            , AppState.MarkRead { jid = bob, read = True }
                            , AppState.Star { key = { jid = bob, fromMe = True, id = "MSG1", participant = Nothing }, starred = True }
                            , AppState.DeleteMessage { jid = "g@g.us", fromMe = False, id = "MSG2", participant = Just bob }
                            , AppState.ClearChat bob
                            , AppState.DeleteChat bob
                            , AppState.Lock { jid = bob, locked = True }
                            ]
                        )
        , Test.test "interprets contacts, names and mappings" <|
            \() ->
                [ actionOf [ "contact", bobLid ] [ string 61 "Bob" ]
                , actionOf [ "pn_for_lid_chat", bobLid ] [ string 37 bob ]
                , actionOf [ "setting_pushName" ] [ string 7 "Rick" ]
                ]
                    |> Expect.equal
                        (List.map Just
                            [ AppState.Contact { jid = bobLid, name = Just "Bob", firstName = Nothing, username = Nothing, lid = Just bobLid, pn = Nothing }
                            , AppState.LidMapping { lid = bobLid, pn = bob }
                            , AppState.PushName "Rick"
                            ]
                        )
        , Test.test "interprets settings and labels, and reports the rest as unknown" <|
            \() ->
                [ actionOf [ "setting_locale" ] [ string 16 "en" ]
                , actionOf [ "setting_timeFormat" ] [ bool 30 True ]
                , actionOf [ "setting_unarchiveChats" ] [ bool 23 False ]
                , actionOf [ "label_edit", "3" ] [ ( 14, Protobuf.Encode.message [ ( 1, Protobuf.Encode.string "Work" ), ( 2, Protobuf.Encode.int32 2 ) ] ) ]
                , actionOf [ "label_message", "3", bob, "MSG1" ] [ bool 15 True ]
                , actionOf [ "something_else", "x" ] [ ( 1, Protobuf.Encode.int32 1 ) ]
                , actionOf [ "star" ] [ bool 2 True ]
                ]
                    |> Expect.equal
                        (List.map Just
                            [ AppState.Setting (AppState.Locale "en")
                            , AppState.Setting (AppState.TimeFormat24h True)
                            , AppState.Setting (AppState.UnarchiveChats False)
                            , AppState.Label { id = "3", name = Just "Work", color = Just 2, deleted = False }
                            , AppState.LabelAssociation { label = "3", jid = bob, message = Just "MSG1", labeled = True }
                            , AppState.Unknown
                            , AppState.Unknown
                            ]
                        )
        ]


modifications : Test.Test
modifications =
    let
        at =
            1700000020000

        all =
            [ AppState.PinChat True
            , AppState.MuteChat { muted = True, until = Just (at + 1000) }
            , AppState.MuteChat { muted = False, until = Nothing }
            , AppState.MarkChatRead { read = False, last = [] }
            , AppState.StarMessage { key = { jid = bob, fromMe = True, id = "M2", participant = Nothing }, starred = True }
            , AppState.DeleteMessageForMe { key = { jid = bob, fromMe = False, id = "M1", participant = Just bob }, timestamp = 1700000000 }
            , AppState.ClearChatMessages lastMessages
            , AppState.DeleteWholeChat lastMessages
            , AppState.SaveContact { name = "Bob Example", firstName = Just "Bob" }
            ]
                |> List.map (\m -> AppState.patchFor bob m at)
    in
    Test.describe "modifications"
        [ Test.test "builds the archive record byte for byte like protobufjs" <|
            \() ->
                let
                    input =
                        AppState.patchFor bob (AppState.ArchiveChat { archived = True, last = [ { key = { jid = bob, fromMe = False, id = "ABC", participant = Nothing }, timestamp = 1700000000 } ] }) 1700000000123

                    encoded =
                        encode 1 input AppState.empty
                in
                ( AppState.name input.collection, input.index, input.version )
                    |> Expect.all
                        [ Expect.equal ( "regular_low", [ "archive", bob ], 3 )
                        , \_ ->
                            -- the plaintext the patch encrypted
                            encoded.patch.mutations
                                |> List.head
                                |> Maybe.andThen (\( _, r ) -> AppState.decryptValue keys.value (Bytes.Encode.encode (Bytes.Encode.bytes (takeBytes (Bytes.width r.value - 32) r.value))))
                                |> Maybe.map Hex.fromBytes
                                |> Expect.equal (Just "0a2a5b2261726368697665222c223535313139393939393838383840732e77686174736170702e6e6574225d124308fbd095ffbc318a0139080112350880e2cfaa061a2d0a250a1c3535313139393939393838383840732e77686174736170702e6e657410001a034142431080e2cfaa061a002003")
                        ]
        , Test.test "builds the other records" <|
            \() ->
                all
                    |> List.map (\input -> ( AppState.name input.collection, input.index, input.version ))
                    |> Expect.equal
                        [ ( "regular_low", [ "pin_v1", bob ], 5 )
                        , ( "regular_high", [ "mute", bob ], 2 )
                        , ( "regular_high", [ "mute", bob ], 2 )
                        , ( "regular_low", [ "markChatAsRead", bob ], 3 )
                        , ( "regular_low", [ "star", bob, "M2", "1", "0" ], 2 )
                        , ( "regular_high", [ "deleteMessageForMe", bob, "M1", "0", bob ], 3 )
                        , ( "regular_high", [ "clearChat", bob, "1", "0" ], 6 )
                        , ( "regular_high", [ "deleteChat", bob, "1" ], 6 )
                        , ( "critical_unblock_low", [ "contact", bob ], 2 )
                        ]
        , Test.test "every record round-trips through its own action" <|
            \() ->
                all
                    |> List.map (\input -> AppState.decodePatches input.collection [ resolved (encode 9 input AppState.empty).patch ] AppState.empty keyring 0)
                    |> List.map (Result.map (.mutations >> List.map .action))
                    |> Expect.equal
                        (List.map (List.singleton >> Ok)
                            [ AppState.Pin { jid = bob, pinned = True }
                            , AppState.Mute { jid = bob, muted = True, until = Just (at + 1000) }
                            , AppState.Mute { jid = bob, muted = False, until = Nothing }
                            , AppState.MarkRead { jid = bob, read = False }
                            , AppState.Star { key = { jid = bob, fromMe = True, id = "M2", participant = Nothing }, starred = True }
                            , AppState.DeleteMessage { jid = bob, fromMe = False, id = "M1", participant = Just bob }
                            , AppState.ClearChat bob
                            , AppState.DeleteChat bob
                            , AppState.Contact { jid = bob, name = Just "Bob Example", firstName = Just "Bob", username = Nothing, lid = Nothing, pn = Just bob }
                            ]
                        )
        ]


takeBytes : Int -> Bytes.Bytes -> Bytes.Bytes
takeBytes n b =
    Hex.toBytes (String.left (2 * n) (Hex.fromBytes b))


dropBytes : Int -> Bytes.Bytes -> Bytes.Bytes
dropBytes n b =
    Hex.toBytes (String.dropLeft (2 * n) (Hex.fromBytes b))
