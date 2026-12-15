module SyncTest exposing (suite)

{-| The client's side of app-state sync: applying replies, retrying,
waiting for keys, and what it stores.
-}

import Bytes
import Bytes.Encode
import Dict
import Expect
import Test
import WhatsApp.AppState as AppState
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Chat as Chat
import WhatsApp.Sync as Sync


ana : String
ana =
    "4915550001@s.whatsapp.net"


key : { id : Bytes.Bytes, data : Bytes.Bytes }
key =
    { id = bytes [ 1, 2, 3 ], data = bytes (List.range 0x30 0x4F) }


bytes : List Int -> Bytes.Bytes
bytes list =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 list))


withKey : Sync.Sync
withKey =
    Sync.share [ key ] Sync.empty |> Tuple.first


{-| The patches for some changes to Ana's chat, one after the other.
-}
patches : List ( AppState.Operation, AppState.Modification ) -> List AppState.Patch
patches changes =
    changes
        |> List.foldl
            (\( operation, modification ) ( state, acc ) ->
                let
                    input =
                        AppState.patchFor ana modification 1700000000000
                in
                case AppState.encodePatch { input | operation = operation } { id = key.id, keys = AppState.expand key.data } state (bytes (List.repeat 16 (List.length acc))) of
                    Just encoded ->
                        ( encoded.state, acc ++ [ encoded.patch ] )

                    Nothing ->
                        ( state, acc )
            )
            ( AppState.empty, [] )
        |> Tuple.second


reply : AppState.Collection -> Bool -> List AppState.Patch -> BinaryNode.Node
reply collection more list =
    { tag = "iq"
    , attrs = [ ( "type", "result" ) ]
    , content =
        BinaryNode.Nodes
            [ { tag = "sync"
              , attrs = []
              , content =
                    BinaryNode.Nodes
                        [ { tag = "collection"
                          , attrs =
                                [ ( "name", AppState.name collection )
                                , ( "has_more_patches"
                                  , if more then
                                        "true"

                                    else
                                        "false"
                                  )
                                ]
                          , content = BinaryNode.Nodes [ { tag = "patches", attrs = [], content = BinaryNode.Nodes (List.map (\p -> { tag = "patch", attrs = [], content = BinaryNode.Data (AppState.patchToBytes p) }) list) } ]
                          }
                        ]
              }
            ]
    }


receive : AppState.Collection -> Bool -> List AppState.Patch -> Sync.Sync -> Sync.Outcome
receive collection more list sync =
    Sync.receive (Sync.start [ collection ] sync) Dict.empty (reply collection more list) Chat.empty sync


{-| What the saves leave in an empty database.
-}
stored : List ( String, Maybe String ) -> Dict.Dict String String
stored =
    List.foldl
        (\( k, v ) db ->
            case v of
                Just value ->
                    Dict.insert k value db

                Nothing ->
                    Dict.remove k db
        )
        Dict.empty


suite : Test.Test
suite =
    Test.describe "WhatsApp.Sync"
        [ Test.test "chat settings, contacts and versions survive storage" <|
            \() ->
                let
                    chat =
                        receive AppState.RegularLow False (patches [ ( AppState.Set, AppState.PinChat True ), ( AppState.Set, AppState.ArchiveChat { archived = True, last = [] } ), ( AppState.Set, AppState.MarkChatRead { read = False, last = [] } ) ]) withKey

                    contact =
                        receive AppState.CriticalUnblockLow False (patches [ ( AppState.Set, AppState.SaveContact { name = "Ana López", firstName = Just "Ana" } ) ]) chat.sync

                    loaded =
                        Sync.load (stored (Tuple.second (Sync.share [ key ] Sync.empty) ++ chat.saves ++ contact.saves))
                in
                ( Sync.settings ana loaded, Sync.contact ana loaded, Dict.map (\_ s -> s.version) loaded.states )
                    |> Expect.equal
                        ( { pinned = Just 1700000000000, archived = True, muted = Sync.Unmuted, unread = True, locked = False }
                        , Just "Ana López"
                        , Dict.fromList [ ( "critical_unblock_low", 1 ), ( "regular_low", 3 ) ]
                        )
        , Test.test "the phone numbers of LIDs survive storage, and a number is its own" <|
            \() ->
                let
                    ( _, saves ) =
                        Sync.learn [ ( "111@lid", ana ) ] Sync.empty

                    loaded =
                        Sync.load (stored saves)
                in
                ( List.map (\jid -> Sync.number jid loaded) [ "111:3@lid", ana, "222@lid" ], Sync.learn [ ( "111@lid", ana ) ] loaded |> Tuple.second )
                    |> Expect.equal ( [ Just ana, Just ana, Nothing ], [] )
        , Test.test "somebody is called the same by their LID and their number: as saved, else as they call themselves" <|
            \() ->
                let
                    ( met, saves ) =
                        Sync.named [ ( "111:3@lid", "R2D2" ), ( "222@lid", "C3PO" ), ( "333@lid", "" ) ] Sync.empty

                    known =
                        Sync.learn [ ( "111@lid", ana ) ] met |> Tuple.first

                    contacts =
                        (receive AppState.CriticalUnblockLow False (patches [ ( AppState.Set, AppState.SaveContact { name = "Ana López", firstName = Nothing } ) ]) withKey).sync.contacts

                    called sync =
                        List.map (\jid -> Sync.called jid sync) [ "111:3@lid", ana, "222@lid", "333@lid" ]
                in
                [ called known, called { known | contacts = contacts }, called (Sync.load (stored saves)) ]
                    |> Expect.equal
                        [ [ Just "R2D2", Just "R2D2", Just "C3PO", Nothing ]
                        , [ Just "Ana López", Just "Ana López", Just "C3PO", Nothing ]
                        , [ Just "R2D2", Nothing, Just "C3PO", Nothing ]
                        ]
        , Test.test "a removed record undoes its setting" <|
            \() ->
                let
                    outcome =
                        receive AppState.CriticalUnblockLow False (patches [ ( AppState.Set, AppState.SaveContact { name = "Ana", firstName = Nothing } ), ( AppState.Remove, AppState.SaveContact { name = "Ana", firstName = Nothing } ) ]) withKey
                in
                ( Sync.contact ana outcome.sync, Dict.get ("contact:" ++ ana) (stored outcome.saves) )
                    |> Expect.equal ( Nothing, Nothing )
        , Test.test "clearing a chat drops its messages and their storage" <|
            \() ->
                let
                    entry =
                        { chat = ana, id = "M1", sender = ana, name = Just "Ana", fromMe = False, timestamp = 1700000000, text = "hola", kind = Chat.Said, status = Chat.Delivered, quote = Nothing, reactions = Dict.empty, revision = Chat.Original, timer = Nothing }

                    outcome =
                        Sync.receive (Sync.start [ AppState.RegularHigh ] withKey) Dict.empty (reply AppState.RegularHigh False (patches [ ( AppState.Set, AppState.ClearChatMessages [] ) ])) (Chat.insert entry Chat.empty) withKey
                in
                ( Chat.messages ana outcome.chats, List.member ( Chat.key entry, Nothing ) outcome.saves )
                    |> Expect.equal ( [], True )
        , Test.test "a collection with more patches is asked for again, from its new version" <|
            \() ->
                let
                    outcome =
                        receive AppState.RegularLow True (patches [ ( AppState.Set, AppState.PinChat True ) ]) withKey
                in
                outcome.next
                    |> Maybe.map (\next -> Sync.query next outcome.sync "q" |> BinaryNode.child "sync" |> Maybe.map (BinaryNode.children "collection" >> List.map .attrs))
                    |> Expect.equal (Just (Just [ [ ( "name", "regular_low" ), ( "version", "1" ), ( "return_snapshot", "false" ) ] ]))
        , Test.test "data that does not verify is retried once from a snapshot, then given up" <|
            \() ->
                let
                    tampered =
                        patches [ ( AppState.Set, AppState.PinChat True ) ] |> List.map (\p -> { p | patchMac = bytes (List.repeat 32 0) })

                    first =
                        receive AppState.RegularLow False tampered withKey
                in
                ( first.next |> Maybe.map (.pending >> List.map (\p -> ( p.attempts, p.snapshot )))
                , first.next |> Maybe.map (\next -> (Sync.receive next Dict.empty (reply AppState.RegularLow False tampered) Chat.empty first.sync).next == Nothing)
                , Sync.settings ana first.sync |> .pinned
                )
                    |> Expect.equal ( Just [ ( 1, True ) ], Just True, Nothing )
        , Test.test "a collection whose key we lack waits for it, and names it" <|
            \() ->
                receive AppState.RegularLow False (patches [ ( AppState.Set, AppState.PinChat True ) ]) Sync.empty
                    |> (\outcome -> ( outcome.missing, outcome.blocked, outcome.next == Nothing ))
                    |> Expect.equal ( [ "AQID" ], [ AppState.RegularLow ], True )
        ]
