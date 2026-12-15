module WhatsApp.Retry exposing
    ( max, Counts, bump
    , Keys, keys, receipt
    , bundle, bundleQuery, resend, deviceIdentity
    )

{-| Retries: asking a sender to encrypt a message again when we could not
decrypt it, and sending ours again to a device that could not (Baileys'
`sendRetryRequest` and the resend on a retry receipt).

@docs max, Counts, bump
@docs Keys, keys, receipt
@docs bundle, bundleQuery, resend, deviceIdentity

-}

import Bytes
import Bytes.Encode
import Dict
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Creds as Creds
import WhatsApp.Device as Device
import WhatsApp.Jid as Jid
import WhatsApp.Messages as Messages
import WhatsApp.Proto as Proto
import WhatsApp.Signal as Signal


{-| Retry receipts we send, and resends we make, per message.
-}
max : Int
max =
    5


{-| Attempts so far, by message (and participant or device).
-}
type alias Counts =
    Dict.Dict String Int


{-| Counts one more attempt.
-}
bump : String -> Counts -> ( Int, Counts )
bump key counts =
    let
        count =
            Maybe.withDefault 0 (Dict.get key counts) + 1
    in
    ( count, Dict.insert key count counts )



-- ASKING AGAIN


{-| Our keys, attached to a retry receipt so the sender can start a fresh
session: the identity key, a fresh one-time pre-key, the signed pre-key and
our account-signed device identity.
-}
type alias Keys =
    { identity : Bytes.Bytes
    , signedPreKey : { id : Int, public : Bytes.Bytes, signature : Bytes.Bytes }
    , preKey : Maybe { id : Int, public : Bytes.Bytes }
    , deviceIdentity : Bytes.Bytes
    }


keys : Creds.Creds -> Device.Account -> Maybe ( Int, Creds.KeyPair ) -> Keys
keys creds account preKey =
    { identity = creds.identity.public
    , signedPreKey = { id = creds.signedPreKey.id, public = creds.signedPreKey.keys.public, signature = creds.signedPreKey.signature }
    , preKey = Maybe.map (\( id, pair ) -> { id = id, public = pair.public }) preKey
    , deviceIdentity = deviceIdentity account
    }


{-| The retry receipt for a `<message>` we could not decrypt:

    <receipt id to type=retry [recipient] [participant]>
      <retry count id t v=1 error=0/>
      <registration>u32 BE</registration>
      [<keys><type>05</type><identity/>[<key/>]<skey/><device-identity/></keys>]
    </receipt>

-}
receipt : { count : Int, registrationId : Int, keys : Maybe Keys } -> BinaryNode.Node -> Maybe BinaryNode.Node
receipt options message =
    let
        attr name =
            BinaryNode.attr name message |> Maybe.andThen nonEmpty

        leaf tag content =
            { tag = tag, attrs = [], content = BinaryNode.Data content }
    in
    Maybe.map2
        (\id from ->
            { tag = "receipt"
            , attrs =
                [ ( "id", id ), ( "type", "retry" ), ( "to", from ) ]
                    ++ List.filterMap (\name -> attr name |> Maybe.map (Tuple.pair name)) [ "recipient", "participant" ]
            , content =
                BinaryNode.Nodes
                    ([ { tag = "retry"
                       , attrs =
                            [ ( "count", String.fromInt options.count )
                            , ( "id", id )
                            , ( "t", Maybe.withDefault "0" (attr "t") )
                            , ( "v", "1" )
                            , ( "error", "0" )
                            ]
                       , content = BinaryNode.Empty
                       }
                     , leaf "registration" (bigEndian 4 options.registrationId)
                     ]
                        ++ (case options.keys of
                                Just k ->
                                    [ { tag = "keys"
                                      , attrs = []
                                      , content =
                                            BinaryNode.Nodes
                                                ([ leaf "type" (bigEndian 1 5), leaf "identity" k.identity ]
                                                    ++ (k.preKey
                                                            |> Maybe.map (\p -> [ { tag = "key", attrs = [], content = BinaryNode.Nodes [ leaf "id" (bigEndian 3 p.id), leaf "value" p.public ] } ])
                                                            |> Maybe.withDefault []
                                                       )
                                                    ++ [ { tag = "skey"
                                                         , attrs = []
                                                         , content =
                                                            BinaryNode.Nodes
                                                                [ leaf "id" (bigEndian 3 k.signedPreKey.id)
                                                                , leaf "value" k.signedPreKey.public
                                                                , leaf "signature" k.signedPreKey.signature
                                                                ]
                                                         }
                                                       , leaf "device-identity" k.deviceIdentity
                                                       ]
                                                )
                                      }
                                    ]

                                Nothing ->
                                    []
                           )
                    )
            }
        )
        (attr "id")
        (attr "from")



-- SENDING AGAIN


{-| The bundle a retry receipt carries in `<keys>` (with its
`<registration>`), for the device that sent it.
-}
bundle : String -> BinaryNode.Node -> Maybe ( String, Signal.Bundle )
bundle device retry =
    BinaryNode.child "keys" retry
        |> Maybe.andThen
            (\k ->
                let
                    inner =
                        case k.content of
                            BinaryNode.Nodes list ->
                                list

                            _ ->
                                []
                in
                Messages.bundles
                    { tag = "iq"
                    , attrs = []
                    , content =
                        BinaryNode.Nodes
                            [ { tag = "list"
                              , attrs = []
                              , content = BinaryNode.Nodes [ { tag = "user", attrs = [ ( "jid", device ) ], content = BinaryNode.Nodes (BinaryNode.children "registration" retry ++ inner) } ]
                              }
                            ]
                    }
                    |> List.head
            )


{-| Asks for a device's keys again, even though we have a session: it
couldn't read what we sent over it.
-}
bundleQuery : String -> String -> BinaryNode.Node
bundleQuery device id =
    { tag = "iq"
    , attrs = [ ( "id", id ), ( "to", Jid.server ), ( "type", "get" ), ( "xmlns", "encrypt" ) ]
    , content =
        BinaryNode.Nodes
            [ { tag = "key", attrs = [], content = BinaryNode.Nodes [ { tag = "user", attrs = [ ( "jid", device ), ( "reason", "identity" ) ], content = BinaryNode.Empty } ] } ]
    }


{-| The resend to the one device that asked, from the `<message>` that
`Messages.encrypt` made for it alone: its bare `<enc>` (with the retry
`count`), addressed to the device, always with our device identity. A resend
to one of our own devices names the chat as `recipient`.
-}
resend : { count : Int, deviceIdentity : Bytes.Bytes, recipient : Maybe String } -> String -> BinaryNode.Node -> Maybe BinaryNode.Node
resend options device encrypted =
    encrypted
        |> BinaryNode.child "participants"
        |> Maybe.andThen (BinaryNode.child "to")
        |> Maybe.andThen (BinaryNode.child "enc")
        |> Maybe.map2
            (\id enc ->
                { tag = "message"
                , attrs =
                    (options.recipient |> Maybe.map (\r -> [ ( "recipient", r ) ]) |> Maybe.withDefault [])
                        ++ [ ( "id", id ), ( "to", device ), ( "type", Maybe.withDefault "text" (BinaryNode.attr "type" encrypted) ) ]
                , content =
                    BinaryNode.Nodes
                        [ { enc | attrs = enc.attrs ++ [ ( "count", String.fromInt options.count ) ] }
                        , { tag = "device-identity", attrs = [], content = BinaryNode.Data options.deviceIdentity }
                        ]
                }
            )
            (BinaryNode.attr "id" encrypted)


{-| Our account-signed identity, as a first message to a device carries it.
-}
deviceIdentity : Device.Account -> Bytes.Bytes
deviceIdentity account =
    Proto.encodeSignedDeviceIdentity
        { details = account.details
        , accountSignatureKey = Just account.signatureKey
        , accountSignature = account.signature
        , deviceSignature = account.deviceSignature
        }



-- BYTES


bigEndian : Int -> Int -> Bytes.Bytes
bigEndian width n =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map (\i -> Bytes.Encode.unsignedInt8 (modBy 256 (n // (256 ^ i)))) (List.reverse (List.range 0 (width - 1)))))


nonEmpty : String -> Maybe String
nonEmpty s =
    if s == "" then
        Nothing

    else
        Just s
