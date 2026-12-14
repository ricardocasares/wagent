module SignalTest exposing (suite)

{-| Two Elm devices talking over Signal sessions, and a group sender key.
(Byte-for-byte compatibility with robotina is checked by the Signal harness.)
-}

import Bytes
import Bytes.Decode
import Bytes.Encode
import Drbg
import Expect
import Hex
import Test
import WhatsApp.Creds as Creds
import WhatsApp.SenderKey as SenderKey
import WhatsApp.Signal as Signal


suite : Test.Test
suite =
    Test.describe "Signal"
        [ Test.test "the first message sets up a session and uses the one-time pre-key" <|
            \() ->
                first
                    |> Result.map (\r -> ( text r.received.plaintext, r.received.preKey ))
                    |> Expect.equal (Ok ( "hello bob", Just 1 ))
        , Test.test "the receiver learns the sender's identity key" <|
            \() ->
                first
                    |> Result.map (\r -> Hex.fromBytes r.received.identity)
                    |> Expect.equal (Ok (Hex.fromBytes alice.identity.public))
        , Test.test "a conversation goes back and forth across ratchet turns" <|
            \() ->
                first
                    |> Result.andThen
                        (\r ->
                            converse
                                [ ( Bob, "hi alice" ), ( Alice, "how are you?" ), ( Alice, "still there?" ), ( Bob, "yes" ), ( Bob, "sorry" ), ( Alice, "ok" ) ]
                                { alice = r.alice, bob = r.received.session, drbg = r.received.drbg, heard = [] }
                        )
                    |> Result.map (.heard >> List.reverse)
                    |> Expect.equal (Ok [ "hi alice", "how are you?", "still there?", "yes", "sorry", "ok" ])
        , Test.test "sessions survive storage mid-conversation" <|
            \() ->
                first
                    |> Result.andThen
                        (\r ->
                            case ( Signal.decode (Signal.encode r.alice), Signal.decode (Signal.encode r.received.session) ) of
                                ( Just a, Just b ) ->
                                    converse [ ( Bob, "after reload" ), ( Alice, "still works" ) ] { alice = a, bob = b, drbg = r.received.drbg, heard = [] }

                                _ ->
                                    Err Signal.InvalidMessage
                        )
                    |> Result.map (.heard >> List.reverse)
                    |> Expect.equal (Ok [ "after reload", "still works" ])
        , Test.test "a message can't be decrypted twice" <|
            \() ->
                first
                    |> Result.andThen
                        (\r ->
                            let
                                ( reply, _ ) =
                                    Signal.encrypt bob (utf8 "once") r.received.session
                            in
                            Signal.decrypt alice noPreKeys reply r.received.drbg (Just r.alice)
                                |> Result.andThen (\d -> Signal.decrypt alice noPreKeys reply d.drbg (Just d.session))
                        )
                    |> Result.map (always ())
                    |> Expect.equal (Err Signal.DuplicateMessage)
        , Test.test "a tampered message fails its MAC" <|
            \() ->
                first
                    |> Result.andThen
                        (\r ->
                            case Signal.encrypt bob (utf8 "secret") r.received.session of
                                ( Signal.Msg bytes, _ ) ->
                                    Signal.decrypt alice noPreKeys (Signal.Msg (flipLast bytes)) r.received.drbg (Just r.alice)

                                ( Signal.Pkmsg _, _ ) ->
                                    Err Signal.InvalidMessage
                        )
                    |> Result.map (always ())
                    |> Expect.equal (Err Signal.InvalidMac)
        , Test.test "a msg without a session is refused" <|
            \() ->
                first
                    |> Result.andThen
                        (\r ->
                            let
                                ( reply, _ ) =
                                    Signal.encrypt bob (utf8 "?") r.received.session
                            in
                            Signal.decrypt alice noPreKeys reply r.received.drbg Nothing
                        )
                    |> Result.map (always ())
                    |> Expect.equal (Err Signal.NoSession)
        , Test.describe "sender keys"
            [ Test.test "group members decrypt each other's messages, in any order" <|
                \() ->
                    let
                        ( mine, drbg1 ) =
                            SenderKey.create (Drbg.fromSeed (seed 7))

                        ( c1, mine2, drbg2 ) =
                            SenderKey.encrypt (utf8 "one") drbg1 mine

                        ( c2, _, _ ) =
                            SenderKey.encrypt (utf8 "two") drbg2 mine2
                    in
                    SenderKey.process (SenderKey.distribution mine) Nothing
                        |> Result.andThen (SenderKey.decrypt c2)
                        |> Result.andThen (\( p2, theirs ) -> SenderKey.decrypt c1 theirs |> Result.map (\( p1, _ ) -> [ text p1, text p2 ]))
                        |> Expect.equal (Ok [ "one", "two" ])
            , Test.test "a group message can't be decrypted twice" <|
                \() ->
                    let
                        ( mine, drbg1 ) =
                            SenderKey.create (Drbg.fromSeed (seed 8))

                        ( c1, _, _ ) =
                            SenderKey.encrypt (utf8 "one") drbg1 mine
                    in
                    SenderKey.process (SenderKey.distribution mine) Nothing
                        |> Result.andThen (SenderKey.decrypt c1)
                        |> Result.andThen (\( _, theirs ) -> SenderKey.decrypt c1 theirs)
                        |> Result.map (always ())
                        |> Expect.equal (Err SenderKey.DuplicateMessage)
            , Test.test "without the distribution there is no key" <|
                \() ->
                    let
                        ( mine, drbg1 ) =
                            SenderKey.create (Drbg.fromSeed (seed 9))

                        ( other, _ ) =
                            SenderKey.create drbg1

                        ( c1, _, _ ) =
                            SenderKey.encrypt (utf8 "one") drbg1 mine
                    in
                    SenderKey.process (SenderKey.distribution other) Nothing
                        |> Result.andThen (SenderKey.decrypt c1)
                        |> Result.map (always ())
                        |> Expect.equal (Err SenderKey.NoKey)
            ]
        ]



-- PARTIES


alice : Creds.Creds
alice =
    creds 1


bob : Creds.Creds
bob =
    creds 2


creds : Int -> Creds.Creds
creds n =
    case Creds.generate (Drbg.fromSeed (seed n)) of
        Just ( c, _ ) ->
            c

        Nothing ->
            Debug.todo "keys"


bobPreKey : Creds.KeyPair
bobPreKey =
    case Creds.keyPair (Drbg.fromSeed (seed 3)) of
        Just ( k, _ ) ->
            k

        Nothing ->
            Debug.todo "keys"


bundle : Signal.Bundle
bundle =
    { registrationId = bob.registrationId
    , identity = bob.identity.public
    , signedPreKey = { id = bob.signedPreKey.id, public = bob.signedPreKey.keys.public, signature = bob.signedPreKey.signature }
    , preKey = Just { id = 1, public = bobPreKey.public }
    }


bobPreKeys : Int -> Maybe Creds.KeyPair
bobPreKeys id =
    if id == 1 then
        Just bobPreKey

    else
        Nothing


noPreKeys : Int -> Maybe Creds.KeyPair
noPreKeys _ =
    Nothing


{-| Alice starts a session from Bob's bundle and says hello.
-}
first : Result Signal.Error { alice : Signal.Session, received : Signal.Decrypted }
first =
    Signal.initiate alice bundle (Drbg.fromSeed (seed 4)) Nothing
        |> Result.andThen
            (\( session, _ ) ->
                let
                    ( hello, aliceSession ) =
                        Signal.encrypt alice (utf8 "hello bob") session
                in
                Signal.decrypt bob bobPreKeys hello (Drbg.fromSeed (seed 5)) Nothing
                    |> Result.map (\received -> { alice = aliceSession, received = received })
            )


type Speaker
    = Alice
    | Bob


type alias Conversation =
    { alice : Signal.Session, bob : Signal.Session, drbg : Drbg.Drbg, heard : List String }


converse : List ( Speaker, String ) -> Conversation -> Result Signal.Error Conversation
converse lines conversation =
    List.foldl
        (\( speaker, line ) acc ->
            Result.andThen
                (\c ->
                    case speaker of
                        Alice ->
                            let
                                ( message, aliceSession ) =
                                    Signal.encrypt alice (utf8 line) c.alice
                            in
                            Signal.decrypt bob noPreKeys message c.drbg (Just c.bob)
                                |> Result.map (\d -> { c | alice = aliceSession, bob = d.session, drbg = d.drbg, heard = text d.plaintext :: c.heard })

                        Bob ->
                            let
                                ( message, bobSession ) =
                                    Signal.encrypt bob (utf8 line) c.bob
                            in
                            Signal.decrypt alice noPreKeys message c.drbg (Just c.alice)
                                |> Result.map (\d -> { c | bob = bobSession, alice = d.session, drbg = d.drbg, heard = text d.plaintext :: c.heard })
                )
                acc
        )
        (Ok conversation)
        lines



-- BYTES


seed : Int -> Bytes.Bytes
seed n =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.repeat 32 (Bytes.Encode.unsignedInt8 n)))


utf8 : String -> Bytes.Bytes
utf8 s =
    Bytes.Encode.encode (Bytes.Encode.string s)


text : Bytes.Bytes -> String
text bytes =
    Bytes.Decode.decode (Bytes.Decode.string (Bytes.width bytes)) bytes |> Maybe.withDefault "?"


flipLast : Bytes.Bytes -> Bytes.Bytes
flipLast bytes =
    let
        hex =
            Hex.fromBytes bytes
    in
    Hex.toBytes
        (String.dropRight 2 hex
            ++ (if String.right 2 hex == "00" then
                    "01"

                else
                    "00"
               )
        )
