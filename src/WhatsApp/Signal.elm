module WhatsApp.Signal exposing
    ( Session, Bundle, Message(..), Error(..), Decrypted
    , initiate, encrypt, decrypt
    , encode, decode
    )

{-| The pairwise Signal protocol (X3DH plus the Double Ratchet) as WhatsApp
speaks it, as pure transitions on a `Session`: everything we know about one
remote device, an open session and up to 40 closed ones (most recently used
first) so that messages in flight when a session was replaced still decrypt.

A failed operation never changes anything. Randomness (ratchet and base key
pairs) comes from a `Drbg`, which is handed back advanced. Public keys are 32
bytes; they gain the `0x05` key type byte only on the wire. Messages are
`0x33 || protobuf`, plus an 8-byte MAC for a `msg`. The caller owns WhatsApp's
plaintext padding.

@docs Session, Bundle, Message, Error, Decrypted
@docs initiate, encrypt, decrypt
@docs encode, decode

-}

import Base64
import Bitwise
import Bytes
import Bytes.Decode
import Bytes.Encode
import Crypto
import Curve25519
import Dict
import Drbg
import Protobuf.Decode as Decode
import Protobuf.Encode as Encode
import WhatsApp.Creds as Creds


type Session
    = Session { open : State, closed : List State }


{-| One session. `identity` is the remote identity key, `base` the X3DH base
key, `ratchet` our current ratchet key pair, `remote` their current ratchet
key. `sending` is the chain of `ratchet`; `receiving` holds the newest 5
chains of their ratchet keys, newest first.
-}
type alias State =
    { registrationId : Int
    , identity : Bytes.Bytes
    , base : Bytes.Bytes
    , origin : Origin
    , root : Bytes.Bytes
    , ratchet : Creds.KeyPair
    , remote : Bytes.Bytes
    , previousCounter : Int
    , sending : Chain
    , receiving : List Receiving
    }


{-| Who made the base key. While we have not heard back on a session we
started, its messages carry the pre-keys they used (`pkmsg`).
-}
type Origin
    = Ours (Maybe Pending)
    | Theirs


type alias Pending =
    { signedPreKey : Int, preKey : Maybe Int }


{-| `counter` is the last message index derived from the chain, -1 at first.
-}
type alias Chain =
    { key : Bytes.Bytes, counter : Int }


{-| A receiving chain; `key` is `Nothing` once a newer ratchet key closed it.
`skipped` holds the keys of messages that have not arrived yet.
-}
type alias Receiving =
    { remote : Bytes.Bytes, counter : Int, key : Maybe Bytes.Bytes, skipped : Dict.Dict Int Bytes.Bytes }


{-| A remote device's published keys. Public keys are 32 bytes, or 33 with the
`0x05` prefix.
-}
type alias Bundle =
    { registrationId : Int
    , identity : Bytes.Bytes
    , signedPreKey : { id : Int, public : Bytes.Bytes, signature : Bytes.Bytes }
    , preKey : Maybe { id : Int, public : Bytes.Bytes }
    }


{-| An encrypted message, by the `type` of its `enc` node.
-}
type Message
    = Pkmsg Bytes.Bytes
    | Msg Bytes.Bytes


type Error
    = NoSession
    | InvalidMessage
    | InvalidMac
    | DuplicateMessage
    | InvalidPreKey
    | InvalidSignature
    | UnsupportedVersion


maxClosed : Int
maxClosed =
    40


maxReceiving : Int
maxReceiving =
    5


maxSkipped : Int
maxSkipped =
    2000



-- X3DH


{-| Starts a session from a pre-key bundle (X3DH as the initiator), with fresh
base and ratchet keys. It becomes the open session; the previous open one is
closed, and all are dropped when the bundle's identity differs from theirs.
Its messages are `Pkmsg`s until the remote answers.
-}
initiate : { a | identity : Creds.KeyPair } -> Bundle -> Drbg.Drbg -> Maybe Session -> Result Error ( Session, Drbg.Drbg )
initiate own bundle drbg existing =
    case Creds.keyPair drbg of
        Just ( base, drbg1 ) ->
            case Creds.keyPair drbg1 of
                Just ( ratchet, drbg2 ) ->
                    outgoing own bundle base ratchet
                        |> Result.map (\state -> ( add state (keep state.identity existing), drbg2 ))

                Nothing ->
                    Err InvalidPreKey

        Nothing ->
            Err InvalidPreKey


outgoing : { a | identity : Creds.KeyPair } -> Bundle -> Creds.KeyPair -> Creds.KeyPair -> Result Error State
outgoing own bundle base ratchet =
    case ( bundleKey bundle.identity, bundleKey bundle.signedPreKey.public, maybeAll (Maybe.map (.public >> bundleKey) bundle.preKey) ) of
        ( Just identity, Just signed, Just preKey ) ->
            if not (Curve25519.verify { public = identity, message = prefixed signed, signature = bundle.signedPreKey.signature }) then
                Err InvalidSignature

            else
                [ Curve25519.sharedSecret own.identity.private signed
                , Curve25519.sharedSecret base.private identity
                , Curve25519.sharedSecret base.private signed
                ]
                    ++ List.map (Curve25519.sharedSecret base.private) (maybeToList preKey)
                    |> rootKey
                    |> Maybe.andThen (\root -> ratchetRoot root ratchet signed)
                    |> Maybe.map
                        (\( root, chain ) ->
                            { registrationId = bundle.registrationId
                            , identity = identity
                            , base = base.public
                            , origin = Ours (Just { signedPreKey = bundle.signedPreKey.id, preKey = Maybe.map .id bundle.preKey })
                            , root = root
                            , ratchet = ratchet
                            , remote = signed
                            , previousCounter = 0
                            , sending = { key = chain, counter = -1 }
                            , receiving = []
                            }
                        )
                    |> Result.fromMaybe InvalidPreKey

        _ ->
            Err InvalidPreKey


{-| A bundle key: 32 bytes, or 33 with the `0x05` prefix.
-}
bundleKey : Bytes.Bytes -> Maybe Bytes.Bytes
bundleKey key =
    if Bytes.width key == 32 then
        Just key

    else
        unprefix key


{-| `HKDF(0xFF*32 || DH1 || DH2 || DH3 [|| DH4], "WhisperText")`, first 32 bytes.
-}
rootKey : List (Maybe Bytes.Bytes) -> Maybe Bytes.Bytes
rootKey secrets =
    combine secrets
        |> Maybe.map (\list -> slice 0 32 (hkdf zeros "WhisperText" 32 (concat (bytesOf (List.repeat 32 0xFF) :: list))))


{-| A ratchet step: `HKDF(DH(private, remote), root, "WhisperRatchet")` split
into the next root key and a chain key.
-}
ratchetRoot : Bytes.Bytes -> Creds.KeyPair -> Bytes.Bytes -> Maybe ( Bytes.Bytes, Bytes.Bytes )
ratchetRoot root pair remote =
    Curve25519.sharedSecret pair.private remote
        |> Maybe.map
            (\secret ->
                let
                    okm =
                        hkdf root "WhisperRatchet" 64 secret
                in
                ( slice 0 32 okm, slice 32 32 okm )
            )



-- SESSIONS


{-| The session, unless it belongs to another identity.
-}
keep : Bytes.Bytes -> Maybe Session -> Maybe Session
keep identity existing =
    existing
        |> Maybe.andThen
            (\(Session s) ->
                if same s.open.identity identity then
                    existing

                else
                    Nothing
            )


{-| Opens a new session, closing the open one.
-}
add : State -> Maybe Session -> Session
add state existing =
    case existing of
        Just (Session s) ->
            Session { open = state, closed = List.take maxClosed (s.open :: s.closed) }

        Nothing ->
            Session { open = state, closed = [] }



-- ENCRYPTION


{-| Encrypts on the open session: a `Pkmsg` while the remote has not answered a
session we started, a `Msg` otherwise. `registrationId` is ours.
-}
encrypt : { a | identity : Creds.KeyPair, registrationId : Int } -> Bytes.Bytes -> Session -> ( Message, Session )
encrypt own plaintext (Session s) =
    let
        state =
            s.open

        counter =
            state.sending.counter + 1

        keys =
            messageKeys (Crypto.hmacSha256 state.sending.key (bytesOf [ 1 ]))

        body =
            Encode.encode
                (Encode.message
                    [ ( 1, Encode.bytes (prefixed state.ratchet.public) )
                    , ( 2, Encode.uint32 counter )
                    , ( 3, Encode.uint32 state.previousCounter )
                    , ( 4, Encode.bytes (orEmpty (Crypto.aesCbcEncrypt { key = keys.cipher, iv = keys.iv } plaintext)) )
                    ]
                )

        whisper =
            concat [ version, body, mac keys.mac [ prefixed own.identity.public, prefixed state.identity, version, body ] ]

        next =
            { state | sending = { key = Crypto.hmacSha256 state.sending.key (bytesOf [ 2 ]), counter = counter } }
    in
    ( case state.origin of
        Ours (Just pending) ->
            Pkmsg
                (concat
                    [ version
                    , Encode.encode
                        (Encode.message
                            ([ ( 5, Encode.uint32 own.registrationId )
                             , ( 6, Encode.uint32 pending.signedPreKey )
                             , ( 2, Encode.bytes (prefixed state.base) )
                             , ( 3, Encode.bytes (prefixed own.identity.public) )
                             , ( 4, Encode.bytes whisper )
                             ]
                                ++ List.map (\id -> ( 1, Encode.uint32 id )) (maybeToList pending.preKey)
                            )
                        )
                    ]
                )

        _ ->
            Msg whisper
    , Session { s | open = next }
    )



-- DECRYPTION


type alias Whisper =
    { body : Bytes.Bytes
    , mac : Bytes.Bytes
    , remote : Bytes.Bytes
    , counter : Int
    , previousCounter : Int
    , ciphertext : Bytes.Bytes
    }


type alias PreKeyMessage =
    { registrationId : Int
    , preKey : Maybe Int
    , base : Bytes.Bytes
    , identity : Bytes.Bytes
    , message : Bytes.Bytes
    }


type alias Decrypted =
    { plaintext : Bytes.Bytes
    , session : Session
    , preKey : Maybe Int
    , identity : Bytes.Bytes
    , drbg : Drbg.Drbg
    }


{-| Decrypts a message from the device whose session this is.

A `Msg` is tried on the open session, then on the closed ones. A `Pkmsg`
whose base key has a session goes to that session; otherwise it starts one
(X3DH as the responder) from our identity and signed pre-key and, when it
names one, the one-time pre-key that `preKeys` finds (`InvalidPreKey`
otherwise). That one is then `preKey` in the result, for the caller to delete.
A `Pkmsg` from another identity than the session's drops the old sessions.
`identity` is the sender's identity key.

-}
decrypt :
    { a | identity : Creds.KeyPair, signedPreKey : { b | keys : Creds.KeyPair } }
    -> (Int -> Maybe Creds.KeyPair)
    -> Message
    -> Drbg.Drbg
    -> Maybe Session
    -> Result Error Decrypted
decrypt own preKeys message drbg existing =
    case message of
        Msg bytes ->
            case existing of
                Just (Session s) ->
                    whisperOf bytes |> Result.andThen (\whisper -> decryptAny own whisper drbg s)

                Nothing ->
                    Err NoSession

        Pkmsg bytes ->
            preKeyMessageOf bytes
                |> Result.andThen
                    (\pk ->
                        let
                            kept =
                                keep pk.identity existing
                        in
                        case Maybe.andThen (withBase pk.base) kept of
                            Just ( Session s, state ) ->
                                case state.origin of
                                    Theirs ->
                                        whisperOf pk.message
                                            |> Result.andThen
                                                (\whisper ->
                                                    case openWith own whisper drbg state of
                                                        ( Ok ( plaintext, opened ), drbg1 ) ->
                                                            Ok { plaintext = plaintext, session = replace opened s, preKey = Nothing, identity = opened.identity, drbg = drbg1 }

                                                        ( Err error, _ ) ->
                                                            Err error
                                                )

                                    Ours _ ->
                                        Err InvalidMessage

                            Nothing ->
                                incoming own preKeys pk drbg
                                    |> Result.map
                                        (\( plaintext, state, drbg1 ) ->
                                            { plaintext = plaintext, session = add state kept, preKey = pk.preKey, identity = state.identity, drbg = drbg1 }
                                        )
                    )


{-| The session with this base key, and its state.
-}
withBase : Bytes.Bytes -> Session -> Maybe ( Session, State )
withBase base (Session s) =
    List.filter (\state -> same state.base base) (s.open :: s.closed)
        |> List.head
        |> Maybe.map (Tuple.pair (Session s))


{-| Puts back a state that decrypted: in place when open, first among the
closed ones otherwise.
-}
replace : State -> { open : State, closed : List State } -> Session
replace state s =
    if same s.open.base state.base then
        Session { s | open = state }

    else
        Session { s | closed = state :: List.filter (\c -> not (same c.base state.base)) s.closed }


{-| X3DH as the responder, then the first message.
-}
incoming :
    { a | identity : Creds.KeyPair, signedPreKey : { b | keys : Creds.KeyPair } }
    -> (Int -> Maybe Creds.KeyPair)
    -> PreKeyMessage
    -> Drbg.Drbg
    -> Result Error ( Bytes.Bytes, State, Drbg.Drbg )
incoming own preKeys pk drbg =
    let
        signed =
            own.signedPreKey.keys

        preKey =
            case pk.preKey of
                Just id ->
                    Maybe.map Just (preKeys id) |> Result.fromMaybe InvalidPreKey

                Nothing ->
                    Ok Nothing
    in
    preKey
        |> Result.andThen
            (\oneTime ->
                [ Curve25519.sharedSecret signed.private pk.identity
                , Curve25519.sharedSecret own.identity.private pk.base
                , Curve25519.sharedSecret signed.private pk.base
                ]
                    ++ List.map (\pair -> Curve25519.sharedSecret pair.private pk.base) (maybeToList oneTime)
                    |> rootKey
                    |> Result.fromMaybe InvalidMessage
            )
        |> Result.andThen
            (\root ->
                whisperOf pk.message
                    |> Result.andThen
                        (\whisper ->
                            case Creds.keyPair drbg of
                                Just ( next, drbg1 ) ->
                                    case ratchetRoot root signed whisper.remote of
                                        Just ( root1, receiving ) ->
                                            case ratchetRoot root1 next whisper.remote of
                                                Just ( root2, sending ) ->
                                                    { registrationId = pk.registrationId
                                                    , identity = pk.identity
                                                    , base = pk.base
                                                    , origin = Theirs
                                                    , root = root2
                                                    , ratchet = next
                                                    , remote = whisper.remote
                                                    , previousCounter = 0
                                                    , sending = { key = sending, counter = -1 }
                                                    , receiving = [ newReceiving whisper.remote receiving ]
                                                    }
                                                        |> receive own whisper
                                                        |> Result.map (\( plaintext, state ) -> ( plaintext, state, drbg1 ))

                                                Nothing ->
                                                    Err InvalidMessage

                                        Nothing ->
                                            Err InvalidMessage

                                Nothing ->
                                    Err InvalidMessage
                        )
            )


{-| Tries the open session, then the closed ones in order. When none decrypts,
a duplicate wins (the message was fine, it just came twice), otherwise the
first error.
-}
decryptAny : { a | identity : Creds.KeyPair } -> Whisper -> Drbg.Drbg -> { open : State, closed : List State } -> Result Error Decrypted
decryptAny own whisper drbg s =
    let
        try states errors d =
            case states of
                state :: rest ->
                    case openWith own whisper d state of
                        ( Ok ( plaintext, opened ), d1 ) ->
                            Ok { plaintext = plaintext, session = replace opened s, preKey = Nothing, identity = opened.identity, drbg = d1 }

                        ( Err error, d1 ) ->
                            try rest (error :: errors) d1

                [] ->
                    let
                        ordered =
                            List.reverse errors
                    in
                    if List.member DuplicateMessage ordered then
                        Err DuplicateMessage

                    else
                        Err (Maybe.withDefault NoSession (List.head ordered))
    in
    try (s.open :: s.closed) [] drbg


{-| Decrypts with one session, stepping the ratchet first when the message
uses a ratchet key the session has no chain for.
-}
openWith : { a | identity : Creds.KeyPair } -> Whisper -> Drbg.Drbg -> State -> ( Result Error ( Bytes.Bytes, State ), Drbg.Drbg )
openWith own whisper drbg state =
    if same whisper.remote state.ratchet.public then
        ( Err InvalidMessage, drbg )

    else if List.any (\chain -> same chain.remote whisper.remote) state.receiving then
        ( receive own whisper state, drbg )

    else
        case Creds.keyPair drbg of
            Just ( next, drbg1 ) ->
                ( step whisper next state |> Result.andThen (receive own whisper), drbg1 )

            Nothing ->
                ( Err InvalidMessage, drbg )


{-| The Diffie-Hellman ratchet step for a new ratchet key of theirs: closes
their previous chain (keeping the keys of messages still in flight on it, up
to `previousCounter`), then derives a receiving chain for the new key and a
sending chain for a fresh key pair of ours.
-}
step : Whisper -> Creds.KeyPair -> State -> Result Error State
step whisper next state =
    closeChain state.remote whisper.previousCounter state.receiving
        |> Result.andThen
            (\closed ->
                case ratchetRoot state.root state.ratchet whisper.remote of
                    Just ( root1, receiving ) ->
                        case ratchetRoot root1 next whisper.remote of
                            Just ( root2, sending ) ->
                                Ok
                                    { state
                                        | root = root2
                                        , ratchet = next
                                        , remote = whisper.remote
                                        , previousCounter = max state.sending.counter 0
                                        , sending = { key = sending, counter = -1 }
                                        , receiving = List.take maxReceiving (newReceiving whisper.remote receiving :: closed)
                                    }

                            Nothing ->
                                Err InvalidMessage

                    Nothing ->
                        Err InvalidMessage
            )


closeChain : Bytes.Bytes -> Int -> List Receiving -> Result Error (List Receiving)
closeChain remote counter chains =
    case chains of
        chain :: rest ->
            if same chain.remote remote then
                fill counter chain |> Result.map (\filled -> { filled | key = Nothing } :: rest)

            else
                Result.map ((::) chain) (closeChain remote counter rest)

        [] ->
            Ok []


newReceiving : Bytes.Bytes -> Bytes.Bytes -> Receiving
newReceiving remote key =
    { remote = remote, counter = -1, key = Just key, skipped = Dict.empty }


{-| Takes the message key out of its receiving chain, checks the MAC and
decrypts.
-}
receive : { a | identity : Creds.KeyPair } -> Whisper -> State -> Result Error ( Bytes.Bytes, State )
receive own whisper state =
    case List.head (List.filter (\chain -> same chain.remote whisper.remote) state.receiving) of
        Just chain ->
            fill whisper.counter chain
                |> Result.andThen
                    (\filled ->
                        case Dict.get whisper.counter filled.skipped of
                            Just key ->
                                let
                                    keys =
                                        messageKeys key

                                    expected =
                                        mac keys.mac [ prefixed state.identity, prefixed own.identity.public, version, whisper.body ]
                                in
                                if not (same expected whisper.mac) then
                                    Err InvalidMac

                                else
                                    case Crypto.aesCbcDecrypt { key = keys.cipher, iv = keys.iv } whisper.ciphertext of
                                        Just plaintext ->
                                            let
                                                used =
                                                    { filled | skipped = Dict.remove whisper.counter filled.skipped }
                                            in
                                            Ok
                                                ( plaintext
                                                , { state
                                                    | origin = answered state.origin
                                                    , receiving =
                                                        List.map
                                                            (\c ->
                                                                if same c.remote whisper.remote then
                                                                    used

                                                                else
                                                                    c
                                                            )
                                                            state.receiving
                                                  }
                                                )

                                        Nothing ->
                                            Err InvalidMessage

                            Nothing ->
                                Err DuplicateMessage
                    )

        Nothing ->
            Err InvalidMessage


{-| The remote answered, so our messages no longer repeat the pre-keys.
-}
answered : Origin -> Origin
answered origin =
    case origin of
        Ours _ ->
            Ours Nothing

        Theirs ->
            Theirs


{-| Advances a receiving chain so that the key of message `counter` is in
`skipped` (a chain already past it is left alone), at most 2000 messages
ahead. `skipped` keeps the newest 2000 keys.
-}
fill : Int -> Receiving -> Result Error Receiving
fill counter chain =
    if chain.counter >= counter then
        Ok chain

    else if counter - chain.counter > maxSkipped then
        Err InvalidMessage

    else
        case chain.key of
            Just key ->
                let
                    go index k keys =
                        if index > counter then
                            ( k, keys )

                        else
                            go (index + 1) (Crypto.hmacSha256 k (bytesOf [ 2 ])) (Dict.insert index (Crypto.hmacSha256 k (bytesOf [ 1 ])) keys)

                    ( nextKey, skipped ) =
                        go (chain.counter + 1) key chain.skipped
                in
                Ok { chain | counter = counter, key = Just nextKey, skipped = trim skipped }

            Nothing ->
                Err InvalidMessage


trim : Dict.Dict Int Bytes.Bytes -> Dict.Dict Int Bytes.Bytes
trim keys =
    let
        excess =
            Dict.size keys - maxSkipped
    in
    if excess > 0 then
        Dict.fromList (List.drop excess (Dict.toList keys))

    else
        keys


{-| The cipher key, MAC key and IV of one message.
-}
messageKeys : Bytes.Bytes -> { cipher : Bytes.Bytes, mac : Bytes.Bytes, iv : Bytes.Bytes }
messageKeys key =
    let
        okm =
            hkdf zeros "WhisperMessageKeys" 96 key
    in
    { cipher = slice 0 32 okm, mac = slice 32 32 okm, iv = slice 64 16 okm }


mac : Bytes.Bytes -> List Bytes.Bytes -> Bytes.Bytes
mac key parts =
    slice 0 8 (Crypto.hmacSha256 key (concat parts))



-- WIRE


whisperOf : Bytes.Bytes -> Result Error Whisper
whisperOf bytes =
    stripVersion bytes
        |> Result.andThen
            (\rest ->
                let
                    width =
                        Bytes.width rest
                in
                if width <= 8 then
                    Err InvalidMessage

                else
                    let
                        body =
                            slice 0 (width - 8) rest
                    in
                    Decode.decode
                        (Decode.message { remote = Nothing, counter = 0, previousCounter = 0, ciphertext = Nothing }
                            [ Decode.optional 1 (Decode.map unprefix Decode.bytes) (\v r -> { r | remote = v })
                            , Decode.optional 2 Decode.uint32 (\v r -> { r | counter = v })
                            , Decode.optional 3 Decode.uint32 (\v r -> { r | previousCounter = v })
                            , Decode.optional 4 (Decode.map Just Decode.bytes) (\v r -> { r | ciphertext = v })
                            ]
                        )
                        body
                        |> Maybe.andThen
                            (\m ->
                                Maybe.map2
                                    (\remote ciphertext ->
                                        { body = body
                                        , mac = slice (width - 8) 8 rest
                                        , remote = remote
                                        , counter = m.counter
                                        , previousCounter = m.previousCounter
                                        , ciphertext = ciphertext
                                        }
                                    )
                                    m.remote
                                    m.ciphertext
                            )
                        |> Result.fromMaybe InvalidMessage
            )


preKeyMessageOf : Bytes.Bytes -> Result Error PreKeyMessage
preKeyMessageOf bytes =
    stripVersion bytes
        |> Result.andThen
            (\rest ->
                Decode.decode
                    (Decode.message { registrationId = 0, preKey = Nothing, base = Nothing, identity = Nothing, message = Nothing }
                        [ Decode.optional 5 Decode.uint32 (\v r -> { r | registrationId = v })
                        , Decode.optional 1 (Decode.map Just Decode.uint32) (\v r -> { r | preKey = v })
                        , Decode.optional 2 (Decode.map unprefix Decode.bytes) (\v r -> { r | base = v })
                        , Decode.optional 3 (Decode.map unprefix Decode.bytes) (\v r -> { r | identity = v })
                        , Decode.optional 4 (Decode.map Just Decode.bytes) (\v r -> { r | message = v })
                        ]
                    )
                    rest
                    |> Maybe.andThen (\m -> Maybe.map3 (PreKeyMessage m.registrationId m.preKey) m.base m.identity m.message)
                    |> Result.fromMaybe InvalidMessage
            )


{-| Checks the version byte (`UnsupportedVersion` unless the message is version

1.  and returns the rest of the message.

-}
stripVersion : Bytes.Bytes -> Result Error Bytes.Bytes
stripVersion bytes =
    case Bytes.Decode.decode Bytes.Decode.unsignedInt8 bytes of
        Just first ->
            if Bitwise.shiftRightBy 4 first == 3 then
                Ok (slice 1 (Bytes.width bytes - 1) bytes)

            else
                Err UnsupportedVersion

        Nothing ->
            Err InvalidMessage


{-| `(3 << 4) | 3`: version 3, written by a version 3 sender.
-}
version : Bytes.Bytes
version =
    bytesOf [ 0x33 ]



-- STORAGE


{-| The session as protobuf bytes, for storage.
-}
encode : Session -> Bytes.Bytes
encode (Session s) =
    Encode.encode
        (Encode.message
            [ ( 1, encodeState s.open )
            , ( 2, Encode.list encodeState s.closed )
            ]
        )


encodeState : State -> Encode.Encoder
encodeState state =
    Encode.message
        [ ( 1, Encode.uint32 state.registrationId )
        , ( 2, Encode.bytes state.identity )
        , ( 3, Encode.bytes state.base )
        , ( 4
          , Encode.bool
                (case state.origin of
                    Ours _ ->
                        True

                    Theirs ->
                        False
                )
          )
        , ( 5
          , case state.origin of
                Ours (Just pending) ->
                    Encode.message
                        (( 1, Encode.uint32 pending.signedPreKey )
                            :: List.map (\id -> ( 2, Encode.uint32 id )) (maybeToList pending.preKey)
                        )

                _ ->
                    Encode.none
          )
        , ( 6, Encode.bytes state.root )
        , ( 7, Encode.bytes state.ratchet.public )
        , ( 8, Encode.bytes state.ratchet.private )
        , ( 9, Encode.bytes state.remote )
        , ( 10, Encode.uint32 state.previousCounter )
        , ( 11, Encode.message [ ( 1, Encode.bytes state.sending.key ), ( 2, Encode.sint32 state.sending.counter ) ] )
        , ( 12, Encode.list encodeReceiving state.receiving )
        ]


encodeReceiving : Receiving -> Encode.Encoder
encodeReceiving chain =
    Encode.message
        [ ( 1, Encode.bytes chain.remote )
        , ( 2, Encode.sint32 chain.counter )
        , ( 3, Maybe.withDefault Encode.none (Maybe.map Encode.bytes chain.key) )
        , ( 4
          , Encode.list
                (\( counter, key ) -> Encode.message [ ( 1, Encode.uint32 counter ), ( 2, Encode.bytes key ) ])
                (Dict.toList chain.skipped)
          )
        ]


{-| A session from its stored bytes.
-}
decode : Bytes.Bytes -> Maybe Session
decode =
    Decode.decode
        (Decode.message { open = Nothing, closed = [] }
            [ Decode.optional 1 (Decode.map Just stateDecoder) (\v r -> { r | open = v })
            , Decode.repeated 2 stateDecoder .closed (\v r -> { r | closed = v })
            ]
        )
        >> Maybe.andThen
            (\r ->
                Maybe.map2 (\open closed -> Session { open = open, closed = closed })
                    (Maybe.andThen identity r.open)
                    (combine r.closed)
            )


stateDecoder : Decode.Decoder (Maybe State)
stateDecoder =
    Decode.message
        { registrationId = 0
        , identity = Nothing
        , base = Nothing
        , ours = False
        , pending = Nothing
        , root = Nothing
        , public = Nothing
        , private = Nothing
        , remote = Nothing
        , previousCounter = 0
        , sending = Nothing
        , receiving = []
        }
        [ Decode.optional 1 Decode.uint32 (\v r -> { r | registrationId = v })
        , Decode.optional 2 (Decode.map key32 Decode.bytes) (\v r -> { r | identity = v })
        , Decode.optional 3 (Decode.map key32 Decode.bytes) (\v r -> { r | base = v })
        , Decode.optional 4 Decode.bool (\v r -> { r | ours = v })
        , Decode.optional 5
            (Decode.map Just
                (Decode.message { signedPreKey = 0, preKey = Nothing }
                    [ Decode.optional 1 Decode.uint32 (\v r -> { r | signedPreKey = v })
                    , Decode.optional 2 (Decode.map Just Decode.uint32) (\v r -> { r | preKey = v })
                    ]
                )
            )
            (\v r -> { r | pending = v })
        , Decode.optional 6 (Decode.map key32 Decode.bytes) (\v r -> { r | root = v })
        , Decode.optional 7 (Decode.map key32 Decode.bytes) (\v r -> { r | public = v })
        , Decode.optional 8 (Decode.map key32 Decode.bytes) (\v r -> { r | private = v })
        , Decode.optional 9 (Decode.map key32 Decode.bytes) (\v r -> { r | remote = v })
        , Decode.optional 10 Decode.uint32 (\v r -> { r | previousCounter = v })
        , Decode.optional 11
            (Decode.message { key = Nothing, counter = -1 }
                [ Decode.optional 1 (Decode.map key32 Decode.bytes) (\v r -> { r | key = v })
                , Decode.optional 2 Decode.sint32 (\v r -> { r | counter = v })
                ]
                |> Decode.map (\c -> Maybe.map (\key -> { key = key, counter = c.counter }) c.key)
            )
            (\v r -> { r | sending = v })
        , Decode.repeated 12 receivingDecoder .receiving (\v r -> { r | receiving = v })
        ]
        |> Decode.map
            (\r ->
                Just State
                    |> andMap (Just r.registrationId)
                    |> andMap r.identity
                    |> andMap r.base
                    |> andMap
                        (Just
                            (if r.ours then
                                Ours r.pending

                             else
                                Theirs
                            )
                        )
                    |> andMap r.root
                    |> andMap (Maybe.map2 Creds.KeyPair r.public r.private)
                    |> andMap r.remote
                    |> andMap (Just r.previousCounter)
                    |> andMap r.sending
                    |> andMap (combine r.receiving)
            )


receivingDecoder : Decode.Decoder (Maybe Receiving)
receivingDecoder =
    Decode.message { remote = Nothing, counter = -1, key = Nothing, skipped = [] }
        [ Decode.optional 1 (Decode.map key32 Decode.bytes) (\v r -> { r | remote = v })
        , Decode.optional 2 Decode.sint32 (\v r -> { r | counter = v })
        , Decode.optional 3 (Decode.map Just Decode.bytes) (\v r -> { r | key = v })
        , Decode.repeated 4
            (Decode.message ( 0, Nothing )
                [ Decode.optional 1 Decode.uint32 (\v ( _, k ) -> ( v, k ))
                , Decode.optional 2 (Decode.map key32 Decode.bytes) (\v ( c, _ ) -> ( c, v ))
                ]
                |> Decode.map (\( c, k ) -> Maybe.map (Tuple.pair c) k)
            )
            .skipped
            (\v r -> { r | skipped = v })
        ]
        |> Decode.map
            (\r ->
                Maybe.map3
                    (\remote key skipped -> { remote = remote, counter = r.counter, key = key, skipped = Dict.fromList skipped })
                    r.remote
                    (case r.key of
                        Just k ->
                            Maybe.map Just (key32 k)

                        Nothing ->
                            Just Nothing
                    )
                    (combine r.skipped)
            )



-- BYTES


{-| Signal's `0x05` key type byte in front of a public key.
-}
prefixed : Bytes.Bytes -> Bytes.Bytes
prefixed key =
    concat [ bytesOf [ 5 ], key ]


{-| A wire public key: exactly 33 bytes, `0x05` first. Returns the 32-byte key.
-}
unprefix : Bytes.Bytes -> Maybe Bytes.Bytes
unprefix key =
    if Bytes.width key == 33 && Bytes.Decode.decode Bytes.Decode.unsignedInt8 key == Just 5 then
        Just (slice 1 32 key)

    else
        Nothing


key32 : Bytes.Bytes -> Maybe Bytes.Bytes
key32 key =
    if Bytes.width key == 32 then
        Just key

    else
        Nothing


{-| Byte equality (`==` on `Bytes` is always `True`).
-}
same : Bytes.Bytes -> Bytes.Bytes -> Bool
same a b =
    Base64.fromBytes a == Base64.fromBytes b


hkdf : Bytes.Bytes -> String -> Int -> Bytes.Bytes -> Bytes.Bytes
hkdf salt info length =
    Crypto.hkdf { salt = salt, info = Bytes.Encode.encode (Bytes.Encode.string info), length = length }


zeros : Bytes.Bytes
zeros =
    bytesOf (List.repeat 32 0)


bytesOf : List Int -> Bytes.Bytes
bytesOf ints =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 ints))


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Bytes.Encode.encode (Bytes.Encode.sequence (List.map Bytes.Encode.bytes parts))


{-| `length` bytes at `offset`; callers check the bounds.
-}
slice : Int -> Int -> Bytes.Bytes -> Bytes.Bytes
slice offset length bytes =
    Bytes.Decode.decode (Bytes.Decode.map2 (\_ b -> b) (Bytes.Decode.bytes offset) (Bytes.Decode.bytes length)) bytes
        |> orEmpty


{-| For results that cannot be missing: AES with HKDF-derived keys, slices
within checked bounds.
-}
orEmpty : Maybe Bytes.Bytes -> Bytes.Bytes
orEmpty =
    Maybe.withDefault (bytesOf [])



-- MAYBE


combine : List (Maybe a) -> Maybe (List a)
combine =
    List.foldr (Maybe.map2 (::)) (Just [])


andMap : Maybe a -> Maybe (a -> b) -> Maybe b
andMap =
    Maybe.map2 (|>)


maybeAll : Maybe (Maybe a) -> Maybe (Maybe a)
maybeAll m =
    case m of
        Just Nothing ->
            Nothing

        Just (Just a) ->
            Just (Just a)

        Nothing ->
            Just Nothing


maybeToList : Maybe a -> List a
maybeToList =
    Maybe.withDefault [] << Maybe.map List.singleton
