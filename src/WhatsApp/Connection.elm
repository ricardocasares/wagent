module WhatsApp.Connection exposing
    ( Connection, Failure(..)
    , start, opened, received, send, failure
    )

{-| The transport of one WebSocket session with WhatsApp's chat gateway, as a
pure state machine: the Noise handshake, framing, and the encrypted stream of
binary nodes.

@docs Connection, Failure
@docs start, opened, received, send, failure

-}

import Bytes
import Bytes.Decode as Decode
import Bytes.Encode as Encode
import WhatsApp.BinaryNode as BinaryNode
import WhatsApp.Creds as Creds
import WhatsApp.Noise as Noise


type Connection
    = Opening Handshake
    | AwaitingServerHello Handshake Bytes.Bytes
    | Open { transport : Noise.Transport, buffer : Bytes.Bytes }
    | Failed Failure


{-| The handshake and what we prove in it: our static noise key and the
client payload (registration or login); `root` is the key the server's
certificate chain must lead back to.
-}
type alias Handshake =
    { noise : Noise.Handshake, static : Creds.KeyPair, payload : Bytes.Bytes, root : Bytes.Bytes }


type Failure
    = HandshakeFailed Noise.Error
    | BadFrame String


{-| A connection that will run the handshake once the socket opens.
`ephemeral` is a fresh key pair for this connection only.
-}
start : { static : Creds.KeyPair, payload : Bytes.Bytes, root : Bytes.Bytes } -> Creds.KeyPair -> Connection
start { static, payload, root } ephemeral =
    Opening { noise = Noise.start ephemeral, static = static, payload = payload, root = root }


{-| The socket opened: send the intro header and the client hello.
-}
opened : Connection -> ( Connection, List Bytes.Bytes )
opened connection =
    case connection of
        Opening handshake ->
            ( AwaitingServerHello handshake empty
            , [ concat [ Noise.header, frame (Noise.clientHello handshake.noise) ] ]
            )

        _ ->
            ( connection, [] )


{-| Bytes arrived on the socket: what to send back (the client finish) and the
nodes that arrived.
-}
received : Bytes.Bytes -> Connection -> ( Connection, { send : List Bytes.Bytes, nodes : List BinaryNode.Node } )
received data connection =
    case connection of
        AwaitingServerHello handshake buffer ->
            case frames (concat [ buffer, data ]) of
                ( serverHello :: rest, remainder ) ->
                    case Noise.finish { static = handshake.static, payload = handshake.payload, root = handshake.root } serverHello handshake.noise of
                        Ok ( clientFinish, transport ) ->
                            decryptAll rest { transport = transport, buffer = remainder } [ frame clientFinish ]

                        Err error ->
                            ( Failed (HandshakeFailed error), { send = [], nodes = [] } )

                ( [], remainder ) ->
                    ( AwaitingServerHello handshake remainder, { send = [], nodes = [] } )

        Open open ->
            let
                ( complete, remainder ) =
                    frames (concat [ open.buffer, data ])
            in
            decryptAll complete { open | buffer = remainder } []

        _ ->
            ( connection, { send = [], nodes = [] } )


decryptAll : List Bytes.Bytes -> { transport : Noise.Transport, buffer : Bytes.Bytes } -> List Bytes.Bytes -> ( Connection, { send : List Bytes.Bytes, nodes : List BinaryNode.Node } )
decryptAll encrypted open sends =
    let
        step ciphertext acc =
            case acc of
                Ok ( transport, nodes ) ->
                    case Noise.decrypt ciphertext transport of
                        Just ( plaintext, next ) ->
                            case BinaryNode.decode plaintext of
                                Ok node ->
                                    Ok ( next, node :: nodes )

                                Err error ->
                                    Err error

                        Nothing ->
                            Err "cannot decrypt frame"

                Err _ ->
                    acc
    in
    case List.foldl step (Ok ( open.transport, [] )) encrypted of
        Ok ( transport, nodes ) ->
            ( Open { open | transport = transport }, { send = sends, nodes = List.reverse nodes } )

        Err error ->
            ( Failed (BadFrame error), { send = sends, nodes = [] } )


{-| Encrypts a node into a frame to send.
-}
send : BinaryNode.Node -> Connection -> ( Connection, List Bytes.Bytes )
send node connection =
    case connection of
        Open open ->
            case Noise.encrypt (BinaryNode.encode node) open.transport of
                Just ( ciphertext, transport ) ->
                    ( Open { open | transport = transport }, [ frame ciphertext ] )

                Nothing ->
                    ( Failed (BadFrame "cannot encrypt frame"), [] )

        _ ->
            ( connection, [] )


failure : Connection -> Maybe Failure
failure connection =
    case connection of
        Failed f ->
            Just f

        _ ->
            Nothing



-- FRAMES


{-| A 3-byte big-endian length, then the payload.
-}
frame : Bytes.Bytes -> Bytes.Bytes
frame payload =
    concat [ lengthPrefix (Bytes.width payload), payload ]


{-| Splits a buffer into complete frames and what is left over.
-}
frames : Bytes.Bytes -> ( List Bytes.Bytes, Bytes.Bytes )
frames buffer =
    let
        step ( remaining, acc ) =
            if remaining < 3 then
                Decode.map (\rest -> Decode.Done ( List.reverse acc, rest )) (Decode.bytes remaining)

            else
                Decode.map2 (\high low -> high * 65536 + low) Decode.unsignedInt8 (Decode.unsignedInt16 Bytes.BE)
                    |> Decode.andThen
                        (\length ->
                            if remaining - 3 >= length then
                                Decode.map (\f -> Decode.Loop ( remaining - 3 - length, f :: acc )) (Decode.bytes length)

                            else
                                Decode.map
                                    (\rest -> Decode.Done ( List.reverse acc, concat [ lengthPrefix length, rest ] ))
                                    (Decode.bytes (remaining - 3))
                        )
    in
    Decode.decode (Decode.loop ( Bytes.width buffer, [] ) step) buffer
        |> Maybe.withDefault ( [], buffer )


lengthPrefix : Int -> Bytes.Bytes
lengthPrefix n =
    Encode.encode (Encode.sequence [ Encode.unsignedInt8 (n // 65536), Encode.unsignedInt16 Bytes.BE (modBy 65536 n) ])


empty : Bytes.Bytes
empty =
    concat []


concat : List Bytes.Bytes -> Bytes.Bytes
concat parts =
    Encode.encode (Encode.sequence (List.map Encode.bytes parts))
