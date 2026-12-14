module WhatsApp.BinaryNode exposing (Content(..), Node, attr, child, children, decode, encode)

{-| WABinary, the XML-like stanza format WhatsApp speaks, and its wire codec.

A frame payload is a flag byte (bit `0x02`: the rest is zlib-compressed)
followed by a node written as a list `[size, tag, k1, v1, ..., content?]`.
Strings travel as single-byte tokens, dictionary tokens, packed digits or hex,
JIDs or raw UTF-8.

A port of robotina's `BinaryCodec.ts`; `encode` writes the same bytes.

-}

import Array
import Bitwise
import Bytes
import Bytes.Decode as Decode
import Bytes.Encode as Encode
import Dict
import Flate
import WhatsApp.BinaryNode.Tokens as Tokens


type alias Node =
    { tag : String
    , attrs : List ( String, String )
    , content : Content
    }


{-| `Nodes []` (an empty list on the wire) is not `Empty` (no content at
all). Decoding gives `Text` for content written as a token, packed digits or
hex, or a JID, and `Data` for raw bytes, including raw UTF-8 text.
-}
type Content
    = Empty
    | Nodes (List Node)
    | Text String
    | Data Bytes.Bytes



-- READ


{-| The value of an attribute.
-}
attr : String -> Node -> Maybe String
attr key node =
    List.filter (\( k, _ ) -> k == key) node.attrs
        |> List.head
        |> Maybe.map Tuple.second


{-| The first direct child with the given tag.
-}
child : String -> Node -> Maybe Node
child tag node =
    List.head (children tag node)


{-| Every direct child with the given tag, in document order.
-}
children : String -> Node -> List Node
children tag node =
    case node.content of
        Nodes nodes ->
            List.filter (\c -> c.tag == tag) nodes

        _ ->
            []



-- WIRE TAGS


listEmpty : Int
listEmpty =
    0


dictionary0 : Int
dictionary0 =
    236


interopJid : Int
interopJid =
    245


fbJid : Int
fbJid =
    246


adJid : Int
adJid =
    247


list8 : Int
list8 =
    248


list16 : Int
list16 =
    249


jidPair : Int
jidPair =
    250


hex8 : Int
hex8 =
    251


binary8 : Int
binary8 =
    252


binary20 : Int
binary20 =
    253


binary32 : Int
binary32 =
    254


nibble8 : Int
nibble8 =
    255


singleTokens : Array.Array String
singleTokens =
    Array.fromList Tokens.single


doubleTokens : Array.Array (Array.Array String)
doubleTokens =
    Array.fromList (List.map Array.fromList Tokens.double)


tokenEncoders : Dict.Dict String Encode.Encoder
tokenEncoders =
    let
        singles =
            List.indexedMap (\i token -> ( token, Encode.unsignedInt8 i )) Tokens.single

        doubles =
            List.indexedMap
                (\dict tokens ->
                    List.indexedMap
                        (\i token -> ( token, Encode.sequence [ Encode.unsignedInt8 (dictionary0 + dict), Encode.unsignedInt8 i ] ))
                        tokens
                )
                Tokens.double
    in
    Dict.fromList (List.drop 1 singles ++ List.concat doubles)



-- ENCODE


{-| A frame payload: the `0x00` (uncompressed) flag byte, then the node.

The format cannot hold an empty tag, a list of more than 65535 items or a blob
of 4 GiB or more; such nodes give bytes that do not decode.

-}
encode : Node -> Bytes.Bytes
encode node =
    Encode.encode (Encode.sequence [ Encode.unsignedInt8 0, encodeNode node ])


encodeNode : Node -> Encode.Encoder
encodeNode { tag, attrs, content } =
    let
        ( size, body ) =
            case content of
                Empty ->
                    ( 0, [] )

                Nodes nodes ->
                    ( 1, listStart (List.length nodes) :: List.map encodeNode nodes )

                Text text ->
                    ( 1, [ string text ] )

                Data bytes ->
                    ( 1, [ byteLength (Bytes.width bytes), Encode.bytes bytes ] )
    in
    Encode.sequence
        (listStart (2 * List.length attrs + 1 + size)
            :: string tag
            :: List.concatMap (\( k, v ) -> [ string k, string v ]) attrs
            ++ body
        )


listStart : Int -> Encode.Encoder
listStart size =
    if size == 0 then
        Encode.unsignedInt8 listEmpty

    else if size < 256 then
        Encode.sequence [ Encode.unsignedInt8 list8, Encode.unsignedInt8 size ]

    else
        Encode.sequence [ Encode.unsignedInt8 list16, Encode.unsignedInt16 Bytes.BE size ]


byteLength : Int -> Encode.Encoder
byteLength length =
    if length >= 0x00100000 then
        Encode.sequence [ Encode.unsignedInt8 binary32, Encode.unsignedInt32 Bytes.BE length ]

    else if length >= 256 then
        Encode.sequence
            [ Encode.unsignedInt8 binary20
            , Encode.unsignedInt8 (Bitwise.shiftRightZfBy 16 length)
            , Encode.unsignedInt16 Bytes.BE (Bitwise.and length 0xFFFF)
            ]

    else
        Encode.sequence [ Encode.unsignedInt8 binary8, Encode.unsignedInt8 length ]


{-| The most compact form first: token, packed digits, packed hex, JID, and
finally raw UTF-8.
-}
string : String -> Encode.Encoder
string text =
    case Dict.get text tokenEncoders of
        Just token ->
            token

        Nothing ->
            if packable isNibble text then
                packed nibble8 nibbleValue text

            else if packable isHex text then
                packed hex8 hexValue text

            else
                case jid text of
                    Just encoder ->
                        encoder

                    Nothing ->
                        Encode.sequence [ byteLength (Encode.getStringWidth text), Encode.string text ]


packable : (Char -> Bool) -> String -> Bool
packable allowed text =
    text /= "" && String.length text <= 127 && String.all allowed text


isNibble : Char -> Bool
isNibble c =
    Char.isDigit c || c == '-' || c == '.'


isHex : Char -> Bool
isHex c =
    Char.isDigit c || (c >= 'A' && c <= 'F')


{-| `0`-`9` are 0-9, `-` is 10 and `.` is 11.
-}
nibbleValue : Char -> Int
nibbleValue c =
    case c of
        '-' ->
            10

        '.' ->
            11

        _ ->
            Char.toCode c - 0x30


hexValue : Char -> Int
hexValue c =
    if c >= 'A' then
        Char.toCode c - 0x41 + 10

    else
        Char.toCode c - 0x30


{-| Two values per byte; an odd length sets the header's high bit and pads the
last byte with 15.
-}
packed : Int -> (Char -> Int) -> String -> Encode.Encoder
packed tag value text =
    let
        length =
            String.length text

        pairs values =
            case values of
                high :: low :: rest ->
                    Encode.unsignedInt8 (high * 16 + low) :: pairs rest

                [ high ] ->
                    [ Encode.unsignedInt8 (high * 16 + 15) ]

                [] ->
                    []
    in
    Encode.sequence
        (Encode.unsignedInt8 tag
            :: Encode.unsignedInt8
                ((length + 1)
                    // 2
                    + (if modBy 2 length == 1 then
                        0x80

                       else
                        0
                      )
                )
            :: pairs (List.map value (String.toList text))
        )


{-| `user[_agent][:device]@server`. With a device it is an AD\_JID, which keeps
only the domain type (from the server, else the agent) and drops the server;
without one it is a JID pair, which drops the agent. A device or domain type
above 255 does not fit an AD\_JID and leaves the text raw.
-}
jid : String -> Maybe Encode.Encoder
jid text =
    case String.indexes "@" text of
        at :: _ ->
            let
                left =
                    String.left at text

                server =
                    String.dropLeft (at + 1) text

                userEnd =
                    List.minimum (String.indexes ":" left ++ String.indexes "_" left)
                        |> Maybe.withDefault (String.length left)

                user =
                    String.left userEnd left
            in
            if server == "" then
                Nothing

            else
                jidSuffix (String.dropLeft userEnd left)
                    |> Maybe.andThen (encodeJid user server)

        [] ->
            Nothing


jidSuffix : String -> Maybe ( Maybe Int, Maybe Int )
jidSuffix suffix =
    case String.uncons suffix of
        Just ( '_', rest ) ->
            case String.split ":" rest of
                [ agent ] ->
                    Maybe.map (\a -> ( Just a, Nothing )) (digits agent)

                [ agent, device ] ->
                    Maybe.map2 (\a d -> ( Just a, Just d )) (digits agent) (digits device)

                _ ->
                    Nothing

        Just ( ':', rest ) ->
            Maybe.map (\d -> ( Nothing, Just d )) (digits rest)

        Just _ ->
            Nothing

        Nothing ->
            Just ( Nothing, Nothing )


digits : String -> Maybe Int
digits text =
    if text /= "" && String.all Char.isDigit text then
        String.toInt text

    else
        Nothing


encodeJid : String -> String -> ( Maybe Int, Maybe Int ) -> Maybe Encode.Encoder
encodeJid user server ( agent, device ) =
    let
        domainType =
            case server of
                "lid" ->
                    1

                "hosted" ->
                    128

                "hosted.lid" ->
                    129

                _ ->
                    Maybe.withDefault 0 agent
    in
    case device of
        Just d ->
            if d <= 255 && domainType <= 255 then
                Just (Encode.sequence [ Encode.unsignedInt8 adJid, Encode.unsignedInt8 domainType, Encode.unsignedInt8 d, string user ])

            else
                Nothing

        Nothing ->
            Just
                (Encode.sequence
                    [ Encode.unsignedInt8 jidPair
                    , if user == "" then
                        Encode.unsignedInt8 listEmpty

                      else
                        string user
                    , string server
                    ]
                )



-- DECODE


{-| A frame payload. Bytes after the node are ignored.
-}
decode : Bytes.Bytes -> Result String Node
decode frame =
    case Decode.decode Decode.unsignedInt8 frame of
        Nothing ->
            Err "empty frame"

        Just flag ->
            if Bitwise.and flag 0x02 == 0 then
                decodeAt frame 1

            else
                case Decode.decode (Decode.bytes 1 |> Decode.andThen (\_ -> Decode.bytes (Bytes.width frame - 1))) frame |> Maybe.andThen Flate.inflateZlib of
                    Just inflated ->
                        decodeAt inflated 0

                    Nothing ->
                        Err "inflate failed"


{-| Every decoder below gets the whole frame and its absolute position in it,
and returns the position after what it read: an INTEROP\_JID's server is
optional, which needs a look ahead that can back out.
-}
decodeAt : Bytes.Bytes -> Int -> Result String Node
decodeAt frame start =
    Decode.decode (Decode.bytes start |> Decode.andThen (\_ -> readNode frame 0 start)) frame
        |> Maybe.map Tuple.first
        |> Result.fromMaybe "invalid binary node"


type alias Step a =
    Decode.Decoder ( a, Int )


byte : Int -> Step Int
byte pos =
    Decode.map (\b -> ( b, pos + 1 )) Decode.unsignedInt8


uint16 : Int -> Step Int
uint16 pos =
    Decode.map (\n -> ( n, pos + 2 )) (Decode.unsignedInt16 Bytes.BE)


readNode : Bytes.Bytes -> Int -> Int -> Step Node
readNode frame depth pos =
    byte pos
        |> Decode.andThen (\( tag, p ) -> listSize tag p)
        |> Decode.andThen
            (\( size, p1 ) ->
                readString frame p1
                    |> Decode.andThen
                        (\( tag, p2 ) ->
                            if size == 0 || tag == "" then
                                Decode.fail

                            else
                                readAttributes frame ((size - 1) // 2) p2
                                    |> Decode.andThen
                                        (\( attrs, p3 ) ->
                                            if modBy 2 size == 1 then
                                                Decode.succeed ( Node tag attrs Empty, p3 )

                                            else
                                                Decode.map (Tuple.mapFirst (Node tag attrs)) (readContent frame depth p3)
                                        )
                        )
            )


isList : Int -> Bool
isList tag =
    tag == listEmpty || tag == list8 || tag == list16


listSize : Int -> Int -> Step Int
listSize tag pos =
    if tag == listEmpty then
        Decode.succeed ( 0, pos )

    else if tag == list8 then
        byte pos

    else if tag == list16 then
        uint16 pos

    else
        Decode.fail


{-| A repeated key keeps its first position and its last value.
-}
readAttributes : Bytes.Bytes -> Int -> Int -> Step (List ( String, String ))
readAttributes frame count start =
    let
        set key value acc =
            if List.any (\( k, _ ) -> k == key) acc then
                List.map
                    (\( k, v ) ->
                        if k == key then
                            ( k, value )

                        else
                            ( k, v )
                    )
                    acc

            else
                ( key, value ) :: acc
    in
    Decode.loop ( count, start, [] )
        (\( n, pos, acc ) ->
            if n == 0 then
                Decode.succeed (Decode.Done ( List.reverse acc, pos ))

            else
                readString frame pos
                    |> Decode.andThen
                        (\( key, p ) ->
                            Decode.map (\( value, p2 ) -> Decode.Loop ( n - 1, p2, set key value acc )) (readString frame p)
                        )
        )


{-| Real stanzas nest a handful of levels; the limit only stops a hostile
frame.
-}
maxDepth : Int
maxDepth =
    128


readContent : Bytes.Bytes -> Int -> Int -> Step Content
readContent frame depth pos =
    byte pos
        |> Decode.andThen
            (\( tag, p ) ->
                if isList tag then
                    if depth >= maxDepth then
                        Decode.fail

                    else
                        listSize tag p
                            |> Decode.andThen (\( size, p1 ) -> readNodes frame (depth + 1) size p1)
                            |> Decode.map (Tuple.mapFirst Nodes)

                else if isBinary tag then
                    blobLength tag p
                        |> Decode.andThen (\( length, p1 ) -> Decode.map (\blob -> ( Data blob, p1 + length )) (Decode.bytes length))

                else
                    Decode.map (Tuple.mapFirst Text) (readStringWith frame tag p)
            )


readNodes : Bytes.Bytes -> Int -> Int -> Int -> Step (List Node)
readNodes frame depth count start =
    Decode.loop ( count, start, [] )
        (\( n, pos, acc ) ->
            if n == 0 then
                Decode.succeed (Decode.Done ( List.reverse acc, pos ))

            else
                Decode.map (\( item, p ) -> Decode.Loop ( n - 1, p, item :: acc )) (readNode frame depth pos)
        )


isBinary : Int -> Bool
isBinary tag =
    tag == binary8 || tag == binary20 || tag == binary32


blobLength : Int -> Int -> Step Int
blobLength tag pos =
    if tag == binary8 then
        byte pos

    else if tag == binary20 then
        Decode.map2 (\high low -> ( Bitwise.and high 0x0F * 0x00010000 + low, pos + 3 ))
            Decode.unsignedInt8
            (Decode.unsignedInt16 Bytes.BE)

    else
        Decode.map (\length -> ( length, pos + 4 )) (Decode.unsignedInt32 Bytes.BE)


readString : Bytes.Bytes -> Int -> Step String
readString frame pos =
    byte pos |> Decode.andThen (\( tag, p ) -> readStringWith frame tag p)


readStringWith : Bytes.Bytes -> Int -> Int -> Step String
readStringWith frame tag pos =
    if tag >= 1 && tag < Array.length singleTokens then
        Decode.succeed ( Array.get tag singleTokens |> Maybe.withDefault "", pos )

    else if tag >= dictionary0 && tag < dictionary0 + 4 then
        byte pos
            |> Decode.andThen
                (\( index, p ) ->
                    case Array.get (tag - dictionary0) doubleTokens |> Maybe.andThen (Array.get index) of
                        Just token ->
                            Decode.succeed ( token, p )

                        Nothing ->
                            Decode.fail
                )

    else if tag == listEmpty then
        Decode.succeed ( "", pos )

    else if isBinary tag then
        blobLength tag pos
            |> Decode.andThen (\( length, p ) -> Decode.map (\text -> ( text, p + length )) (utf8 length))

    else if tag == jidPair then
        readString frame pos
            |> Decode.andThen
                (\( user, p1 ) ->
                    readString frame p1
                        |> Decode.andThen
                            (\( server, p2 ) ->
                                if server == "" then
                                    Decode.fail

                                else
                                    Decode.succeed ( user ++ "@" ++ server, p2 )
                            )
                )

    else if tag == adJid then
        Decode.map3
            (\domainType device ( user, p ) ->
                ( user
                    ++ (if device == 0 then
                            ""

                        else
                            ":" ++ String.fromInt device
                       )
                    ++ "@"
                    ++ adServer domainType
                , p
                )
            )
            Decode.unsignedInt8
            Decode.unsignedInt8
            (readString frame (pos + 2))

    else if tag == fbJid then
        readString frame pos
            |> Decode.andThen
                (\( user, p1 ) ->
                    Decode.map2
                        (\device ( server, p2 ) -> ( user ++ ":" ++ String.fromInt device ++ "@" ++ server, p2 ))
                        (Decode.unsignedInt16 Bytes.BE)
                        (readString frame (p1 + 2))
                )

    else if tag == interopJid then
        readString frame pos
            |> Decode.andThen
                (\( user, p1 ) ->
                    Decode.map2 Tuple.pair (Decode.unsignedInt16 Bytes.BE) (Decode.unsignedInt16 Bytes.BE)
                        |> Decode.andThen
                            (\( device, integrator ) ->
                                let
                                    p2 =
                                        p1 + 4

                                    jidOn server =
                                        String.fromInt integrator ++ "-" ++ user ++ ":" ++ String.fromInt device ++ "@" ++ server
                                in
                                -- The server is optional: when it cannot be read, nothing is consumed.
                                case Decode.decode (Decode.bytes p2 |> Decode.andThen (\_ -> readString frame p2)) frame of
                                    Just ( server, p3 ) ->
                                        Decode.map (\_ -> ( jidOn server, p3 )) (Decode.bytes (p3 - p2))

                                    Nothing ->
                                        Decode.succeed ( jidOn "interop", p2 )
                            )
                )

    else if tag == hex8 then
        unpack hexDigit pos

    else if tag == nibble8 then
        unpack nibbleDigit pos

    else
        Decode.fail


adServer : Int -> String
adServer domainType =
    case domainType of
        1 ->
            "lid"

        128 ->
            "hosted"

        129 ->
            "hosted.lid"

        _ ->
            "s.whatsapp.net"


{-| A padding nibble (15) reads as `\u{0000}`; the header's high bit drops the
last character.
-}
nibbleDigit : Int -> Maybe Char
nibbleDigit value =
    if value < 10 then
        Just (Char.fromCode (0x30 + value))

    else
        case value of
            10 ->
                Just '-'

            11 ->
                Just '.'

            15 ->
                Just '\u{0000}'

            _ ->
                Nothing


hexDigit : Int -> Maybe Char
hexDigit value =
    Just
        (Char.fromCode
            (if value < 10 then
                0x30 + value

             else
                0x41 + value - 10
            )
        )


unpack : (Int -> Maybe Char) -> Int -> Step String
unpack digit pos =
    byte pos
        |> Decode.andThen
            (\( header, p ) ->
                let
                    length =
                        Bitwise.and header 0x7F

                    finish chars =
                        String.fromList (List.reverse chars)
                            |> (if header >= 0x80 then
                                    String.dropRight 1

                                else
                                    identity
                               )
                in
                Decode.loop ( length, [] )
                    (\( n, chars ) ->
                        if n == 0 then
                            Decode.succeed (Decode.Done ( finish chars, p + length ))

                        else
                            Decode.unsignedInt8
                                |> Decode.andThen
                                    (\b ->
                                        case ( digit (Bitwise.shiftRightZfBy 4 b), digit (Bitwise.and b 0x0F) ) of
                                            ( Just high, Just low ) ->
                                                Decode.succeed (Decode.Loop ( n - 1, low :: high :: chars ))

                                            _ ->
                                                Decode.fail
                                    )
                    )
            )



-- UTF-8


type alias Utf8 =
    { needed : Int
    , point : Int
    , lower : Int
    , upper : Int
    , chars : List Char
    }


{-| UTF-8 the way `TextDecoder` reads it: each malformed sequence becomes
U+FFFD and a leading byte order mark is kept.
-}
utf8 : Int -> Decode.Decoder String
utf8 length =
    Decode.loop ( length, ready [] )
        (\( n, state ) ->
            if n == 0 then
                Decode.succeed
                    (Decode.Done
                        (String.fromList
                            (List.reverse
                                (if state.needed > 0 then
                                    '�' :: state.chars

                                 else
                                    state.chars
                                )
                            )
                        )
                    )

            else
                Decode.map (\b -> Decode.Loop ( n - 1, utf8Step b state )) Decode.unsignedInt8
        )


utf8Step : Int -> Utf8 -> Utf8
utf8Step b state =
    if state.needed == 0 then
        lead state.chars b

    else if b < state.lower || b > state.upper then
        lead ('�' :: state.chars) b

    else if state.needed == 1 then
        ready (Char.fromCode (state.point * 64 + Bitwise.and b 0x3F) :: state.chars)

    else
        { needed = state.needed - 1, point = state.point * 64 + Bitwise.and b 0x3F, lower = 0x80, upper = 0xBF, chars = state.chars }


{-| Waiting for a leading byte.
-}
ready : List Char -> Utf8
ready chars =
    { needed = 0, point = 0, lower = 0x80, upper = 0xBF, chars = chars }


lead : List Char -> Int -> Utf8
lead chars b =
    let
        start =
            ready chars
    in
    if b < 0x80 then
        { start | chars = Char.fromCode b :: chars }

    else if b >= 0xC2 && b <= 0xDF then
        { start | needed = 1, point = b - 0xC0 }

    else if b >= 0xE0 && b <= 0xEF then
        { start
            | needed = 2
            , point = b - 0xE0
            , lower =
                if b == 0xE0 then
                    0xA0

                else
                    0x80
            , upper =
                if b == 0xED then
                    0x9F

                else
                    0xBF
        }

    else if b >= 0xF0 && b <= 0xF4 then
        { start
            | needed = 3
            , point = b - 0xF0
            , lower =
                if b == 0xF0 then
                    0x90

                else
                    0x80
            , upper =
                if b == 0xF4 then
                    0x8F

                else
                    0xBF
        }

    else
        { start | chars = '�' :: chars }
