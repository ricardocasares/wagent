module WhatsApp.Presence exposing
    ( Presence(..)
    , parse, announce, subscribe, chatstate
    )

{-| Who is online and who is typing: `<presence>` (available, or unavailable
with when they were last seen) and `<chatstate>` (composing or paused), both
ways.

@docs Presence
@docs parse, announce, subscribe, chatstate

-}

import WhatsApp.BinaryNode as BinaryNode


{-| What we last heard from a contact. Typing implies online; pausing goes
back to online. `Unavailable` has the time they were last seen (seconds since
the epoch), unless they hide it.
-}
type Presence
    = Available
    | Composing
    | Unavailable (Maybe Int)


{-| The contact a `<presence>` or `<chatstate>` is about (the chat it came
from), and what it says.
-}
parse : BinaryNode.Node -> Maybe ( String, Presence )
parse node =
    let
        from =
            BinaryNode.attr "from" node
    in
    case node.tag of
        "presence" ->
            case BinaryNode.attr "type" node of
                Just "unavailable" ->
                    Maybe.map (\jid -> ( jid, Unavailable (BinaryNode.attr "last" node |> Maybe.andThen String.toInt) )) from

                Just "available" ->
                    Maybe.map (\jid -> ( jid, Available )) from

                Nothing ->
                    Maybe.map (\jid -> ( jid, Available )) from

                Just _ ->
                    Nothing

        "chatstate" ->
            case node.content of
                BinaryNode.Nodes (state :: _) ->
                    case state.tag of
                        "composing" ->
                            Maybe.map (\jid -> ( jid, Composing )) from

                        "paused" ->
                            Maybe.map (\jid -> ( jid, Available )) from

                        _ ->
                            Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


{-| Tells the server whether we are here (`available`) or away, under our push
name.
-}
announce : { available : Bool, name : String } -> BinaryNode.Node
announce { available, name } =
    { tag = "presence"
    , attrs =
        [ ( "name", String.replace "@" "" name )
        , ( "type"
          , if available then
                "available"

            else
                "unavailable"
          )
        ]
    , content = BinaryNode.Empty
    }


{-| Asks to hear about a contact's presence.
-}
subscribe : String -> BinaryNode.Node
subscribe jid =
    { tag = "presence", attrs = [ ( "type", "subscribe" ), ( "to", jid ) ], content = BinaryNode.Empty }


{-| Tells a chat we are typing, or stopped.
-}
chatstate : { from : String, to : String, composing : Bool } -> BinaryNode.Node
chatstate { from, to, composing } =
    { tag = "chatstate"
    , attrs = [ ( "from", from ), ( "to", to ) ]
    , content =
        BinaryNode.Nodes
            [ { tag =
                    if composing then
                        "composing"

                    else
                        "paused"
              , attrs = []
              , content = BinaryNode.Empty
              }
            ]
    }
