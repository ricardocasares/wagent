module LanguageModel exposing
    ( Availability(..)
    , Message(..), Answer, Call, nothing
    , Request, Tool, Turn, Role(..), Part(..), turns
    )

{-| The model built into Chrome, through its Prompt API (`LanguageModel` in
JavaScript). `main.ts` makes the calls; this is what goes in and comes out.

Each request is a session of its own with the whole conversation in it. When
that no longer fits, Chrome forgets the oldest messages, never the system prompt.


# Availability

@docs Availability


# Conversation

@docs Message, Answer, Call, nothing


# Wire

@docs Request, Tool, Turn, Role, Part, turns

-}

import Bytes
import Json.Decode as Decode
import Json.Encode as Encode


{-| Whether there is a model to ask: not in this browser (`Unsupported`), not
with tools, which are behind a flag (`Toolless`), not on this device
(`Unavailable`), or once it's downloaded.
-}
type Availability
    = Unsupported
    | Toolless
    | Unavailable
    | Downloadable
    | Available


{-| What the user says may carry images, and what tools return also sound (raw
bytes of files the browser can decode). The `ToolResult`s after an `Assistant`
answer its calls, in their order.
-}
type Message
    = User { content : String, images : List Bytes.Bytes }
    | Assistant Answer
    | ToolResult { name : String, content : String, images : List Bytes.Bytes, audio : Maybe Bytes.Bytes }


{-| What the assistant said. `calls` is empty when it called no tools.
-}
type alias Answer =
    { content : String
    , calls : List Call
    }


{-| `arguments` is what the model wrote for the tool's `parameters` schema,
unchecked.
-}
type alias Call =
    { id : String
    , name : String
    , arguments : Decode.Value
    }


{-| An answer that has yet to start.
-}
nothing : Answer
nothing =
    { content = "", calls = [] }


{-| Ask for what comes after the last of `messages`. `id` is the caller's, to
tell replies apart.
-}
type alias Request =
    { id : String
    , system : String
    , tools : List Tool
    , messages : List Turn
    }


{-| A function the model may call. `parameters` is a JSON schema.
-}
type alias Tool =
    { name : String
    , description : String
    , parameters : Encode.Value
    }


type alias Turn =
    { role : Role, content : List Part }


type Role
    = TheUser
    | TheAssistant


type Part
    = Text String
    | Image Bytes.Bytes
    | Audio Bytes.Bytes
    | ToolCall Call
    | ToolResponse { id : String, name : String, content : String }


{-| The conversation as Chrome takes it. Each tool result names the call it
answers. Tools can only return text, and nothing may come between the results
of one turn, so their files follow in a message of the user's.
-}
turns : List Message -> List Turn
turns messages =
    let
        shown files =
            if List.isEmpty files then
                []

            else
                [ { role = TheUser, content = Text "The files the tools returned:" :: files } ]

        next message { calls, files, done } =
            case message of
                ToolResult result ->
                    { calls = List.drop 1 calls
                    , files = files ++ List.map Image result.images ++ List.filterMap (Maybe.map Audio) [ result.audio ]
                    , done =
                        { role = TheUser
                        , content = [ ToolResponse { id = List.head calls |> Maybe.map .id |> Maybe.withDefault "", name = result.name, content = result.content } ]
                        }
                            :: done
                    }

                User said ->
                    { calls = []
                    , files = []
                    , done = { role = TheUser, content = Text said.content :: List.map Image said.images } :: shown files ++ done
                    }

                Assistant answer ->
                    { calls = answer.calls
                    , files = []
                    , done =
                        { role = TheAssistant
                        , content =
                            (if String.isEmpty answer.content then
                                []

                             else
                                [ Text answer.content ]
                            )
                                ++ List.map ToolCall answer.calls
                        }
                            :: shown files
                            ++ done
                    }

        end =
            List.foldl next { calls = [], files = [], done = [] } messages
    in
    List.reverse (shown end.files ++ end.done)
