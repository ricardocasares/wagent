module Ollama.Models exposing (Capability(..), Model, decoder, list)

{-| The models a server has pulled (`GET /api/tags`).
-}

import Json.Decode as Decode
import Ollama.Client as Client


{-| `size` is in bytes. `capabilities` is empty when the server doesn't report
them (older servers).
-}
type alias Model =
    { name : String
    , size : Int
    , capabilities : List Capability
    }


type Capability
    = Completion
    | Tools
    | Thinking
    | Vision
    | Embedding
    | Decision
    | Other String


list : Client.Config -> (Result Client.Error (List Model) -> msg) -> Cmd msg
list config toMsg =
    Client.get config "/api/tags" (Client.expectJson toMsg decoder)


decoder : Decode.Decoder (List Model)
decoder =
    Decode.field "models"
        (Decode.list
            (Decode.map3 Model
                (Decode.field "name" Decode.string)
                (Decode.field "size" Decode.int)
                (Decode.oneOf
                    [ Decode.field "capabilities" (Decode.nullable (Decode.list (Decode.map capability Decode.string)))
                        |> Decode.map (Maybe.withDefault [])
                    , Decode.succeed []
                    ]
                )
            )
        )


capability : String -> Capability
capability name =
    case name of
        "completion" ->
            Completion

        "tools" ->
            Tools

        "thinking" ->
            Thinking

        "vision" ->
            Vision

        "embedding" ->
            Embedding

        "decision" ->
            Decision

        _ ->
            Other name
