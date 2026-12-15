module Ollama.Models exposing (Capability(..), Model, decoder, list)

{-| The models a server has pulled (`GET /api/tags`).
-}

import Json.Decode as Decode
import Ollama.Client as Client


{-| `size` is in bytes. `capabilities` is empty when the server doesn't report
them (older servers). A `remote` model runs elsewhere (Ollama's cloud): the
server passes the conversation on.
-}
type alias Model =
    { name : String
    , size : Int
    , capabilities : List Capability
    , remote : Bool
    }


type Capability
    = Completion
    | Tools
    | Thinking
    | Vision
    | Audio
    | Speech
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
            (Decode.map4 Model
                (Decode.field "name" Decode.string)
                (Decode.field "size" Decode.int)
                (Decode.oneOf
                    [ Decode.field "capabilities" (Decode.nullable (Decode.list (Decode.map capability Decode.string)))
                        |> Decode.map (Maybe.withDefault [])
                    , Decode.succeed []
                    ]
                )
                (Decode.maybe (Decode.field "remote_host" Decode.string) |> Decode.map (\host -> Maybe.withDefault "" host /= ""))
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

        "audio" ->
            Audio

        "speech" ->
            Speech

        "embedding" ->
            Embedding

        "decision" ->
            Decision

        _ ->
            Other name
