module OpenAI.Models exposing (Kind(..), Model, decoder, list)

{-| The models a server offers (`GET /v1/models`).
-}

import Json.Decode as Decode
import OpenAI.Client as Client


type alias Model =
    { name : String
    , kind : Kind
    }


{-| What a model is for. The server doesn't say, so it comes from the name.
`Other` models make images, embeddings and so on.
-}
type Kind
    = Chat
    | Transcription
    | Speech
    | Other


list : Client.Config -> (Result Client.Error (List Model) -> msg) -> Cmd msg
list config toMsg =
    Client.get config "/v1/models" (Client.expectJson toMsg decoder)


{-| The newest first: servers list them in any order.
-}
decoder : Decode.Decoder (List Model)
decoder =
    Decode.field "data"
        (Decode.list
            (Decode.map2 Tuple.pair
                (Decode.field "created" Decode.int)
                (Decode.field "id" Decode.string)
            )
        )
        |> Decode.map
            (List.sortBy (Tuple.mapFirst negate)
                >> List.map (\( _, name ) -> { name = name, kind = kind name })
            )


kind : String -> Kind
kind name =
    let
        has =
            List.any (\part -> String.contains part name)
    in
    if has [ "transcribe", "whisper" ] then
        Transcription

    else if has [ "tts" ] then
        Speech

    else if has [ "image", "dall-e", "sora", "embedding", "moderation", "realtime", "audio" ] then
        Other

    else
        Chat
