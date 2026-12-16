module Settings exposing (Settings, config, decoder, default, encode)

{-| How the app talks to OpenAI, as the user set it.
-}

import Json.Decode as Decode
import Json.Encode as Encode
import OpenAI.Client


{-| `token` goes out as a bearer token, unless it's empty.
-}
type alias Settings =
    { token : String }


default : Settings
default =
    { token = "" }


{-| Requests go to the page's own origin: Vite (vite.config.ts) and Vercel
(vercel.json) pass them on to the server.
-}
config : Settings -> OpenAI.Client.Config
config { token } =
    { url = ""
    , key =
        if token == "" then
            Nothing

        else
            Just token
    }


encode : Settings -> Encode.Value
encode { token } =
    Encode.object [ ( "token", Encode.string token ) ]


decoder : Decode.Decoder Settings
decoder =
    Decode.map Settings (Decode.field "token" Decode.string)
