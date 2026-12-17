module Token exposing (access, session)

{-| Stand-ins for what OpenAI hands out: an access token is a JWT whose
payload has the ChatGPT account and when it expires. Nothing checks the
signature.
-}

import Base64
import Bytes.Encode
import Json.Encode


{-| An access token for the account "account", expiring at `exp` (seconds since
the epoch).
-}
access : Int -> String
access exp =
    let
        part value =
            Bytes.Encode.encode (Bytes.Encode.string (Json.Encode.encode 0 value))
                |> Base64.fromBytes
                |> String.replace "+" "-"
                |> String.replace "/" "_"
                |> String.replace "=" ""
    in
    String.join "."
        [ part (Json.Encode.object [ ( "alg", Json.Encode.string "none" ) ])
        , part
            (Json.Encode.object
                [ ( "exp", Json.Encode.int exp )
                , ( "https://api.openai.com/auth", Json.Encode.object [ ( "chatgpt_account_id", Json.Encode.string "account" ) ] )
                ]
            )
        , "signature"
        ]


{-| A session as the app keeps it in local storage.
-}
session : Int -> String
session exp =
    Json.Encode.encode 0 (Json.Encode.object [ ( "access", Json.Encode.string (access exp) ), ( "refresh", Json.Encode.string "refresh-token" ) ])
