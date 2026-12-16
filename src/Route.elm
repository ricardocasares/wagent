module Route exposing (Route(..), fromUrl, href)

import Html exposing (Attribute)
import Html.Attributes
import Url
import Url.Parser as Parser


type Route
    = Home
    | About
    | OpenAI
    | Settings
    | NotFound


fromUrl : Url.Url -> Route
fromUrl url =
    Parser.parse parser url
        |> Maybe.withDefault NotFound


parser : Parser.Parser (Route -> a) a
parser =
    Parser.oneOf
        [ Parser.map Home Parser.top
        , Parser.map About (Parser.s "about")
        , Parser.map OpenAI (Parser.s "chat")
        , Parser.map Settings (Parser.s "settings")
        ]


href : Route -> Attribute msg
href route =
    Html.Attributes.href (toPath route)


toPath : Route -> String
toPath route =
    case route of
        Home ->
            "/"

        About ->
            "/about"

        OpenAI ->
            "/chat"

        Settings ->
            "/settings"

        NotFound ->
            "/404"
