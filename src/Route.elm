module Route exposing (Route(..), fromUrl, href)

import Html exposing (Attribute)
import Html.Attributes
import Url
import Url.Parser as Parser


type Route
    = Home
    | About
    | Ollama
    | Decide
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
        , Parser.map Ollama (Parser.s "ollama")
        , Parser.map Decide (Parser.s "decide")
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

        Ollama ->
            "/ollama"

        Decide ->
            "/decide"

        NotFound ->
            "/404"
