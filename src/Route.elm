module Route exposing (Route(..), fromUrl, href, toPath)

import Html exposing (Attribute)
import Html.Attributes
import Url
import Url.Parser as Parser


type Route
    = Home
    | About
    | Assistant
    | NotFound


{-| Pages live in the fragment (`#/chat`), so the app works under any path of a static host.
-}
fromUrl : Url.Url -> Route
fromUrl url =
    Parser.parse parser { url | path = Maybe.withDefault "/" url.fragment }
        |> Maybe.withDefault NotFound


parser : Parser.Parser (Route -> a) a
parser =
    Parser.oneOf
        [ Parser.map Home Parser.top
        , Parser.map About (Parser.s "about")
        , Parser.map Assistant (Parser.s "chat")
        ]


href : Route -> Attribute msg
href route =
    Html.Attributes.href (toPath route)


toPath : Route -> String
toPath route =
    case route of
        Home ->
            "#/"

        About ->
            "#/about"

        Assistant ->
            "#/chat"

        NotFound ->
            "#/404"
