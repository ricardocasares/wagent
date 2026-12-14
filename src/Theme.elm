module Theme exposing (ColorScheme(..), Preference(..), all, fromString, resolve, toString)

{-| The scheme actually rendered. The OS reports one of these via
`prefers-color-scheme`.
-}


type ColorScheme
    = Light
    | Dark


{-| What the user picked: a fixed scheme, or follow the OS.
-}
type Preference
    = Fixed ColorScheme
    | System


all : List Preference
all =
    [ Fixed Light, Fixed Dark, System ]


resolve : ColorScheme -> Preference -> ColorScheme
resolve systemScheme preference =
    case preference of
        Fixed scheme ->
            scheme

        System ->
            systemScheme


toString : Preference -> String
toString preference =
    case preference of
        Fixed Light ->
            "Light"

        Fixed Dark ->
            "Dark"

        System ->
            "System"


fromString : String -> Maybe Preference
fromString string =
    case string of
        "Light" ->
            Just (Fixed Light)

        "Dark" ->
            Just (Fixed Dark)

        "System" ->
            Just System

        _ ->
            Nothing
