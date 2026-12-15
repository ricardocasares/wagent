module WhenTest exposing (suite)

import Expect
import Test
import Time
import When


{-| Sunday 14 December 2025, 09:00 UTC.
-}
now : Int
now =
    1765702800


utc : When.Clock
utc =
    { zone = Time.utc, now = Time.millisToPosix (now * 1000) }


{-| Madrid: summer time ended on 26 October 2025 at 01:00 UTC.
-}
madrid : When.Clock
madrid =
    { utc | zone = Time.customZone 120 [ { start = 1761440400 // 60, offset = 60 } ] }


hours : Int -> Int
hours n =
    n * 3600


suite : Test.Test
suite =
    Test.describe "When"
        [ Test.test "days are calendar days, not 24 hours" <|
            \() ->
                List.map (\ago -> When.day utc (now - hours ago)) [ 0, 8, 10, 32, 34, 6 * 24, 7 * 24 ]
                    |> Expect.equal [ "Today", "Today", "Yesterday", "Yesterday", "Friday", "Monday", "7 Dec" ]
        , Test.test "a stamp is in the reader's zone" <|
            \() ->
                ( When.stamp madrid now, When.stamp madrid (now - hours 10), When.today madrid )
                    |> Expect.equal ( "2025-12-14 10:00", "2025-12-14 00:00", "Sunday 2025-12-14" )
        , Test.test "another year shows its number" <|
            \() -> When.day utc (now - hours (24 * 365)) |> Expect.equal "14 Dec 2024"
        , Test.test "what is still to come shows its date" <|
            \() -> When.day utc (now + hours 24) |> Expect.equal "15 Dec"
        , Test.test "a list shows the time today and the day before that" <|
            \() -> List.map (When.brief utc) [ now - hours 1, now - hours 24 ] |> Expect.equal [ "08:00", "Yesterday" ]
        , Test.test "last seen reads as a sentence" <|
            \() -> List.map (When.seen utc) [ now, now - hours 24, now - hours 48 ] |> Expect.equal [ "today at 09:00", "yesterday at 09:00", "Friday at 09:00" ]
        , Test.test "times follow the zone's offset at that moment" <|
            \() -> List.map (When.time madrid) [ now, 1753866000 ] |> Expect.equal [ "10:00", "11:00" ]
        , Test.test "midnight is the zone's" <|
            \() -> When.sameDay madrid (now + hours 13) (now + hours 14) |> Expect.equal False
        ]
