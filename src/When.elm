module When exposing (Clock, brief, day, sameDay, seen, stamp, time, today)

{-| Times as a chat shows them, relative to the reader's today. Moments are in
seconds since the epoch, as WhatsApp has them.
-}

import Time


type alias Clock =
    { zone : Time.Zone, now : Time.Posix }


{-| `09:05`
-}
time : Clock -> Int -> String
time { zone } seconds =
    two (Time.toHour zone (posix seconds)) ++ ":" ++ two (Time.toMinute zone (posix seconds))


{-| `Today`, `Yesterday`, the weekday within a week, else `3 Dec`, with the
year when it isn't this one.
-}
day : Clock -> Int -> String
day { zone, now } seconds =
    let
        moment =
            posix seconds

        year =
            Time.toYear zone moment
    in
    case number zone now - number zone moment of
        0 ->
            "Today"

        1 ->
            "Yesterday"

        ago ->
            if ago > 1 && ago < 7 then
                weekday (Time.toWeekday zone moment)

            else
                String.fromInt (Time.toDay zone moment)
                    ++ " "
                    ++ Tuple.second (month (Time.toMonth zone moment))
                    ++ (if year == Time.toYear zone now then
                            ""

                        else
                            " " ++ String.fromInt year
                       )


{-| The time if it was today, else the day: for lists.
-}
brief : Clock -> Int -> String
brief clock seconds =
    if number clock.zone clock.now == number clock.zone (posix seconds) then
        time clock seconds

    else
        day clock seconds


{-| `today at 09:05`, `3 Dec at 18:40`: to follow "last seen".
-}
seen : Clock -> Int -> String
seen clock seconds =
    (case day clock seconds of
        "Today" ->
            "today"

        "Yesterday" ->
            "yesterday"

        other ->
            other
    )
        ++ " at "
        ++ time clock seconds


{-| `2025-12-14 09:05`: sorts as text, and says the same on any day.
-}
stamp : Clock -> Int -> String
stamp clock seconds =
    date clock.zone (posix seconds) ++ " " ++ time clock seconds


{-| `Sunday 2025-12-14`
-}
today : Clock -> String
today clock =
    weekday (Time.toWeekday clock.zone clock.now) ++ " " ++ date clock.zone clock.now


date : Time.Zone -> Time.Posix -> String
date zone moment =
    String.join "-"
        [ String.fromInt (Time.toYear zone moment)
        , two (Tuple.first (month (Time.toMonth zone moment)))
        , two (Time.toDay zone moment)
        ]


sameDay : Clock -> Int -> Int -> Bool
sameDay { zone } a b =
    number zone (posix a) == number zone (posix b)


posix : Int -> Time.Posix
posix seconds =
    Time.millisToPosix (seconds * 1000)


two : Int -> String
two =
    String.fromInt >> String.padLeft 2 '0'


{-| Counts calendar days (the Julian day number), so that days can be
subtracted.
-}
number : Time.Zone -> Time.Posix -> Int
number zone moment =
    let
        m =
            Tuple.first (month (Time.toMonth zone moment))

        -- years start in March, which leaves the leap day last
        shift =
            (14 - m) // 12

        y =
            Time.toYear zone moment + 4800 - shift
    in
    Time.toDay zone moment + (153 * (m + 12 * shift - 3) + 2) // 5 + 365 * y + y // 4 - y // 100 + y // 400


month : Time.Month -> ( Int, String )
month which =
    case which of
        Time.Jan ->
            ( 1, "Jan" )

        Time.Feb ->
            ( 2, "Feb" )

        Time.Mar ->
            ( 3, "Mar" )

        Time.Apr ->
            ( 4, "Apr" )

        Time.May ->
            ( 5, "May" )

        Time.Jun ->
            ( 6, "Jun" )

        Time.Jul ->
            ( 7, "Jul" )

        Time.Aug ->
            ( 8, "Aug" )

        Time.Sep ->
            ( 9, "Sep" )

        Time.Oct ->
            ( 10, "Oct" )

        Time.Nov ->
            ( 11, "Nov" )

        Time.Dec ->
            ( 12, "Dec" )


weekday : Time.Weekday -> String
weekday which =
    case which of
        Time.Mon ->
            "Monday"

        Time.Tue ->
            "Tuesday"

        Time.Wed ->
            "Wednesday"

        Time.Thu ->
            "Thursday"

        Time.Fri ->
            "Friday"

        Time.Sat ->
            "Saturday"

        Time.Sun ->
            "Sunday"
