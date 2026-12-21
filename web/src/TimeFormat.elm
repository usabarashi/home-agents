module TimeFormat exposing (displayCompactTimestamp, displayTimestamp, formatCompactTimestamp, formatTimestamp, normalizeSortTimestamp, normalizeTimestamp)

import Char
import Time


formatTimestamp : Time.Zone -> String -> String
formatTimestamp zone value =
    formatTimestampWithSeconds True zone value


formatCompactTimestamp : Time.Zone -> String -> String
formatCompactTimestamp zone value =
    formatTimestampWithSeconds False zone value


displayTimestamp : Maybe Time.Zone -> String -> String
displayTimestamp maybeZone value =
    case maybeZone of
        Just zone ->
            formatTimestamp zone value

        Nothing ->
            value


displayCompactTimestamp : Maybe Time.Zone -> String -> String
displayCompactTimestamp maybeZone value =
    case maybeZone of
        Just zone ->
            formatCompactTimestamp zone value

        Nothing ->
            legacyDisplayTimestamp value


legacyDisplayTimestamp : String -> String
legacyDisplayTimestamp value =
    case String.split "T" value of
        [ date, time ] ->
            date ++ " " ++ String.left 5 time

        _ ->
            value


formatTimestampWithSeconds : Bool -> Time.Zone -> String -> String
formatTimestampWithSeconds includeSeconds zone value =
    case parseUtcTimestamp value of
        Just posix ->
            let
                year =
                    String.padLeft 4 '0' (String.fromInt (Time.toYear zone posix))

                month =
                    pad2 (monthNumber (Time.toMonth zone posix))

                day =
                    pad2 (Time.toDay zone posix)

                hour =
                    pad2 (Time.toHour zone posix)

                minute =
                    pad2 (Time.toMinute zone posix)

                second =
                    pad2 (Time.toSecond zone posix)

                clock =
                    if includeSeconds then
                        hour ++ ":" ++ minute ++ ":" ++ second

                    else
                        hour ++ ":" ++ minute
            in
            year ++ "-" ++ month ++ "-" ++ day ++ " " ++ clock

        Nothing ->
            value


pad2 : Int -> String
pad2 value =
    String.padLeft 2 '0' (String.fromInt value)


monthNumber : Time.Month -> Int
monthNumber month =
    case month of
        Time.Jan ->
            1

        Time.Feb ->
            2

        Time.Mar ->
            3

        Time.Apr ->
            4

        Time.May ->
            5

        Time.Jun ->
            6

        Time.Jul ->
            7

        Time.Aug ->
            8

        Time.Sep ->
            9

        Time.Oct ->
            10

        Time.Nov ->
            11

        Time.Dec ->
            12


parseUtcTimestamp : String -> Maybe Time.Posix
parseUtcTimestamp value =
    if not (String.endsWith "Z" value) then
        Nothing

    else
        case String.split "T" (String.dropRight 1 value) of
            [ datePart, timePart ] ->
                case String.split "-" datePart of
                    [ yearPart, monthPart, dayPart ] ->
                        Maybe.map3
                            (\year month day -> ( year, month, day ))
                            (parseFixedDigits 4 yearPart)
                            (parseFixedDigits 2 monthPart)
                            (parseFixedDigits 2 dayPart)
                            |> Maybe.andThen
                                (\( year, month, day ) ->
                                    parseTimePart timePart
                                        |> Maybe.andThen
                                            (\( hour, minute, second ) ->
                                                if validDate year month day && validTime hour minute second then
                                                    Just
                                                        (Time.millisToPosix
                                                            ((((daysFromCivil year month day * 24 + hour) * 60 + minute) * 60 + second) * 1000)
                                                        )

                                                else
                                                    Nothing
                                            )
                                )

                    _ ->
                        Nothing

            _ ->
                Nothing


parseTimePart : String -> Maybe ( Int, Int, Int )
parseTimePart timePart =
    case String.split ":" timePart of
        [ hourPart, minutePart, secondPart ] ->
            case String.split "." secondPart of
                [ secondOnly ] ->
                    Maybe.map3
                        (\hour minute second -> ( hour, minute, second ))
                        (parseFixedDigits 2 hourPart)
                        (parseFixedDigits 2 minutePart)
                        (parseFixedDigits 2 secondOnly)

                [ secondOnly, fraction ] ->
                    if String.isEmpty fraction || not (String.all Char.isDigit fraction) then
                        Nothing

                    else
                        Maybe.map3
                            (\hour minute second -> ( hour, minute, second ))
                            (parseFixedDigits 2 hourPart)
                            (parseFixedDigits 2 minutePart)
                            (parseFixedDigits 2 secondOnly)

                _ ->
                    Nothing

        _ ->
            Nothing


parseFixedDigits : Int -> String -> Maybe Int
parseFixedDigits width raw =
    if String.length raw == width && String.all Char.isDigit raw then
        String.toInt raw

    else
        Nothing


validDate : Int -> Int -> Int -> Bool
validDate year month day =
    year >= 1 && month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth year month


validTime : Int -> Int -> Int -> Bool
validTime hour minute second =
    hour >= 0 && hour <= 23 && minute >= 0 && minute <= 59 && second >= 0 && second <= 59


daysInMonth : Int -> Int -> Int
daysInMonth year month =
    case month of
        1 ->
            31

        2 ->
            if isLeapYear year then
                29

            else
                28

        3 ->
            31

        4 ->
            30

        5 ->
            31

        6 ->
            30

        7 ->
            31

        8 ->
            31

        9 ->
            30

        10 ->
            31

        11 ->
            30

        12 ->
            31

        _ ->
            0


isLeapYear : Int -> Bool
isLeapYear year =
    modBy 4 year == 0 && (modBy 100 year /= 0 || modBy 400 year == 0)


daysFromCivil : Int -> Int -> Int -> Int
daysFromCivil year month day =
    let
        adjustedYear =
            if month <= 2 then
                year - 1

            else
                year

        era =
            adjustedYear // 400

        yearOfEra =
            adjustedYear - era * 400

        adjustedMonth =
            if month > 2 then
                month - 3

            else
                month + 9

        dayOfYear =
            (153 * adjustedMonth + 2) // 5 + day - 1

        dayOfEra =
            yearOfEra * 365 + yearOfEra // 4 - yearOfEra // 100 + dayOfYear
    in
    era * 146097 + dayOfEra - 719468


normalizeTimestamp : String -> Maybe String
normalizeTimestamp value =
    if not (String.endsWith "Z" value) then
        Nothing

    else
        case String.split "T" (String.slice 0 -1 value) of
            [ date, time ] ->
                case String.split "." time of
                    [ whole ] ->
                        Just (date ++ "T" ++ whole ++ "." ++ String.repeat 12 "0" ++ "Z")

                    [ whole, fraction ] ->
                        Just
                            (date
                                ++ "T"
                                ++ whole
                                ++ "."
                                ++ String.padRight 12 '0' (String.left 12 fraction)
                                ++ "Z"
                            )

                    _ ->
                        Nothing

            _ ->
                Nothing


normalizeSortTimestamp : String -> String
normalizeSortTimestamp timestamp =
    Maybe.withDefault timestamp (normalizeTimestamp timestamp)
