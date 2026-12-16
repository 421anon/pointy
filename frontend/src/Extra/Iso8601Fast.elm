module Extra.Iso8601Fast exposing (decoder)

import Iso8601
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Time


decoder : Decoder Time.Posix
decoder =
    Decode.string
        |> Decode.andThen
            (\raw ->
                case fastToPosix raw of
                    Just posix ->
                        Decode.succeed posix

                    Nothing ->
                        fallback raw
            )


fallback : String -> Decoder Time.Posix
fallback raw =
    case Decode.decodeString Iso8601.decoder (Encode.encode 0 (Encode.string raw)) of
        Ok posix ->
            Decode.succeed posix

        Err (Decode.Failure message _) ->
            Decode.fail message

        Err err ->
            Decode.fail (Decode.errorToString err)


type alias Parts =
    { year : Int
    , month : Int
    , day : Int
    , hour : Int
    , minute : Int
    , second : Int
    , millis : Int
    }


fastToPosix : String -> Maybe Time.Posix
fastToPosix raw =
    partsFromString raw
        |> Maybe.andThen
            (\parts ->
                if isValidParts parts then
                    Just (Time.millisToPosix (toMillis parts))

                else
                    Nothing
            )


partsFromString : String -> Maybe Parts
partsFromString raw =
    if hasFastShape raw then
        Maybe.map3
            (\( year, month, day ) ( hour, minute, second ) millis ->
                { year = year
                , month = month
                , day = day
                , hour = hour
                , minute = minute
                , second = second
                , millis = millis
                }
            )
            (Maybe.map3 (\year month day -> ( year, month, day ))
                (digitsAt 0 4 raw)
                (digitsAt 5 7 raw)
                (digitsAt 8 10 raw)
            )
            (Maybe.map3 (\hour minute second -> ( hour, minute, second ))
                (digitsAt 11 13 raw)
                (digitsAt 14 16 raw)
                (digitsAt 17 19 raw)
            )
            (fractionMillis raw)

    else
        Nothing


hasFastShape : String -> Bool
hasFastShape raw =
    let
        len =
            String.length raw

        hasFraction =
            len >= 22 && len <= 30

        hasNoFraction =
            len == 20

        suffixMatches =
            if hasNoFraction then
                String.slice 19 20 raw == "Z"

            else
                String.slice 19 20 raw == "." && String.endsWith "Z" raw
    in
    (hasNoFraction || hasFraction)
        && String.slice 4 5 raw == "-"
        && String.slice 7 8 raw == "-"
        && String.slice 10 11 raw == "T"
        && String.slice 13 14 raw == ":"
        && String.slice 16 17 raw == ":"
        && suffixMatches


digitsAt : Int -> Int -> String -> Maybe Int
digitsAt from to raw =
    let
        part =
            String.slice from to raw
    in
    if String.all Char.isDigit part then
        String.toInt part

    else
        Nothing


fractionMillis : String -> Maybe Int
fractionMillis raw =
    let
        len =
            String.length raw
    in
    if len == 20 then
        Just 0

    else
        let
            digits =
                String.slice 20 (len - 1) raw
        in
        if String.all Char.isDigit digits then
            String.toFloat ("0." ++ digits)
                |> Maybe.map (\value -> round (value * 1000))

        else
            Nothing


isValidParts : Parts -> Bool
isValidParts parts =
    parts.year >= 1
        && parts.month >= 1
        && parts.month <= 12
        && parts.day >= 1
        && parts.day <= daysInMonth parts.year parts.month
        && parts.hour <= 23
        && parts.minute <= 59
        && parts.second <= 59


daysInMonth : Int -> Int -> Int
daysInMonth year month =
    case month of
        2 ->
            if isLeapYear year then
                29

            else
                28

        4 ->
            30

        6 ->
            30

        9 ->
            30

        11 ->
            30

        _ ->
            31


msPerYear : Int
msPerYear =
    31536000000


msPerDay : Int
msPerDay =
    86400000


epochYear : Int
epochYear =
    1970


toMillis : Parts -> Int
toMillis parts =
    let
        days =
            if parts.month < 3 || not (isLeapYear parts.year) then
                parts.day - 1

            else
                parts.day

        dayMs =
            msPerDay * (days + (leapYearsBefore parts.year - leapYearsBefore epochYear))

        yearMs =
            msPerYear * (parts.year - epochYear)
    in
    monthOffsetMs parts.month
        + yearMs
        + dayMs
        + (parts.hour * 60 * 60 * 1000)
        + (parts.minute * 60 * 1000)
        + (parts.second * 1000)
        + parts.millis


monthOffsetMs : Int -> Int
monthOffsetMs month =
    case month of
        1 ->
            0

        2 ->
            2678400000

        3 ->
            5097600000

        4 ->
            7776000000

        5 ->
            10368000000

        6 ->
            13046400000

        7 ->
            15638400000

        8 ->
            18316800000

        9 ->
            20995200000

        10 ->
            23587200000

        11 ->
            26265600000

        12 ->
            28857600000

        _ ->
            0


isLeapYear : Int -> Bool
isLeapYear year =
    (modBy 4 year == 0) && ((modBy 100 year /= 0) || (modBy 400 year == 0))


leapYearsBefore : Int -> Int
leapYearsBefore y1 =
    let
        y =
            y1 - 1
    in
    (y // 4) - (y // 100) + (y // 400)
