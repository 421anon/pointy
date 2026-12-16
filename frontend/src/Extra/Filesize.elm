module Extra.Filesize exposing (formatBase2)


formatBase2 : Int -> String
formatBase2 bytes =
    if bytes < 0 then
        "-" ++ formatPositive (negate bytes)

    else
        formatPositive bytes


formatPositive : Int -> String
formatPositive bytes =
    if bytes == 0 then
        "0 B"

    else if bytes < 1024 then
        String.fromInt bytes ++ " B"

    else if bytes < 1048576 then
        formatBinaryBytes bytes 1024 "KiB"

    else if bytes < 1073741824 then
        formatBinaryBytes bytes 1048576 "MiB"

    else if bytes < 1099511627776 then
        formatBinaryBytes bytes 1073741824 "GiB"

    else if bytes < 1125899906842624 then
        formatBinaryBytes bytes 1099511627776 "TiB"

    else
        formatBinaryBytes bytes 1125899906842624 "PiB"


formatBinaryBytes : Int -> Int -> String -> String
formatBinaryBytes bytes unit label =
    let
        wholeUnits =
            floor (toFloat bytes / toFloat unit)

        remainder =
            bytes - wholeUnits * unit

        quarterUnit =
            floor (toFloat unit / 4)

        quarterBlocks =
            floor (toFloat remainder / toFloat quarterUnit)

        quarterRemainder =
            remainder - quarterBlocks * quarterUnit

        hundredths =
            wholeUnits * 100 + quarterBlocks * 25 + floor (toFloat (quarterRemainder * 25) / toFloat quarterUnit)

        adjustedHundredths =
            if toFloat bytes / toFloat unit == toFloat (hundredths + 1) / 100 then
                hundredths + 1

            else
                hundredths
    in
    String.fromInt (floor (toFloat adjustedHundredths / 100))
        ++ formatHundredthsFraction (modBy 100 adjustedHundredths)
        ++ " "
        ++ label


formatHundredthsFraction : Int -> String
formatHundredthsFraction hundredths =
    if hundredths == 0 then
        ""

    else if modBy 10 hundredths == 0 then
        "." ++ String.fromInt (hundredths // 10)

    else if hundredths < 10 then
        ".0" ++ String.fromInt hundredths

    else
        "." ++ String.fromInt hundredths
