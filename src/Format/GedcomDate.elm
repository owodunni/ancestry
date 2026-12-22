module Format.GedcomDate exposing (fromOldValue, isReadFromPhrase, read, toNode, withoutEscapes)

{-| Dates as GEDCOM writes them, "ABT 12 FEB 1850", and as we do,
"about 12 Feb 1850".
-}

import Date exposing (Date)
import Dict exposing (Dict)
import Format.GedcomNode as Node exposing (Node)


{-| Reads a `DATE`. One that GEDCOM 7 has no way to write is told in words
in a `PHRASE`, beside the year or nothing at all.
-}
read : Node -> Maybe Date
read node =
    if isReadFromPhrase node then
        phrase node

    else
        Node.words node |> Maybe.andThen fromValue


phrase : Node -> Maybe Date
phrase =
    Node.child "PHRASE" >> Maybe.andThen (Node.text >> Date.fromText)


{-| Unless the phrase leaves out what the date says.
-}
isReadFromPhrase : Node -> Bool
isReadFromPhrase node =
    case ( Node.words node |> Maybe.andThen fromValue, phrase node ) of
        ( _, Nothing ) ->
            False

        ( Nothing, Just _ ) ->
            True

        ( Just date, Just wording ) ->
            Maybe.map Date.fromYear (Date.year wording) == Just date


{-| "ABT 12 FEB 1850" becomes "about 12 Feb 1850". Dots stand for a part that
is not known: "... 1850" is only the year, and "... ...." nothing at all.
-}
fromValue : String -> Maybe Date
fromValue value =
    let
        dropLeadingDots : List String -> List String
        dropLeadingDots words =
            case words of
                word :: rest ->
                    if String.all ((==) '.') word then
                        dropLeadingDots rest

                    else
                        words

                [] ->
                    []
    in
    String.words value
        |> dropLeadingDots
        |> List.map (\word -> Dict.get word inOurWords |> Maybe.withDefault word)
        |> String.join " "
        |> Date.fromText


toNode : Date -> Node
toNode date =
    let
        value : String
        value =
            String.words (Date.toText date)
                |> List.map (\word -> Dict.get word inGedcomWords |> Maybe.withDefault word)
                |> String.join " "
    in
    if isValid value && fromValue value == Just date then
        Node.node "DATE" value []

    else
        inWords (Date.toText date)


{-| A date from an older file, its words kept as a phrase if GEDCOM 7 does not
allow them.
-}
fromOldValue : String -> List Node -> Node
fromOldValue value nested =
    if String.isEmpty value || isValid value then
        Node.node "DATE" value nested

    else
        case inWords value of
            Node.Node date ->
                Node.Node { date | children = date.children ++ nested }


inWords : String -> Node
inWords words =
    Node.node "DATE"
        (Date.fromText words
            |> Maybe.andThen Date.year
            |> Maybe.map String.fromInt
            |> Maybe.withDefault ""
        )
        [ Node.node "PHRASE" (Node.escape words) [] ]


{-| GEDCOM 5.5 names calendars as in "@#DJULIAN@ 1700", GEDCOM 7 as in
"JULIAN 1700".
-}
withoutEscapes : String -> String
withoutEscapes value =
    List.foldl (\( escape, calendar ) -> String.replace escape calendar)
        value
        [ ( "@#DGREGORIAN@ ", "" ), ( "@#DJULIAN@", "JULIAN" ), ( "@#DHEBREW@", "HEBREW" ), ( "@#DFRENCH R@", "FRENCH_R" ) ]
        |> Node.escape


inOurWords : Dict String String
inOurWords =
    Dict.fromList
        ([ ( "ABT", "about" )
         , ( "CAL", "calculated" )
         , ( "EST", "estimated" )
         , ( "BEF", "before" )
         , ( "AFT", "after" )
         , ( "BET", "between" )
         , ( "AND", "and" )
         , ( "FROM", "from" )
         , ( "TO", "to" )
         , ( "JULIAN", "Julian" )
         , ( "HEBREW", "Hebrew" )
         ]
            ++ List.map (\month -> ( String.toUpper month, month )) months
        )


inGedcomWords : Dict String String
inGedcomWords =
    Dict.toList inOurWords |> List.map (\( gedcom, ours ) -> ( ours, gedcom )) |> Dict.fromList


months : List String
months =
    [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]


{-| Whether GEDCOM 7 allows this as a date.
-}
isValid : String -> Bool
isValid value =
    let
        isRange : String -> List String -> Bool
        isRange separator words =
            case splitAt separator words of
                ( from, Just to ) ->
                    isDay from && isDay to

                ( _, Nothing ) ->
                    False
    in
    case String.split " " value of
        "BET" :: rest ->
            isRange "AND" rest

        "FROM" :: rest ->
            isDay rest || isRange "TO" rest

        first :: rest ->
            if List.member first [ "ABT", "CAL", "EST", "BEF", "AFT", "TO" ] then
                isDay rest

            else
                isDay (first :: rest)

        [] ->
            False


splitAt : String -> List String -> ( List String, Maybe (List String) )
splitAt separator words =
    case String.split (" " ++ separator ++ " ") (String.join " " words) of
        [ before, after ] ->
            ( String.split " " before, Just (String.split " " after) )

        _ ->
            ( words, Nothing )


{-| A day, or only a month or year, in one of the calendars.
-}
isDay : List String -> Bool
isDay words =
    let
        monthsOfOurs : List String
        monthsOfOurs =
            List.map String.toUpper months
    in
    case words of
        "GREGORIAN" :: rest ->
            isDayIn monthsOfOurs rest

        "JULIAN" :: rest ->
            isDayIn monthsOfOurs rest

        "HEBREW" :: rest ->
            isDayIn [ "TSH", "CSH", "KSL", "TVT", "SHV", "ADR", "ADS", "NSN", "IYR", "SVN", "TMZ", "AAV", "ELL" ] rest

        "FRENCH_R" :: rest ->
            isDayIn [ "VEND", "BRUM", "FRIM", "NIVO", "PLUV", "VENT", "GERM", "FLOR", "PRAI", "MESS", "THER", "FRUC", "COMP" ] rest

        _ ->
            isDayIn monthsOfOurs words


isDayIn : List String -> List String -> Bool
isDayIn calendarMonths words =
    let
        isNumberUpTo : Int -> String -> Bool
        isNumberUpTo highest word =
            String.all Char.isDigit word
                && not (String.startsWith "0" word)
                && (String.toInt word |> Maybe.map (\number -> number <= highest) |> Maybe.withDefault False)

        isYear : String -> Bool
        isYear =
            isNumberUpTo 9999
    in
    case words of
        [ year ] ->
            isYear year

        [ month, year ] ->
            List.member month calendarMonths && isYear year

        [ day, month, year ] ->
            isNumberUpTo 31 day && List.member month calendarMonths && isYear year

        _ ->
            False
