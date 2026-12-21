module Date exposing (Date, fromText, fromYear, toText, year)

{-| When something happened, in the words it was written in: "1845",
"16 May 1845", "about 1850". Old records are often vague or damaged, so any
wording is kept, and only the year is read out of it.
-}


type Date
    = Date String


fromYear : Int -> Date
fromYear =
    String.fromInt >> Date


{-| Nothing when there are no words.
-}
fromText : String -> Maybe Date
fromText text =
    if String.isEmpty (String.trim text) then
        Nothing

    else
        Just (Date (String.trim text))


toText : Date -> String
toText (Date text) =
    text


{-| The first year mentioned. Anything glued to other characters, such as
"!912" for a mistyped 1912, is not taken for one.
-}
year : Date -> Maybe Int
year (Date text) =
    case String.toInt text of
        Just wholeText ->
            Just wholeText

        Nothing ->
            text
                |> String.map
                    (\char ->
                        if String.contains (String.fromChar char) "-–/.,;:()?" then
                            ' '

                        else
                            char
                    )
                |> String.words
                |> List.filter (\word -> String.all Char.isDigit word && List.member (String.length word) [ 3, 4 ])
                |> List.head
                |> Maybe.andThen String.toInt
