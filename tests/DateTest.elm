module DateTest exposing (suite)

import Date
import Expect
import Fuzz
import Fuzzers
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Date"
        [ Test.fuzz Fuzzers.date "any date is the same date when read back from its words" <|
            \date ->
                Date.fromText (Date.toText date)
                    |> Expect.equal (Just date)
        , Test.fuzz (Fuzz.intRange 100 9999) "a year is that year" <|
            \year ->
                Date.year (Date.fromYear year)
                    |> Expect.equal (Just year)
        , Test.test "the year is found in other words" <|
            \() ->
                [ "16 May 1845", "1845-05-16", "c.1845", "1845?", "between 1845 and 1850", "11 Apr !912", "18450516", "one spring" ]
                    |> List.map (Date.fromText >> Maybe.andThen Date.year)
                    |> Expect.equal [ Just 1845, Just 1845, Just 1845, Just 1845, Just 1845, Nothing, Nothing, Nothing ]
        , Test.test "blank text is no date" <|
            \() ->
                Date.fromText "  " |> Expect.equal Nothing
        ]
