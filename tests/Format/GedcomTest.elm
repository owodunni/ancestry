module Format.GedcomTest exposing (suite)

import Bytes.Encode
import Dict
import Expect
import Format.Gedcom as Gedcom
import Fuzz exposing (Fuzzer)
import Test exposing (Test)
import Tree exposing (Death(..))


{-| A cut-down Disgen export, CRLF line ends and ANSEL accents included
("\\u{00E8}o" is ö, "\\u{00EA}a" is å).
-}
file : String
file =
    String.join "\u{000D}\n"
        [ "0 HEAD"
        , "1 CHAR ANSEL"
        , "1 FILE C:\\Users\\Someone\\trad.ged"
        , "0 @1@ INDI"
        , "1 NAME Nils* Erik /Strèom/"
        , "1 BIRT"
        , "2 DATE 3 MAR 1941"
        , "2 PLAC Skêane"
        , "1 OCCU Snickare"
        , "1 NOTE Bodde i "
        , "2 CONC Malmèo."
        , "2 CONT Flyttade sen."
        , "0 @2@ INDI"
        , "1 NAME Anna /Persdotter/"
        , "1 CHR"
        , "2 DATE ABT 1850"
        , "1 DEAT"
        , "2 DATE 1 APR 1901"
        , "2 PLAC Ystad"
        , "2 SOUR Kyrkbok"
        , "0 @3@ INDI"
        , "1 NAME Per /Olsson/"
        , "0 @4@ FAM"
        , "1 MARR"
        , "2 DATE BET 1870 AND 1872"
        , "1 WIFE @2@"
        , "1 HUSB @3@"
        , "1 CHIL @1@"
        , "0 TRLR"
        , ""
        ]


suite : Test
suite =
    Test.describe "Gedcom.parse"
        [ Test.test "reads a person, decoding ANSEL and joining note lines" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@1@")
                    |> Expect.equal
                        (Ok
                            (Just
                                { id = "@1@"
                                , given = "Nils Erik"
                                , surname = "Ström"
                                , birthSurname = "Ström"
                                , born = Just 1941
                                , birthPlace = Just "Skåne"
                                , death = Living
                                , occupation = Just "Snickare"
                                , photoUrl = Nothing
                                , story = Just "Bodde i Malmö.\nFlyttade sen."
                                , sources = 0
                                , featured = False
                                }
                            )
                        )
        , Test.test "falls back to christening for birth, and counts sources" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@2@" >> Maybe.map (\p -> ( p.born, p.death, p.sources )))
                    |> Expect.equal (Ok (Just ( Just 1850, Died { year = Just 1901, place = Just "Ystad" }, 1 )))
        , Test.test "someone born long ago with no death recorded has died" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@3@" >> Maybe.map .death)
                    |> Expect.equal (Ok (Just (Died { year = Nothing, place = Nothing })))
        , Test.test "reads families and names the tree after the file" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (\tree -> ( tree.name, Dict.size tree.people, tree.families ))
                    |> Expect.equal
                        (Ok ( "trad", 3, [ { id = "@4@", partners = [ "@3@", "@2@" ], married = Just 1870, children = [ "@1@" ] } ] ))
        , Test.test "rejects text without a header" <|
            \() ->
                Gedcom.parse "hello"
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        , Test.test "reads a file's bytes as one character each, ready for ANSEL" <|
            \() ->
                [ 0x53, 0x74, 0x72, 0xE8, 0x6F, 0x6D ]
                    |> List.map Bytes.Encode.unsignedInt8
                    |> Bytes.Encode.sequence
                    |> Bytes.Encode.encode
                    |> Gedcom.latin1
                    |> Expect.equal "Strèom"
        , Test.fuzz (Fuzz.triple gedcomName gedcomName writtenDateAndYear) "any name and birth date is read, however the date is written" <|
            \( given, surname, ( written, year ) ) ->
                String.join "\n"
                    [ "0 HEAD"
                    , "0 @I1@ INDI"
                    , "1 NAME " ++ given ++ " /" ++ surname ++ "/"
                    , "1 BIRT"
                    , "2 DATE " ++ written
                    ]
                    |> Gedcom.parse
                    |> Result.map (.people >> Dict.values >> List.map (\p -> ( p.given, p.surname, p.born )))
                    |> Expect.equal (Ok [ ( given, surname, Just year ) ])
        ]


gedcomName : Fuzzer String
gedcomName =
    let
        letter : Fuzzer Char
        letter =
            Fuzz.oneOfValues (String.toList "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ-'")

        word : Fuzzer String
        word =
            Fuzz.listOfLengthBetween 1 8 letter |> Fuzz.map String.fromList
    in
    Fuzz.listOfLengthBetween 1 3 word |> Fuzz.map (String.join " ")


writtenDateAndYear : Fuzzer ( String, Int )
writtenDateAndYear =
    Fuzz.map4
        (\qualifier day month year ->
            ( [ qualifier, Maybe.map String.fromInt day, month, Just (String.fromInt year) ]
                |> List.filterMap identity
                |> String.join " "
            , year
            )
        )
        (Fuzz.maybe (Fuzz.oneOfValues [ "ABT", "BEF", "AFT", "CAL", "EST", "FROM", "BET" ]))
        (Fuzz.maybe (Fuzz.intRange 1 31))
        (Fuzz.maybe (Fuzz.oneOfValues [ "JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC" ]))
        (Fuzz.intRange 100 2100)
