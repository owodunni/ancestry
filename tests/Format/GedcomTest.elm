module Format.GedcomTest exposing (suite)

import Bytes.Encode
import Date
import Dict
import Document
import Expect
import Format.Gedcom as Gedcom
import Format.Json as Json
import Fuzz exposing (Fuzzer)
import Json.Encode as Encode
import Test exposing (Test)
import Tree exposing (Death(..), Divorce(..), Person, Sex(..))


{-| A cut-down Disgen export, CRLF line ends and ANSEL accents included
("\\u{00E8}o" is ö, "\\u{00EA}a" is å).
-}
file : String
file =
    String.join "\u{000D}\n"
        [ "0 HEAD"
        , "1 SOUR Disgen"
        , "2 VERS 8.2a"
        , "2 CORP Fèoreningen DIS"
        , "3 ADDR Gamla Linkèoping"
        , "1 DATE 10 SEP 2022"
        , "2 TIME 12:14:58"
        , "1 SUBM @S@"
        , "1 GEDC"
        , "2 VERS 5.5"
        , "2 FORM LINEAGE-LINKED"
        , "1 CHAR ANSEL"
        , "1 FILE C:\\Users\\Someone\\trad.ged"
        , "0 @S@ SUBM"
        , "1 NAME Nils Strèom"
        , "1 ADDR Storgatan 1"
        , "2 ADR1 12345"
        , "2 ADR2 Malmèo"
        , "1 PHON 040123"
        , "0 @N1@ NOTE Lèos"
        , "0 @1@ INDI"
        , "1 SEX M"
        , "1 NAME Nils* Erik /Strèom/"
        , "1 BIRT"
        , "2 DATE 3 MAR 1941"
        , "2 PLAC Skêane"
        , "1 OCCU Snickare"
        , "1 NOTE Bodde i "
        , "2 CONC Malmèo."
        , "2 CONT Flyttade sen."
        , "1 CHAN"
        , "2 DATE 19 DEC 2007"
        , "3 TIME 16:56:00"
        , "0 @2@ INDI"
        , "1 NAME Anna /Persdotter/"
        , "1 CHR"
        , "2 DATE ABT 1850"
        , "1 DEAT"
        , "2 DATE 1 APR 1901"
        , "2 PLAC Ystad"
        , "2 SOUR Kyrkbok"
        , "1 BURI"
        , "2 DATE 4 APR 1901"
        , "2 PLAC Ystad"
        , "0 @3@ INDI"
        , "1 NAME Per /Olsson/"
        , "0 @4@ FAM"
        , "1 MARR"
        , "2 DATE BET 1870 AND 1872"
        , "2 PLAC Malmèo"
        , "2 TYPE  1:a giftet"
        , "1 DIV"
        , "2 DATE 30 AUG 1890"
        , "1 DIV"
        , "2 DATE 31 AUG 1890"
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
                                { nils
                                    | given = "Nils Erik"
                                    , callName = Just "Nils"
                                    , surname = "Ström"
                                    , birthSurname = "Ström"
                                    , sex = Just Male
                                    , born = Date.fromText "3 Mar 1941"
                                    , birthPlace = Just "Skåne"
                                    , occupation = Just "Snickare"
                                    , story = Just "Bodde i Malmö.\nFlyttade sen."
                                    , unreadGedcom = Just "1 CHAN\n2 DATE 19 DEC 2007\n3 TIME 16:56:00"
                                }
                            )
                        )
        , Test.test "reads christening, death and burial" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@2@" >> Maybe.map (\p -> ( p.born, p.christening, p.death )))
                    |> Expect.equal
                        (Ok
                            (Just
                                ( Nothing
                                , { date = Date.fromText "about 1850", place = Nothing }
                                , Died
                                    { death = { date = Date.fromText "1 Apr 1901", place = Just "Ystad" }
                                    , burial = { date = Date.fromText "4 Apr 1901", place = Just "Ystad" }
                                    }
                                )
                            )
                        )
        , Test.test "a source in words is noted with what it is for, and counted" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@2@" >> Maybe.map (\p -> ( p.sources, p.sourceNotes )))
                    |> Expect.equal (Ok (Just ( 1, Just "Death: Kyrkbok" )))
        , Test.test "the christening tells the year of an unknown birth" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@2@" >> Maybe.andThen Tree.birthYear)
                    |> Expect.equal (Ok (Just 1850))
        , Test.test "reads who made the file, and with what" <|
            \() ->
                Gedcom.parse file
                    |> Result.map .about
                    |> Expect.equal
                        (Ok
                            { description = Nothing
                            , author = Just "Nils Ström"
                            , address = Just "Storgatan 1\n12345\nMalmö"
                            , phone = Just "040123"
                            , email = Nothing
                            , madeWith = Just "Disgen 8.2a, Föreningen DIS"
                            , exportedOn = Just "10 Sep 2022 12:14:58"
                            , originalFile = Just "C:\\Users\\Someone\\trad.ged"
                            , unreadGedcom = Just "0 HEAD\n1 SOUR Disgen\n2 CORP Föreningen DIS\n3 ADDR Gamla Linköping\n0 @N1@ NOTE Lös"
                            }
                        )
        , Test.test "dates keep what is vague or damaged about them" <|
            \() ->
                [ "16 MAY 1845", "... 1758", "... ....", "23 ... 1823", "BET 1880 AND ", "11 APR !912", "FROM 1900 TO 1910" ]
                    |> List.map bornOn
                    |> Expect.equal
                        [ ( Just "16 May 1845", Just 1845 )
                        , ( Just "1758", Just 1758 )
                        , ( Nothing, Nothing )
                        , ( Just "23 ... 1823", Just 1823 )
                        , ( Just "between 1880 and", Just 1880 )
                        , ( Just "11 Apr !912", Nothing )
                        , ( Just "from 1900 to 1910", Just 1900 )
                        ]
        , Test.test "a surname may have slashes in it" <|
            \() ->
                personWith [ "1 NAME Carl /Berg/Dahl/" ]
                    |> Maybe.map (\p -> ( p.given, p.surname, p.unreadGedcom ))
                    |> Expect.equal (Just ( "Carl", "Berg/Dahl", Nothing ))
        , Test.test "what has no field is kept as it was written, with the lines it belongs to" <|
            \() ->
                personWith
                    [ "1 NAME John /Smith/ Jr."
                    , "1 BIRT"
                    , "2 DATE 1850"
                    , "2 AGNC Parish"
                    , "1 OCCU Smith"
                    , "1 OCCU Farmer"
                    , "1 NOTE @N1@"
                    , "1 FAMC @F1@"
                    , "2 PEDI adopted"
                    ]
                    |> Maybe.andThen .unreadGedcom
                    |> Expect.equal
                        (Just "1 NAME John /Smith/ Jr.\n1 BIRT\n2 AGNC Parish\n1 OCCU Farmer\n1 NOTE @N1@\n1 FAMC @F1@\n2 PEDI adopted")
        , Test.fuzz (Fuzz.list (Fuzz.oneOfValues linesWithAWord)) "no word about a person is lost, however often and wherever it is written" <|
            \templates ->
                let
                    numbered : List ( String, List String )
                    numbered =
                        List.indexedMap (\index template -> ( "word" ++ String.fromInt index ++ "x", template )) templates
                            |> List.map (\( word, template ) -> ( word, List.map (String.replace "WORD" word) template ))

                    saved : String
                    saved =
                        ([ "0 HEAD", "0 @I1@ INDI" ] ++ List.concatMap Tuple.second numbered)
                            |> String.join "\n"
                            |> Gedcom.parse
                            |> Result.map (Document.fromTree >> Json.toValue >> Encode.encode 0)
                            |> Result.withDefault ""
                in
                List.filter (\( word, _ ) -> not (String.contains word saved)) numbered
                    |> Expect.equal []
        , Test.test "a note at the start of the file that points to a record is kept with it" <|
            \() ->
                Gedcom.parse "0 HEAD\n1 NOTE @N1@\n0 @N1@ NOTE Hello"
                    |> Result.map (.about >> (\about -> ( about.description, about.unreadGedcom )))
                    |> Expect.equal (Ok ( Nothing, Just "0 HEAD\n1 NOTE @N1@\n0 @N1@ NOTE Hello" ))
        , Test.test "the author is the submitter the header points to, and others are kept" <|
            \() ->
                Gedcom.parse "0 HEAD\n1 SUBM @S2@\n0 @S1@ SUBM\n1 NAME Ann\n0 @S2@ SUBM\n1 NAME Bo"
                    |> Result.map (.about >> (\about -> ( about.author, about.unreadGedcom )))
                    |> Expect.equal (Ok ( Just "Bo", Just "0 @S1@ SUBM\n1 NAME Ann" ))
        , Test.fuzz (Fuzz.list (Fuzz.oneOfValues unmodelledLines)) "lines with tags we do not know are never lost" <|
            \lines ->
                personWith lines
                    |> Maybe.andThen .unreadGedcom
                    |> Maybe.withDefault ""
                    |> Expect.equal (String.join "\n" lines)
        , Test.test "someone born long ago with no death recorded has died" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (Tree.person "@3@" >> Maybe.map .death)
                    |> Expect.equal (Ok (Just (Died Tree.unknownDeathAndBurial)))
        , Test.test "reads families and names the tree after the file" <|
            \() ->
                Gedcom.parse file
                    |> Result.map (\tree -> ( tree.name, Dict.size tree.people, tree.families ))
                    |> Expect.equal
                        (Ok
                            ( "trad"
                            , 3
                            , [ { id = "@4@"
                                , partners = [ "@3@", "@2@" ]
                                , marriage =
                                    { date = Date.fromText "between 1870 and 1872"
                                    , place = Just "Malmö"
                                    , note = Just "1:a giftet"
                                    , divorce = Divorced (Date.fromText "30 Aug 1890")
                                    }
                                , children = [ "@1@" ]
                                , unreadGedcom = Just "1 DIV\n2 DATE 31 AUG 1890"
                                }
                              ]
                            )
                        )
        , Test.test "rejects text without a header" <|
            \() ->
                Gedcom.parse "hello"
                    |> Result.toMaybe
                    |> Expect.equal Nothing
        , Test.test "reads the bytes of an ANSEL file as one character each" <|
            \() ->
                [ 0x53, 0x74, 0x72, 0xE8, 0x6F, 0x6D ]
                    |> List.map Bytes.Encode.unsignedInt8
                    |> Bytes.Encode.sequence
                    |> Bytes.Encode.encode
                    |> Gedcom.textOfFile
                    |> Expect.equal "Strèom"
        , Test.fuzz Fuzz.string "reads a UTF-8 file as it was written, whatever it starts with" <|
            \text ->
                Bytes.Encode.string ("\u{FEFF}" ++ text)
                    |> Bytes.Encode.encode
                    |> Gedcom.textOfFile
                    |> Expect.equal text
        , Test.test "a doubled @ is one, everywhere in older files and at the start in GEDCOM 7" <|
            \() ->
                [ "5.5.1", "7.0" ]
                    |> List.map
                        (\version ->
                            Gedcom.parse ("0 HEAD\n1 GEDC\n2 VERS " ++ version ++ "\n0 @I1@ INDI\n1 NOTE @@home\n2 CONT a@@b")
                                |> Result.toMaybe
                                |> Maybe.andThen (Tree.person "@I1@")
                                |> Maybe.andThen .story
                        )
                    |> Expect.equal [ Just "@home\na@b", Just "@home\na@@b" ]
        , Test.test "a second name may say what someone was called once married" <|
            \() ->
                personWith [ "1 NAME Ellen /Byrne/", "2 GIVN Ellen", "2 SURN Byrne", "1 NAME Ellen /Hartley/", "2 TYPE married" ]
                    |> Maybe.map (\p -> ( ( p.given, p.surname, p.birthSurname ), p.unreadGedcom ))
                    |> Expect.equal (Just ( ( "Ellen", "Hartley", "Byrne" ), Nothing ))
        , Test.test "a source with more to it than words is left as it was written" <|
            \() ->
                personWith [ "1 SOUR @VOID@", "2 PAGE Family Bible", "1 SOUR Letter", "2 QUAY 3" ]
                    |> Maybe.map (\p -> ( p.sources, p.sourceNotes, p.unreadGedcom ))
                    |> Expect.equal (Just ( 2, Just "Family Bible", Just "1 SOUR Letter\n2 QUAY 3" ))
        , Test.test "a photo is the first picture that is on the web or came with the file" <|
            \() ->
                Gedcom.parseWithFiles (\name -> Dict.get name (Dict.fromList [ ( "ann.jpg", "media/1/ann.jpg" ), ( "media/1/ann.jpg", "media/1/ann.jpg" ) ]))
                    (String.join "\n"
                        [ "0 HEAD"
                        , "0 @I1@ INDI"
                        , "1 OBJE"
                        , "2 FILE will.pdf"
                        , "1 OBJE"
                        , "2 FORM jpg"
                        , "2 FILE ann.jpg"
                        , "0 @I2@ INDI"
                        , "1 OBJE @O1@"
                        , "0 @I3@ INDI"
                        , "1 OBJE"
                        , "2 FILE C:\\lost.jpg"
                        , "0 @O1@ OBJE"
                        , "1 FILE https://example.org/bo.png"
                        , "2 FORM png"
                        ]
                    )
                    |> Result.map (\tree -> ( Dict.values tree.people |> List.map (\p -> ( p.photoUrl, p.unreadGedcom )), tree.about.unreadGedcom ))
                    |> Expect.equal
                        (Ok
                            ( [ ( Just "media/1/ann.jpg", Just "1 OBJE\n2 FILE will.pdf" )
                              , ( Just "https://example.org/bo.png", Nothing )
                              , ( Nothing, Just "1 OBJE\n2 FILE C:\\lost.jpg" )
                              ]
                            , Nothing
                            )
                        )
        , Test.test "the record of a photo is read, wherever the photo is listed, unless something else points to it" <|
            \() ->
                [ [], [ "0 @S1@ SOUR", "1 OBJE @O2@" ] ]
                    |> List.map
                        (\others ->
                            ([ "0 HEAD", "0 @I1@ INDI", "1 OBJE @O1@", "1 OBJE @O2@", "0 @O1@ OBJE", "1 FILE will.pdf", "0 @O2@ OBJE", "1 FILE https://example.org/bo.png" ] ++ others)
                                |> String.join "\n"
                                |> Gedcom.parse
                                |> Result.toMaybe
                                |> Maybe.andThen (.about >> .unreadGedcom)
                        )
                    |> Expect.equal
                        [ Just "0 @O1@ OBJE\n1 FILE will.pdf"
                        , Just "0 @O1@ OBJE\n1 FILE will.pdf\n0 @O2@ OBJE\n1 FILE https://example.org/bo.png\n0 @S1@ SOUR\n1 OBJE @O2@"
                        ]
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
                    |> Result.map (.people >> Dict.values >> List.map (\p -> ( p.given, p.surname, Tree.birthYear p )))
                    |> Expect.equal (Ok [ ( given, surname, Just year ) ])
        ]


nils : Person
nils =
    Tree.unnamed "@1@"


personWith : List String -> Maybe Person
personWith lines =
    ("0 HEAD" :: "0 @I1@ INDI" :: lines)
        |> String.join "\n"
        |> Gedcom.parse
        |> Result.toMaybe
        |> Maybe.andThen (Tree.person "@I1@")


bornOn : String -> ( Maybe String, Maybe Int )
bornOn written =
    personWith [ "1 BIRT", "2 DATE " ++ written ]
        |> Maybe.map (\p -> ( Maybe.map Date.toText p.born, Tree.birthYear p ))
        |> Maybe.withDefault ( Nothing, Nothing )


linesWithAWord : List (List String)
linesWithAWord =
    List.concatMap
        (\event ->
            [ [ "1 " ++ event ++ " WORD", "2 DATE 1850" ]
            , [ "1 " ++ event, "2 DATE WORD" ]
            , [ "1 " ++ event, "2 PLAC WORD" ]
            , [ "1 " ++ event, "2 SOUR WORD" ]
            , [ "1 " ++ event, "2 SOUR @WORD@" ]
            , [ "1 " ++ event, "2 AGNC WORD" ]
            ]
        )
        [ "BIRT", "CHR", "DEAT", "BURI" ]
        ++ [ [ "1 NAME WORD /Berg/" ]
           , [ "1 NAME Allan* WORD* /Berg/" ]
           , [ "1 NAME Allan /Berg/ WORD" ]
           , [ "1 SEX WORD" ]
           , [ "1 OCCU WORD" ]
           , [ "1 OCCU Smith", "2 SOUR WORD" ]
           , [ "1 NOTE WORD" ]
           , [ "1 NOTE Long", "2 CONT WORD" ]
           , [ "1 NOTE @WORD@" ]
           , [ "1 SOUR WORD" ]
           , [ "1 FAMC @WORD@" ]
           , [ "1 FAMS @WORD@" ]
           ]


unmodelledLines : List String
unmodelledLines =
    [ "1 CHAN", "1 RELI Lutheran", "1 _UID 12 34", "1 @X@ ODD", "1 EVEN Moved  house" ]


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
