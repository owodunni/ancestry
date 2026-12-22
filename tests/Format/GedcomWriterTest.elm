module Format.GedcomWriterTest exposing (suite)

import Date exposing (Date)
import Dict
import Expect
import Format.Gedcom as Gedcom
import Format.GedcomWriter as GedcomWriter
import Fuzz exposing (Fuzzer)
import Fuzzers
import Sample
import Test exposing (Test)
import Time
import Tree exposing (Death(..), Event, Person, Tree)


suite : Test
suite =
    Test.describe "GedcomWriter.encode"
        [ Test.fuzz treeWithValidIds "a tree is read back as it was" <|
            \tree ->
                written tree
                    |> Gedcom.parse
                    |> Expect.equal (Ok tree)
        , Test.test "writes GEDCOM 7" <|
            \() ->
                written { tiny | people = Dict.fromList [ ( "ellen", ellen ), ( "tom", tom ) ], families = [ Sample.familyWithUnknownMarriage "f" [ "tom", "ellen" ] [] ] }
                    |> String.lines
                    |> Expect.equal
                        [ "0 HEAD"
                        , "1 GEDC"
                        , "2 VERS 7.0"
                        , "1 SOUR ANCESTRY_CHART"
                        , "2 NAME Ancestry"
                        , "2 _TREE Tiny"
                        , "1 DATE 21 DEC 2025"
                        , "2 TIME 00:00:00Z"
                        , "0 @ELLEN@ INDI"
                        , "1 NAME Ellen /Byrne/"
                        , "2 TYPE BIRTH"
                        , "1 NAME Ellen /Hartley/"
                        , "2 TYPE MARRIED"
                        , "1 SEX F"
                        , "1 BIRT"
                        , "2 DATE ABT 1866"
                        , "2 PLAC Cork"
                        , "2 SOUR @VOID@"
                        , "3 PAGE Parish register"
                        , "1 DEAT Y"
                        , "1 FAMS @F@"
                        , "1 NOTE First line"
                        , "2 CONT @@second"
                        , "1 SOUR @VOID@"
                        , "2 PAGE Census"
                        , "1 OBJE @O1@"
                        , "1 _FEATURED Y"
                        , "1 _SOURCES 5"
                        , "0 @TOM@ INDI"
                        , "1 NAME Tom /Hartley/"
                        , "1 BIRT"
                        , "2 DATE 1862"
                        , "3 PHRASE winter 1862"
                        , "1 FAMS @F@"
                        , "0 @F@ FAM"
                        , "1 HUSB @TOM@"
                        , "1 WIFE @ELLEN@"
                        , "0 @O1@ OBJE"
                        , "1 FILE https://example.org/ellen.png"
                        , "2 FORM image/png"
                        , "0 TRLR"
                        , ""
                        ]
        , Test.test "leaves out characters GEDCOM 7 allows nowhere" <|
            \() ->
                written { tiny | people = Dict.fromList [ ( "tom", { tom | surname = "Hart\u{FFFE}\u{FFFF}\u{0001}ley" } ) ] }
                    |> String.lines
                    |> List.member "1 NAME Tom /Hartley/"
                    |> Expect.equal True
        , Test.test "lines from an older file are put the way GEDCOM 7 has them" <|
            \() ->
                rewritten
                    [ "0 @i-1@ INDI"
                    , "1 NOTE @N1@"
                    , "1 RESI"
                    , "2 DATE (harvest 1850)"
                    , "2 SOUR Census"
                    , "1 ASSO @I9@"
                    , "1 OBJE"
                    , "2 FORM jpg"
                    , "2 TITL Me"
                    , "2 FILE C:\\My photos\\me.jpg"
                    , "0 @I2@ INDI"
                    , "1 ASSO @i-1@"
                    , "0 @N1@ NOTE Long"
                    , "1 CONC er"
                    , "1 CONT @@end"
                    ]
                    |> Expect.equal
                        [ "0 @I2@ INDI"
                        , "1 DEAT Y"
                        , "1 ASSO @I_1@"
                        , "0 @I_1@ INDI"
                        , "1 DEAT Y"
                        , "1 SNOTE @N1@"
                        , "1 RESI"
                        , "2 DATE 1850"
                        , "3 PHRASE (harvest 1850)"
                        , "2 SOUR @VOID@"
                        , "3 PAGE Census"
                        , "1 ASSO @VOID@"
                        , "1 OBJE @O1@"
                        , "0 @N1@ SNOTE Longer"
                        , "1 CONT @@end"
                        , "0 @O1@ OBJE"
                        , "1 FILE file:///C:/My%20photos/me.jpg"
                        , "2 FORM image/jpeg"
                        , "2 TITL Me"
                        , "0 TRLR"
                        ]
        , Test.test "lines with no field go back inside what they are about" <|
            \() ->
                rewritten
                    [ "0 @I1@ INDI"
                    , "1 NAME John /Smith/ Jr."
                    , "2 NICK Jack"
                    , "1 BIRT"
                    , "2 DATE 1 MAY 1850"
                    , "3 TIME 12:00"
                    , "2 AGNC Parish"
                    , "1 BIRT"
                    , "2 DATE 1851"
                    , "1 NOTE Kind"
                    , "2 SOUR @S1@"
                    , "1 FAMC @F1@"
                    , "2 PEDI adopted"
                    , "0 @I2@ INDI"
                    , "1 FAMS @F1@"
                    , "0 @F1@ FAM"
                    , "1 HUSB @I2@"
                    , "1 CHIL @I1@"
                    , "0 @S1@ SOUR"
                    , "1 TITL Letters"
                    ]
                    |> Expect.equal
                        [ "0 @I1@ INDI"
                        , "1 NAME John /Smith/ Jr."
                        , "2 NICK Jack"
                        , "1 BIRT"
                        , "2 DATE 1 MAY 1850"
                        , "3 TIME 12:00"
                        , "2 AGNC Parish"
                        , "1 DEAT Y"
                        , "1 FAMC @F1@"
                        , "2 PEDI ADOPTED"
                        , "1 NOTE Kind"
                        , "2 SOUR @S1@"
                        , "1 BIRT"
                        , "2 DATE 1851"
                        , "0 @I2@ INDI"
                        , "1 DEAT Y"
                        , "1 FAMS @F1@"
                        , "0 @F1@ FAM"
                        , "1 HUSB @I2@"
                        , "1 CHIL @I1@"
                        , "0 @S1@ SOUR"
                        , "1 TITL Letters"
                        , "0 TRLR"
                        ]
        , Test.fuzz (Fuzz.list (Fuzz.oneOfValues linesWithAWord)) "no word about a person is lost, nor piles up however often the file is saved" <|
            \templates ->
                let
                    numbered : List ( String, List String )
                    numbered =
                        List.indexedMap
                            (\index template ->
                                let
                                    word : String
                                    word =
                                        "WORD" ++ String.fromInt index ++ "X"
                                in
                                ( word, List.map (String.replace "WORD" word) template )
                            )
                            templates

                    saved : Maybe Tree
                    saved =
                        ([ "0 HEAD", "0 @I1@ INDI" ] ++ List.concatMap Tuple.second numbered)
                            |> String.join "\n"
                            |> Gedcom.parse
                            |> Result.toMaybe
                            |> Maybe.andThen savedAndOpened
                in
                Expect.all
                    [ \once ->
                        List.filter (\( word, _ ) -> not (String.contains word (Maybe.map written once |> Maybe.withDefault ""))) numbered
                            |> Expect.equal []
                    , \once -> Maybe.andThen savedAndOpened once |> Expect.equal once
                    ]
                    saved
        , Test.test "the header of the file a tree came from is kept apart from ours" <|
            \() ->
                Gedcom.parse
                    (String.join "\n"
                        [ "0 HEAD"
                        , "1 SOUR Disgen"
                        , "2 VERS 8.2a"
                        , "2 CORP DIS"
                        , "3 ADDR Linköping"
                        , "1 DATE 10 SEP 2022"
                        , "1 FILE trad.ged"
                        , "1 SUBM @S@"
                        , "0 @S@ SUBM"
                        , "1 NAME Nils"
                        , "1 LANG Swedish"
                        ]
                    )
                    |> Result.toMaybe
                    |> Expect.all
                        [ \tree -> Maybe.map (.about >> .madeWith) tree |> Expect.equal (Just (Just "Disgen 8.2a, DIS"))
                        , \tree -> Maybe.andThen savedAndOpened tree |> Expect.equal tree
                        ]
        , Test.test "what is no longer so is not written from the lines kept" <|
            \() ->
                written
                    { tiny
                        | people =
                            Dict.fromList
                                [ ( "@I1@", { tom | id = "@I1@", born = Date.fromText "1870", unreadGedcom = Just "1 BIRT\n2 DATE\n3 TIME 12:00\n1 FAMC @F1@\n2 PEDI ADOPTED\n1 DEAT\n2 AGNC Parish" } ) ]
                    }
                    |> String.lines
                    |> List.filter (\line -> List.any (\gone -> String.contains gone line) [ "FAMC", "DEAT", "PEDI" ])
                    |> Expect.equal []
        ]


written : Tree -> String
written =
    GedcomWriter.encode (Time.millisToPosix 1766275200000)


savedAndOpened : Tree -> Maybe Tree
savedAndOpened =
    written >> Gedcom.parse >> Result.toMaybe


{-| The records of a file once it is opened and saved.
-}
rewritten : List String -> List String
rewritten records =
    ("0 HEAD" :: records)
        |> String.join "\n"
        |> Gedcom.parse
        |> Result.map (written >> String.trim >> String.lines >> List.drop 8)
        |> Result.withDefault []


tiny : Tree
tiny =
    { name = "Tiny", about = Tree.unknownAbout, people = Dict.empty, families = [] }


ellen : Person
ellen =
    let
        unnamed : Person
        unnamed =
            Tree.unnamed "ellen"
    in
    { unnamed
        | given = "Ellen"
        , surname = "Hartley"
        , birthSurname = "Byrne"
        , sex = Just Tree.Female
        , born = Date.fromText "about 1866"
        , birthPlace = Just "Cork"
        , death = Died Tree.unknownDeathAndBurial
        , story = Just "First line\n@second"
        , photoUrl = Just "https://example.org/ellen.png"
        , sources = 5
        , sourceNotes = Just "Census\nBirth: Parish register"
        , featured = True
    }


tom : Person
tom =
    let
        unnamed : Person
        unnamed =
            Tree.unnamed "tom"
    in
    { unnamed | given = "Tom", surname = "Hartley", birthSurname = "Hartley", born = Date.fromText "winter 1862" }


{-| With ids that GEDCOM allows, and text as the fields for it leave it:
trimmed, and without the characters no file may have.
-}
treeWithValidIds : Fuzzer Tree
treeWithValidIds =
    Fuzz.map
        (\tree ->
            { tree
                | name = orElse "Tree" (tidy tree.name)
                , about = tidyAbout tree.about
                , people = Dict.values tree.people |> List.map (tidyPerson >> (\p -> ( p.id, p ))) |> Dict.fromList
                , families = List.map tidyFamily tree.families
            }
        )
        Fuzzers.tree


tidy : String -> String
tidy =
    String.filter (\char -> Char.toCode char >= 0x20 && (Char.toCode char < 0x7F || Char.toCode char > 0x9F) && not (List.member (Char.toCode char) [ 0xFFFE, 0xFFFF ]))
        >> String.trim


tidyMaybe : Maybe String -> Maybe String
tidyMaybe =
    Maybe.andThen (tidy >> Tree.trimmedUnlessBlank)


orElse : String -> String -> String
orElse default =
    Tree.trimmedUnlessBlank >> Maybe.withDefault default


{-| A star would mark the name someone went by.
-}
tidyName : String -> String
tidyName =
    tidy >> String.replace "*" "" >> String.words >> String.join " "


tidyId : String -> String
tidyId id =
    "@" ++ String.toUpper id ++ "@"


tidyAbout : Tree.About -> Tree.About
tidyAbout about =
    { description = tidyMaybe about.description
    , author = tidyMaybe about.author
    , address = tidyMaybe about.address
    , phone = tidyMaybe about.phone
    , email = tidyMaybe about.email
    , madeWith = tidyMaybe about.madeWith
    , exportedOn = tidyMaybe about.exportedOn
    , originalFile = tidyMaybe about.originalFile
    , unreadGedcom = Maybe.map (\_ -> "0 HEAD\n1 COPR Mine\n1 _HEADER odd\n0 @N1@ SNOTE @@home") about.unreadGedcom
    }


tidyPerson : Person -> Person
tidyPerson p =
    { p
        | id = tidyId p.id
        , given = tidyName p.given
        , callName = tidyMaybe p.callName
        , surname = tidyName p.surname
        , birthSurname = tidyName p.birthSurname
        , born = Maybe.andThen tidyDate p.born
        , birthPlace = tidyMaybe p.birthPlace
        , christening = tidyEvent p.christening
        , death =
            case p.death of
                Living ->
                    Living

                Died { death, burial } ->
                    Died { death = tidyEvent death, burial = tidyEvent burial }
        , occupation = tidyMaybe p.occupation
        , photoUrl = Maybe.map (\_ -> "https://example.org/" ++ p.id) p.photoUrl
        , story = tidyMaybe p.story
        , sourceNotes = tidyMaybe p.sourceNotes
        , unreadGedcom = Maybe.map (\_ -> "1 RELI Lutheran\n2 SOUR @VOID@\n3 PAGE Bible\n3 QUAY 2") p.unreadGedcom
    }


tidyFamily : Tree.Family -> Tree.Family
tidyFamily family =
    { family
        | id = tidyId family.id
        , partners = List.map tidyId family.partners
        , children = List.map tidyId family.children
        , marriage =
            { date = Maybe.andThen tidyDate family.marriage.date
            , place = tidyMaybe family.marriage.place
            , note = tidyMaybe family.marriage.note
            , divorce =
                case family.marriage.divorce of
                    Tree.NotDivorced ->
                        Tree.NotDivorced

                    Tree.Divorced date ->
                        Tree.Divorced (Maybe.andThen tidyDate date)
            }
        , unreadGedcom = Maybe.map (\_ -> "1 NCHI 3") family.unreadGedcom
    }


tidyEvent : Event -> Event
tidyEvent event =
    { date = Maybe.andThen tidyDate event.date, place = tidyMaybe event.place }


tidyDate : Date -> Maybe Date
tidyDate =
    Date.toText >> tidy >> Date.fromText


linesWithAWord : List (List String)
linesWithAWord =
    List.concatMap
        (\event ->
            [ [ "1 " ++ event ++ " WORD", "2 DATE 1850" ]
            , [ "1 " ++ event, "2 DATE WORD" ]
            , [ "1 " ++ event, "2 DATE 1850", "3 TIME WORD" ]
            , [ "1 " ++ event, "2 PLAC WORD" ]
            , [ "1 " ++ event, "2 SOUR WORD" ]
            , [ "1 " ++ event, "2 SOUR WORD", "3 QUAY 2" ]
            , [ "1 " ++ event, "2 AGNC WORD" ]
            ]
        )
        [ "BIRT", "CHR", "DEAT", "BURI" ]
        ++ [ [ "1 NAME WORD /Berg/" ]
           , [ "1 NAME Allan* WORD* /Berg/" ]
           , [ "1 NAME Allan /Berg/ WORD" ]
           , [ "1 NAME Allan /WORD/", "2 TYPE married" ]
           , [ "1 NAME Allan /WORD/Berg/" ]
           , [ "1 SEX WORD" ]
           , [ "1 OCCU WORD" ]
           , [ "1 OCCU Smith", "2 SOUR WORD" ]
           , [ "1 OCCU Smith", "2 DATE WORD" ]
           , [ "1 NOTE WORD" ]
           , [ "1 NOTE Long", "2 CONT WORD" ]
           , [ "1 NOTE Sourced", "2 SOUR WORD" ]
           , [ "1 SOUR WORD" ]
           , [ "1 SOUR Long", "2 CONT WORD" ]
           , [ "1 OBJE", "2 FILE WORD.jpg" ]
           , [ "1 OBJE", "2 FILE https://example.org/WORD.jpg", "2 TITL Me" ]
           , [ "1 OBJE", "2 FILE https://example.org/WORD.jpg" ]
           ]
