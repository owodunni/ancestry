module Format.Gedcom exposing (latin1, parse)

{-| Reads a GEDCOM 5.5 file into a `Tree`.

What the tree has a field for is read into it. Everything else is kept as
lines of GEDCOM under `unreadGedcom`, on the person or family it belongs to or
on the tree. Lines that are not valid GEDCOM are skipped.

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Date exposing (Date)
import Dict exposing (Dict)
import Set exposing (Set)
import Tree exposing (About, Death(..), Divorce(..), Event, Family, Person, PersonId, Sex(..), Tree)


{-| One line of the file and the lines nested under it.
-}
type Node
    = Node
        { xref : String
        , tag : String
        , value : String
        , children : List Node
        }


type alias Line =
    { level : Int, xref : String, tag : String, value : String }


{-| Parse the text of a GEDCOM file.

Each character of the text must be one byte of the file (decode it as
ISO-8859-1), because ANSEL, the character set older files use, is not
something a browser can decode. The tree takes its name from the file name
recorded in the header; rename it afterwards if you know better.

-}
parse : String -> Result String Tree
parse file =
    let
        lines : List Line
        lines =
            file |> String.lines |> List.filterMap parseLine

        isAnsel : Bool
        isAnsel =
            List.any (\line -> line.level == 1 && line.tag == "CHAR" && line.value == "ANSEL") lines

        records : List Node
        records =
            (if isAnsel then
                List.map (\line -> { line | value = ansel line.value }) lines

             else
                lines
            )
                |> forest 0 []
                |> Tuple.first
    in
    case records of
        ((Node { tag }) as head) :: rest ->
            if tag == "HEAD" then
                let
                    families : List Family
                    families =
                        rest
                            |> List.filter (hasTag "FAM")
                            |> List.map toFamily
                in
                Ok
                    { name = treeName (value "FILE" head)
                    , about = toAbout head rest
                    , people =
                        rest
                            |> List.filter (hasTag "INDI")
                            |> List.map (toPerson families >> (\p -> ( p.id, p )))
                            |> Dict.fromList
                    , families = families
                    }

            else
                Err "This is not a GEDCOM file: it does not start with a header."

        [] ->
            Err "This is not a GEDCOM file: it does not start with a header."


{-| The bytes of a file as text, one character per byte, ready for `parse`.
-}
latin1 : Bytes -> String
latin1 bytes =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width bytes, [] )
            (\( left, chars ) ->
                if left == 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done (String.fromList (List.reverse chars)))

                else
                    Bytes.Decode.map (\byte -> Bytes.Decode.Loop ( left - 1, Char.fromCode byte :: chars )) Bytes.Decode.unsignedInt8
            )
        )
        bytes
        |> Maybe.withDefault ""


parseLine : String -> Maybe Line
parseLine raw =
    case String.words raw of
        levelWord :: second :: rest ->
            String.toInt levelWord
                |> Maybe.map
                    (\level ->
                        let
                            -- The value is everything after the tag, spaces kept.
                            after : Int -> String
                            after n =
                                raw |> String.trimLeft |> dropWords n |> stripLineEnd
                        in
                        if String.startsWith "@" second then
                            { level = level
                            , xref = second
                            , tag = List.head rest |> Maybe.withDefault ""
                            , value = after 3
                            }

                        else
                            { level = level, xref = "", tag = second, value = after 2 }
                    )

        _ ->
            Nothing


dropWords : Int -> String -> String
dropWords n s =
    if n <= 0 then
        s

    else
        case String.indexes " " s of
            i :: _ ->
                dropWords (n - 1) (String.dropLeft (i + 1) s)

            [] ->
                ""


stripLineEnd : String -> String
stripLineEnd s =
    if String.endsWith "\u{000D}" s then
        String.dropRight 1 s

    else
        s


{-| Gather lines at `level` into nodes, each with the deeper lines after it
as children. Returns the lines left over once a shallower one is reached.
-}
forest : Int -> List Node -> List Line -> ( List Node, List Line )
forest level acc lines =
    -- IGNORE TCO: only descending a level recurses, and files nest a handful of levels deep
    case lines of
        line :: rest ->
            if line.level == level then
                let
                    ( nested, remaining ) =
                        forest (level + 1) [] rest
                in
                forest level
                    (Node { xref = line.xref, tag = line.tag, value = line.value, children = nested } :: acc)
                    remaining

            else if line.level > level then
                -- A line nested too deep has no parent; drop it.
                forest level acc rest

            else
                ( List.reverse acc, lines )

        [] ->
            ( List.reverse acc, [] )


hasTag : String -> Node -> Bool
hasTag tag (Node node) =
    node.tag == tag


children : String -> Node -> List Node
children tag (Node node) =
    List.filter (hasTag tag) node.children


child : String -> Node -> Maybe Node
child tag node =
    List.head (children tag node)


value : String -> Node -> String
value tag node =
    child tag node |> Maybe.map nodeValue |> Maybe.withDefault ""


nodeValue : Node -> String
nodeValue (Node node) =
    node.value


{-| A value with its CONT (new line) and CONC (same line) continuations.
-}
text : Node -> String
text (Node node) =
    List.foldl
        (\(Node part) acc ->
            case part.tag of
                "CONT" ->
                    acc ++ "\n" ++ part.value

                "CONC" ->
                    acc ++ part.value

                _ ->
                    acc
        )
        node.value
        node.children


textOf : String -> Node -> Maybe String
textOf tag =
    child tag >> Maybe.andThen (text >> Tree.trimmedUnlessBlank)


wordsUnder : String -> Node -> List String
wordsUnder tag =
    children tag >> List.map text >> List.filter (not << isPointer) >> List.filterMap Tree.trimmedUnlessBlank


paragraphsUnder : String -> Node -> Maybe String
paragraphsUnder tag =
    wordsUnder tag >> String.join "\n\n" >> Tree.trimmedUnlessBlank


toAbout : Node -> List Node -> About
toAbout head records =
    let
        ( submitters, otherRecords ) =
            records
                |> List.filter (\record -> not (List.any (\tag -> hasTag tag record) [ "INDI", "FAM", "TRLR" ]))
                |> List.partition (\(Node record) -> record.tag == "SUBM" && record.xref == value "SUBM" head)

        ofSubmitter : (Node -> Maybe a) -> Maybe a
        ofSubmitter read =
            List.head submitters |> Maybe.andThen read

        ofProgram : String -> Maybe String
        ofProgram tag =
            child "SOUR" head |> Maybe.andThen (textOf tag)
    in
    { description = paragraphsUnder "NOTE" head
    , author = ofSubmitter (textOf "NAME")
    , address =
        ofSubmitter (child "ADDR")
            |> Maybe.andThen
                (\address ->
                    Tree.joinKnown "\n" (Tree.trimmedUnlessBlank (text address) :: List.map (\tag -> textOf tag address) addressParts)
                )
    , phone = ofSubmitter (textOf "PHON")
    , email = ofSubmitter (textOf "EMAIL")
    , madeWith =
        Tree.joinKnown ", "
            [ Tree.joinKnown " " [ Tree.firstKnown [ ofProgram "NAME", textOf "SOUR" head ], ofProgram "VERS" ]
            , ofProgram "CORP"
            ]
    , exportedOn =
        Tree.joinKnown " "
            [ textOf "DATE" head |> Maybe.andThen toDate |> Maybe.map Date.toText
            , child "DATE" head |> Maybe.andThen (textOf "TIME")
            ]
    , originalFile = textOf "FILE" head
    , unreadGedcom =
        (head :: submitters ++ otherRecords)
            |> linesWithoutField 0 [ onlyFirst "HEAD" headFields, onlyFirst "SUBM" submitterFields |> onlyIf (\record -> List.member record submitters) ]
    }


addressParts : List String
addressParts =
    [ "ADR1", "ADR2", "ADR3", "CITY", "STAE", "POST", "CTRY" ]


toPerson : List Family -> Node -> Person
toPerson families (Node indi) =
    let
        name : Name
        name =
            splitName (value "NAME" (Node indi))

        blank : Person
        blank =
            Tree.unnamed indi.xref

        born : Event
        born =
            event "BIRT" (Node indi)

        withoutDeath : Person
        withoutDeath =
            { blank
                | given = name.given
                , callName = name.callName
                , surname = name.surname
                , birthSurname = name.surname
                , sex = toSex (value "SEX" (Node indi))
                , born = born.date
                , birthPlace = born.place
                , christening = event "CHR" (Node indi)
                , occupation = textOf "OCCU" (Node indi)
                , story = paragraphsUnder "NOTE" (Node indi)
                , sources = countSources indi.children 0
                , sourceNotes = sourceNotes (Node indi)
                , unreadGedcom = linesWithoutField 1 (personFields families indi.xref) indi.children
            }

        buriedOrDead : Bool
        buriedOrDead =
            List.any (\tag -> child tag (Node indi) /= Nothing) [ "DEAT", "BURI" ]
    in
    { withoutDeath
        | death =
            -- ponytail: fixed cutoff, pass in today's year once something else needs the clock
            if not buriedOrDead && Maybe.withDefault 0 (Tree.birthYear withoutDeath) >= 1910 then
                Living

            else
                Died { death = event "DEAT" (Node indi), burial = event "BURI" (Node indi) }
    }


event : String -> Node -> Event
event tag =
    child tag >> eventOf


eventOf : Maybe Node -> Event
eventOf node =
    { date = node |> Maybe.andThen (textOf "DATE") |> Maybe.andThen toDate
    , place = node |> Maybe.andThen (textOf "PLAC")
    }


toSex : String -> Maybe Sex
toSex sex =
    case sex of
        "F" ->
            Just Female

        "M" ->
            Just Male

        "X" ->
            Just OtherSex

        _ ->
            Nothing


type alias Name =
    { given : String
    , callName : Maybe String
    , surname : String
    , suffix : String
    }


{-| "Allan\* Gunnar /Jardén/" is given name "Allan Gunnar", surname
"Jardén". The star marks the name someone went by. A surname may have slashes
of its own, as in "/Berg/Dahl/".
-}
splitName : String -> Name
splitName name =
    let
        ( given, afterGiven ) =
            case String.split "/" name of
                first :: rest ->
                    ( first, rest )

                [] ->
                    ( name, [] )

        ( surname, suffix ) =
            case List.reverse afterGiven of
                last :: ((_ :: _) as reversedSurname) ->
                    ( String.join "/" (List.reverse reversedSurname), last )

                unclosed ->
                    ( String.concat unclosed, "" )

        clean : String -> String
        clean =
            String.replace "*" "" >> String.trim
    in
    { given = clean given
    , callName =
        String.words given
            |> List.filter (String.endsWith "*")
            |> List.head
            |> Maybe.andThen (clean >> Tree.trimmedUnlessBlank)
    , surname = clean surname
    , suffix = clean suffix
    }


{-| Sources written out where they are cited, one to a line, with the event
they are for: "Birth: Parish register". A source that points to a record of
its own is left among the other records.
-}
sourceNotes : Node -> Maybe String
sourceNotes indi =
    let
        citedFor : ( String, String ) -> List String
        citedFor ( tag, label ) =
            child tag indi |> Maybe.map (wordsUnder "SOUR") |> Maybe.withDefault [] |> List.map (\source -> label ++ ": " ++ source)
    in
    (wordsUnder "SOUR" indi
        ++ List.concatMap citedFor [ ( "BIRT", "Birth" ), ( "CHR", "Christening" ), ( "DEAT", "Death" ), ( "BURI", "Burial" ), ( "OCCU", "Occupation" ) ]
    )
        |> String.join "\n"
        |> Tree.trimmedUnlessBlank


isPointer : String -> Bool
isPointer s =
    String.startsWith "@" s && String.endsWith "@" s


countSources : List Node -> Int -> Int
countSources nodes count =
    case nodes of
        (Node node) :: rest ->
            countSources (node.children ++ rest)
                (if node.tag == "SOUR" then
                    count + 1

                 else
                    count
                )

        [] ->
            count


{-| "ABT 12 FEB 1850" becomes "about 12 Feb 1850". Dots stand for a part that
is not known: "... 1850" is only the year, and "... ...." nothing at all.
-}
toDate : String -> Maybe Date
toDate date =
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
    String.words date
        |> dropLeadingDots
        |> List.map (\word -> Dict.get word dateWords |> Maybe.withDefault word)
        |> String.join " "
        |> Date.fromText


dateWords : Dict String String
dateWords =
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
         ]
            ++ List.map (\month -> ( String.toUpper month, month ))
                [ "Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]
        )


toFamily : Node -> Family
toFamily ((Node fam) as node) =
    let
        married : Event
        married =
            event "MARR" node
    in
    { id = fam.xref
    , partners = List.filterMap (\tag -> textOf tag node) [ "HUSB", "WIFE" ]
    , marriage =
        { date = married.date
        , place = married.place
        , note = child "MARR" node |> Maybe.andThen (textOf "TYPE")
        , divorce =
            if child "DIV" node == Nothing then
                NotDivorced

            else
                Divorced (event "DIV" node).date
        }
    , children = List.map nodeValue (children "CHIL" node)
    , unreadGedcom = linesWithoutField 1 familyFields fam.children
    }



-- WHAT HAS NO FIELD


type Field
    = Field
        { tag : String
        , occurrences : OccurrencesRead
        , understood : Node -> Bool
        , nested : List Field
        }


type OccurrencesRead
    = OnlyFirst
    | Every


onlyFirst : String -> List Field -> Field
onlyFirst tag nested =
    Field { tag = tag, occurrences = OnlyFirst, understood = always True, nested = nested }


every : String -> List Field -> Field
every tag nested =
    Field { tag = tag, occurrences = Every, understood = always True, nested = nested }


onlyIf : (Node -> Bool) -> Field -> Field
onlyIf condition (Field field) =
    Field { field | understood = \node -> field.understood node && condition node }


continuations : List Field
continuations =
    [ every "CONT" [], every "CONC" [] ]


firstText : String -> Field
firstText tag =
    onlyFirst tag continuations


everyText : String -> Field
everyText tag =
    every tag continuations |> onlyIf (text >> isPointer >> not)


headFields : List Field
headFields =
    howTheFileWasWritten
        ++ [ onlyFirst "SUBM" []
           , everyText "NOTE"
           , firstText "FILE"
           , onlyFirst "DATE" [ firstText "TIME" ]
           , onlyFirst "SOUR" [ firstText "VERS", firstText "CORP" ] |> onlyIf (child "NAME" >> (==) Nothing)
           ]


howTheFileWasWritten : List Field
howTheFileWasWritten =
    [ onlyFirst "GEDC" [ onlyFirst "VERS" [], onlyFirst "FORM" [] ]
    , onlyFirst "CHAR" [ onlyFirst "VERS" [] ]
    ]


submitterFields : List Field
submitterFields =
    [ firstText "NAME"
    , onlyFirst "ADDR" (continuations ++ List.map firstText addressParts)
    , firstText "PHON"
    , firstText "EMAIL"
    ]


personFields : List Family -> PersonId -> List Field
personFields families id =
    let
        familyLists : (Family -> List PersonId) -> Node -> Bool
        familyLists members family =
            List.any (\listed -> listed.id == nodeValue family && List.member id (members listed)) families

        hasNoSuffix : Node -> Bool
        hasNoSuffix =
            nodeValue >> splitName >> .suffix >> String.isEmpty

        starsOneNameAtMost : Node -> Bool
        starsOneNameAtMost node =
            List.length (String.indexes "*" (nodeValue node)) <= 1
    in
    [ onlyFirst "NAME" [] |> onlyIf hasNoSuffix |> onlyIf starsOneNameAtMost
    , onlyFirst "SEX" [] |> onlyIf (\sex -> toSex (nodeValue sex) /= Nothing || nodeValue sex == "U")
    , eventField "BIRT"
    , eventField "CHR" |> onlyIf hasDateOrPlace
    , eventField "DEAT"
    , eventField "BURI" |> onlyIf hasDateOrPlace
    , onlyFirst "OCCU" (everyText "SOUR" :: continuations)
    , everyText "NOTE"
    , everyText "SOUR"
    , every "FAMC" [] |> onlyIf (familyLists .children)
    , every "FAMS" [] |> onlyIf (familyLists .partners)
    ]


familyFields : List Field
familyFields =
    [ firstText "HUSB"
    , firstText "WIFE"
    , every "CHIL" []
    , onlyFirst "MARR" [ firstText "DATE", firstText "PLAC", firstText "TYPE" ]
        |> onlyIf (\marriage -> hasDateOrPlace marriage || textOf "TYPE" marriage /= Nothing)
        |> onlyIf hasNoWords
    , onlyFirst "DIV" [ firstText "DATE" ] |> onlyIf hasNoWords
    ]


eventField : String -> Field
eventField tag =
    onlyFirst tag [ firstText "DATE", firstText "PLAC", everyText "SOUR" ]
        |> onlyIf hasNoWords


hasNoWords : Node -> Bool
hasNoWords node =
    List.member (nodeValue node) [ "", yesItHappened ]


yesItHappened : String
yesItHappened =
    "Y"


hasDateOrPlace : Node -> Bool
hasDateOrPlace node =
    eventOf (Just node) /= Tree.unknownEvent


linesWithoutField : Int -> List Field -> List Node -> Maybe String
linesWithoutField level fields nodes =
    nodesWithoutField fields nodes
        |> List.concatMap (writtenOut level)
        |> String.join "\n"
        |> Tree.trimmedUnlessBlank


nodesWithoutField : List Field -> List Node -> List Node
nodesWithoutField fields nodes =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    let
        keepUnlessRead : Node -> ( List Node, Set String ) -> ( List Node, Set String )
        keepUnlessRead (Node node) ( kept, seen ) =
            let
                isRead : Field -> Bool
                isRead (Field field) =
                    (field.tag == node.tag)
                        && field.understood (Node node)
                        && (field.occurrences == Every || not (Set.member node.tag seen))

                keptOfNode : List Node
                keptOfNode =
                    case List.filter isRead fields of
                        (Field { nested }) :: _ ->
                            nodesWithoutField nested node.children |> withParentIfAny (Node node)

                        [] ->
                            [ Node node ]
            in
            ( keptOfNode ++ kept, Set.insert node.tag seen )
    in
    List.foldl keepUnlessRead ( [], Set.empty ) nodes
        |> Tuple.first
        |> List.reverse


withParentIfAny : Node -> List Node -> List Node
withParentIfAny (Node parent) nested =
    if List.isEmpty nested then
        []

    else
        [ Node { parent | children = nested } ]


writtenOut : Int -> Node -> List String
writtenOut level (Node node) =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    ([ String.fromInt level, node.xref, node.tag, node.value ]
        |> List.filter (not << String.isEmpty)
        |> String.join " "
    )
        :: List.concatMap (writtenOut (level + 1)) node.children


{-| "C:\\Users\\Allan\\trad.ged" becomes "trad".
-}
treeName : String -> String
treeName path =
    path
        |> String.replace "\\" "/"
        |> String.split "/"
        |> List.reverse
        |> List.head
        |> Maybe.map (String.split "." >> List.head >> Maybe.withDefault "")
        |> Maybe.andThen Tree.trimmedUnlessBlank
        |> Maybe.withDefault "Family tree"


{-| ANSEL puts a combining accent byte before the letter it sits on.
-}
ansel : String -> String
ansel s =
    composeAccents [] (String.toList s)
        |> List.reverse
        |> String.fromList


composeAccents : List Char -> List Char -> List Char
composeAccents acc chars =
    case chars of
        mark :: letter :: rest ->
            case Dict.get (String.fromList [ mark, letter ]) composed of
                Just c ->
                    composeAccents (c :: acc) rest

                Nothing ->
                    composeAccents (mark :: acc) (letter :: rest)

        _ ->
            List.reverse chars ++ acc


{-| ponytail: only the accents Swedish needs, extend from the ANSEL table
(Z39.47) when a file with others turns up.
-}
composed : Dict String Char
composed =
    let
        accent : Char -> String -> String -> List ( String, Char )
        accent mark letters results =
            List.map2 (\l r -> ( String.fromList [ mark, l ], r ))
                (String.toList letters)
                (String.toList results)
    in
    Dict.fromList
        (accent 'á' "aeiouAEIOU" "àèìòùÀÈÌÒÙ"
            ++ accent 'â' "aeiouyAEIOUY" "áéíóúýÁÉÍÓÚÝ"
            ++ accent 'è' "aeiouyAEIOU" "äëïöüÿÄËÏÖÜ"
            ++ accent 'ê' "aA" "åÅ"
        )
