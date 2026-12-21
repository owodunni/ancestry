module Format.Gedcom exposing (latin1, parse)

{-| Reads a GEDCOM 5.5 file into a `Tree`.

What the tree has a field for is read into it. Everything else is kept as
lines of GEDCOM under `otherRecords`, on the person or family it belongs to or
on the tree, so that nothing in the file is lost.

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Date exposing (Date)
import Dict exposing (Dict)
import Set
import Tree exposing (About, Death(..), Divorce(..), Event, Family, Person, Sex(..), Tree)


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
                Ok
                    { name = treeName (value "FILE" head)
                    , about = toAbout head rest
                    , people =
                        rest
                            |> List.filter (hasTag "INDI")
                            |> List.map (toPerson >> (\p -> ( p.id, p )))
                            |> Dict.fromList
                    , families =
                        rest
                            |> List.filter (hasTag "FAM")
                            |> List.map toFamily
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
    child tag >> Maybe.andThen (text >> Tree.knownText)


toAbout : Node -> List Node -> About
toAbout head records =
    let
        submitter : Node
        submitter =
            List.filter (hasTag "SUBM") records
                |> List.head
                |> Maybe.withDefault (Node { xref = "", tag = "SUBM", value = "", children = [] })

        joined : String -> List (Maybe String) -> Maybe String
        joined separator =
            List.filterMap identity >> String.join separator >> Tree.knownText

        program : Maybe Node
        program =
            child "SOUR" head

        ofProgram : String -> Maybe String
        ofProgram tag =
            Maybe.andThen (textOf tag) program

        date : Maybe Node
        date =
            child "DATE" head
    in
    { description = joined "\n\n" (List.map (text >> Tree.knownText) (children "NOTE" head))
    , author = textOf "NAME" submitter
    , address =
        child "ADDR" submitter
            |> Maybe.andThen
                (\address ->
                    joined "\n" (Tree.knownText (text address) :: List.map (\tag -> textOf tag address) addressParts)
                )
    , phone = textOf "PHON" submitter
    , email = textOf "EMAIL" submitter
    , madeWith =
        joined ", "
            [ joined " " [ firstKnown [ ofProgram "NAME", textOf "SOUR" head ], ofProgram "VERS" ]
            , ofProgram "CORP"
            ]
    , exportedOn = joined " " [ textOf "DATE" head |> Maybe.andThen toDate |> Maybe.map Date.toText, Maybe.andThen (textOf "TIME") date ]
    , originalFile = textOf "FILE" head
    , otherRecords =
        (head :: records)
            |> List.filter (\record -> not (List.any (\tag -> hasTag tag record) [ "INDI", "FAM", "TRLR" ]))
            |> unread 0 [ readFirst "HEAD" headReads, readFirst "SUBM" submitterReads ]
    }


firstKnown : List (Maybe a) -> Maybe a
firstKnown =
    List.filterMap identity >> List.head


addressParts : List String
addressParts =
    [ "ADR1", "ADR2", "ADR3", "CITY", "STAE", "POST", "CTRY" ]


toPerson : Node -> Person
toPerson (Node indi) =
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
                , burial = event "BURI" (Node indi)
                , occupation = textOf "OCCU" (Node indi)
                , story =
                    children "NOTE" (Node indi)
                        |> List.map text
                        |> List.filter (not << isPointer)
                        |> List.filterMap Tree.knownText
                        |> String.join "\n\n"
                        |> Tree.knownText
                , sources = countSources indi.children 0
                , sourceNotes = sourceNotes (Node indi)
                , otherRecords = unread 1 personReads indi.children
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
                Died (event "DEAT" (Node indi))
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
            |> Maybe.andThen (clean >> Tree.knownText)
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
        cited : Node -> List String
        cited =
            children "SOUR" >> List.map text >> List.filter (not << isPointer) >> List.filterMap Tree.knownText

        citedFor : ( String, String ) -> List String
        citedFor ( tag, label ) =
            child tag indi |> Maybe.map cited |> Maybe.withDefault [] |> List.map (\source -> label ++ ": " ++ source)
    in
    (cited indi
        ++ List.concatMap citedFor [ ( "BIRT", "Birth" ), ( "CHR", "Christening" ), ( "DEAT", "Death" ), ( "BURI", "Burial" ), ( "OCCU", "Occupation" ) ]
    )
        |> String.join "\n"
        |> Tree.knownText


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
    , otherRecords = unread 1 familyReads fam.children
    }



-- WHAT HAS NO FIELD


{-| Lines that are read into a field of ours, with the lines nested in them
that are. Only the first line with the tag is read, unless `every` one is.
-}
type Read
    = Read
        { tag : String
        , every : Bool
        , understood : Node -> Bool
        , nested : List Read
        }


readFirst : String -> List Read -> Read
readFirst tag nested =
    Read { tag = tag, every = False, understood = always True, nested = nested }


readEvery : String -> List Read -> Read
readEvery tag nested =
    Read { tag = tag, every = True, understood = always True, nested = nested }


onlyIf : (Node -> Bool) -> Read -> Read
onlyIf understood (Read read) =
    Read { read | understood = understood }


continuations : List Read
continuations =
    [ readEvery "CONT" [], readEvery "CONC" [] ]


readText : String -> Read
readText tag =
    readFirst tag continuations


readNotPointers : String -> Read
readNotPointers tag =
    readEvery tag continuations |> onlyIf (text >> isPointer >> not)


headReads : List Read
headReads =
    -- GEDC and CHAR only tell how the file itself was written.
    [ readFirst "GEDC" [ readFirst "VERS" [], readFirst "FORM" [] ]
    , readFirst "CHAR" [ readFirst "VERS" [] ]
    , readFirst "SUBM" []
    , readEvery "NOTE" continuations
    , readText "FILE"
    , readFirst "DATE" [ readText "TIME" ]
    , readFirst "SOUR" [ readText "VERS", readText "CORP" ] |> onlyIf (child "NAME" >> (==) Nothing)
    ]


submitterReads : List Read
submitterReads =
    [ readText "NAME"
    , readFirst "ADDR" (continuations ++ List.map readText addressParts)
    , readText "PHON"
    , readText "EMAIL"
    ]


personReads : List Read
personReads =
    [ readFirst "NAME" [] |> onlyIf (nodeValue >> splitName >> .suffix >> String.isEmpty)
    , readFirst "SEX" [] |> onlyIf (\sex -> toSex (nodeValue sex) /= Nothing || nodeValue sex == "U")
    , readEvent "BIRT"
    , readEvent "CHR" |> onlyIf hasDateOrPlace
    , readEvent "DEAT"
    , readEvent "BURI" |> onlyIf hasDateOrPlace
    , readFirst "OCCU" (readNotPointers "SOUR" :: continuations)
    , readNotPointers "NOTE"
    , readNotPointers "SOUR"
    , readEvery "FAMC" []
    , readEvery "FAMS" []
    ]


familyReads : List Read
familyReads =
    [ readText "HUSB"
    , readText "WIFE"
    , readEvery "CHIL" []
    , readFirst "MARR" [ readText "DATE", readText "PLAC", readText "TYPE" ]
        |> onlyIf (\marriage -> hasDateOrPlace marriage || textOf "TYPE" marriage /= Nothing)
    , readFirst "DIV" [ readText "DATE" ]
    ]


readEvent : String -> Read
readEvent tag =
    readFirst tag [ readText "DATE", readText "PLAC", readNotPointers "SOUR" ]


hasDateOrPlace : Node -> Bool
hasDateOrPlace node =
    eventOf (Just node) /= Tree.unknownEvent


unread : Int -> List Read -> List Node -> Maybe String
unread level reads nodes =
    unreadNodes reads nodes
        |> List.concatMap (writtenOut level)
        |> String.join "\n"
        |> Tree.knownText


{-| A line with something unread nested in it is kept too, to say what that
belongs to.
-}
unreadNodes : List Read -> List Node -> List Node
unreadNodes reads nodes =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    List.foldl
        (\(Node node) ( kept, seen ) ->
            ( case List.filter (\(Read read) -> read.tag == node.tag) reads of
                (Read read) :: _ ->
                    if read.understood (Node node) && (read.every || not (Set.member node.tag seen)) then
                        case unreadNodes read.nested node.children of
                            [] ->
                                kept

                            nested ->
                                Node { node | children = nested } :: kept

                    else
                        Node node :: kept

                [] ->
                    Node node :: kept
            , Set.insert node.tag seen
            )
        )
        ( [], Set.empty )
        nodes
        |> Tuple.first
        |> List.reverse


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
        |> Maybe.andThen Tree.knownText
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
