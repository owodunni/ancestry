module Format.Gedcom exposing (latin1, parse)

{-| Reads a GEDCOM 5.5 file into a `Tree`.

Only the records the tree can show are read: people (name, sex is ignored,
birth or christening, death, occupation, notes, sources) and families
(partners, marriage, children). Everything else is skipped.

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Dict exposing (Dict)
import Tree exposing (Death(..), Family, Person, Tree)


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
        records : List Node
        records =
            file
                |> String.lines
                |> List.filterMap parseLine
                |> forest 0 []
                |> Tuple.first
    in
    case records of
        (Node head) :: _ ->
            if head.tag == "HEAD" then
                let
                    decode : String -> String
                    decode =
                        if value "CHAR" (Node head) == "ANSEL" then
                            ansel

                        else
                            identity
                in
                Ok
                    { name = treeName (value "FILE" (Node head))
                    , people =
                        records
                            |> List.filter (hasTag "INDI")
                            |> List.map (toPerson decode)
                            |> List.map (\p -> ( p.id, p ))
                            |> Dict.fromList
                    , families =
                        records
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


nonEmpty : String -> Maybe String
nonEmpty s =
    if String.isEmpty (String.trim s) then
        Nothing

    else
        Just (String.trim s)


toPerson : (String -> String) -> Node -> Person
toPerson decode (Node indi) =
    let
        ( given, surname ) =
            splitName (decode (value "NAME" (Node indi)))

        event : String -> Maybe Node
        event tag =
            child tag (Node indi)

        birth : Maybe Node
        birth =
            case event "BIRT" of
                Just b ->
                    Just b

                Nothing ->
                    event "CHR"

        born : Maybe Int
        born =
            Maybe.andThen (value "DATE" >> year) birth

        place : Maybe Node -> Maybe String
        place =
            Maybe.andThen (value "PLAC" >> decode >> nonEmpty)
    in
    { id = indi.xref
    , given = given
    , surname = surname
    , birthSurname = surname
    , born = born
    , birthPlace = place birth
    , death =
        case event "DEAT" of
            Just d ->
                Died { year = year (value "DATE" d), place = place (Just d) }

            Nothing ->
                -- ponytail: fixed cutoff, pass in today's year once something else needs the clock
                if Maybe.withDefault 0 born >= 1910 then
                    Living

                else
                    Died { year = Nothing, place = Nothing }
    , occupation = nonEmpty (decode (value "OCCU" (Node indi)))
    , photoUrl = Nothing
    , story =
        children "NOTE" (Node indi)
            |> List.map (text >> decode >> String.trim)
            |> List.filter (not << String.isEmpty)
            |> String.join "\n\n"
            |> nonEmpty
    , sources = countSources indi.children 0
    , featured = False
    }


{-| "Allan\* Gunnar /Jardén/" is given name "Allan Gunnar", surname
"Jardén". The star marks the name someone went by.
-}
splitName : String -> ( String, String )
splitName name =
    case String.split "/" (String.replace "*" "" name) of
        given :: surname :: _ ->
            ( String.trim given, String.trim surname )

        _ ->
            ( String.trim (String.replace "*" "" name), "" )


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


{-| The year from a date such as "12 FEB 1850", "ABT 1850" or
"BET 1850 AND 1860" (the first year is taken).
-}
year : String -> Maybe Int
year date =
    date
        |> String.words
        |> List.map (String.filter Char.isDigit)
        |> List.filter (\digits -> String.length digits >= 3)
        |> List.head
        |> Maybe.andThen String.toInt


toFamily : Node -> Family
toFamily ((Node { xref }) as fam) =
    { id = xref
    , partners = List.filterMap (\tag -> nonEmpty (value tag fam)) [ "HUSB", "WIFE" ]
    , married = child "MARR" fam |> Maybe.andThen (value "DATE" >> year)
    , children = List.map nodeValue (children "CHIL" fam)
    }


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
        |> Maybe.andThen nonEmpty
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
