module Format.GedcomNode exposing (Line, Node(..), child, children, childrenOf, escape, forest, fromUnread, hasTag, isPointer, lines, mapValue, node, tagOf, text, toLines, value, words)

{-| The lines of a GEDCOM file, nested as their levels say, before anything
is known about what they mean.

Values are kept escaped as in GEDCOM 7: text that starts with an `@` has it
doubled, so that it is not taken for a pointer such as `@I1@`.

-}

import Tree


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


node : String -> String -> List Node -> Node
node tag itsValue nested =
    Node { xref = "", tag = tag, value = itsValue, children = nested }


{-| Lines that are not valid GEDCOM are skipped.
-}
lines : String -> List Line
lines =
    String.lines >> List.filterMap parseLine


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


{-| Lines as nodes, the outermost at `level`.
-}
forest : Int -> List Line -> List Node
forest level =
    gather level [] >> Tuple.first


{-| Gather lines at `level` into nodes, each with the deeper lines after it
as children. Returns the lines left over once a shallower one is reached.
-}
gather : Int -> List Node -> List Line -> ( List Node, List Line )
gather level acc remaining =
    -- IGNORE TCO: only descending a level recurses, and files nest a handful of levels deep
    case remaining of
        line :: rest ->
            if line.level == level then
                let
                    ( nested, afterNested ) =
                        gather (level + 1) [] rest
                in
                gather level
                    (Node { xref = line.xref, tag = line.tag, value = line.value, children = nested } :: acc)
                    afterNested

            else if line.level > level then
                -- A line nested too deep has no parent; drop it.
                gather level acc rest

            else
                ( List.reverse acc, remaining )

        [] ->
            ( List.reverse acc, [] )


{-| What `Tree` keeps as `unreadGedcom`, its outermost lines at `level`.
-}
fromUnread : Int -> Maybe String -> List Node
fromUnread level =
    Maybe.map (lines >> forest level) >> Maybe.withDefault []


{-| A value of several lines goes on in `CONT` lines.
-}
toLines : Int -> Node -> List String
toLines level (Node itself) =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    let
        line : Int -> String -> String -> String -> String
        line itsLevel itsXref itsTag itsValue =
            [ String.fromInt itsLevel, itsXref, itsTag, itsValue ]
                |> List.filter (not << String.isEmpty)
                |> String.join " "

        ( firstLine, moreLines ) =
            case String.lines itself.value of
                first :: more ->
                    ( first, more )

                [] ->
                    ( "", [] )
    in
    line level itself.xref itself.tag firstLine
        :: List.map (line (level + 1) "" "CONT") moreLines
        ++ List.concatMap (toLines (level + 1)) itself.children


tagOf : Node -> String
tagOf (Node itself) =
    itself.tag


hasTag : String -> Node -> Bool
hasTag tag (Node itself) =
    itself.tag == tag


children : String -> Node -> List Node
children tag (Node parent) =
    List.filter (hasTag tag) parent.children


childrenOf : Node -> List Node
childrenOf (Node parent) =
    parent.children


child : String -> Node -> Maybe Node
child tag parent =
    List.head (children tag parent)


value : Node -> String
value (Node itself) =
    itself.value


mapValue : (String -> String) -> Node -> Node
mapValue change (Node itself) =
    Node { itself | value = change itself.value }


{-| The value with its CONT (new line) and CONC (same line) continuations.
-}
text : Node -> String
text (Node itself) =
    List.foldl
        (\(Node part) acc ->
            case part.tag of
                "CONT" ->
                    acc ++ "\n" ++ unescape part.value

                "CONC" ->
                    acc ++ unescape part.value

                _ ->
                    acc
        )
        (unescape itself.value)
        itself.children


{-| The text of a node that has any, rather than pointing elsewhere.
-}
words : Node -> Maybe String
words itself =
    if isPointer (value itself) then
        Nothing

    else
        Tree.trimmedUnlessBlank (text itself)


isPointer : String -> Bool
isPointer s =
    String.length s > 2 && String.startsWith "@" s && String.endsWith "@" s && not (String.startsWith "@@" s)


unescape : String -> String
unescape s =
    if String.startsWith "@@" s then
        String.dropLeft 1 s

    else
        s


{-| Text as the value of a node.
-}
escape : String -> String
escape =
    let
        escapeLine : String -> String
        escapeLine line =
            if String.startsWith "@" line then
                "@" ++ line

            else
                line
    in
    String.filter (not << isBanned) >> String.lines >> List.map escapeLine >> String.join "\n"


{-| Characters GEDCOM 7 allows nowhere in a file. Line ends are left for
`escape` to split on.
-}
isBanned : Char -> Bool
isBanned char =
    let
        code : Int
        code =
            Char.toCode char
    in
    (code < 0x20 && not (List.member char [ '\t', '\n', '\u{000D}' ]))
        || (code >= 0x7F && code <= 0x9F)
        || (code >= 0xD800 && code <= 0xDFFF)
        || (code == 0xFFFE)
        || (code == 0xFFFF)
