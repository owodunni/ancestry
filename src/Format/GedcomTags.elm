module Format.GedcomTags exposing (callName, citedFor, exportedOn, featured, headAsImported, imported, isOurs, madeWith, originalFile, program, slashesSpaced, sourceCount, spacesOnce, treeName)

{-| How the files we write say what GEDCOM has no tag for. Tags that start
with `_` are extensions, which other programs skip:

    0 HEAD
    1 SOUR ANCESTRY_CHART
    2 _TREE The Hartley family     the name of the tree, as Ancestry.com has it
    1 _IMPORTED                    the header of the file the tree came from
    2 _MADE_WITH Disgen 8.2a
    2 _EXPORTED_ON 10 Sep 2022
    2 _ORIGINAL_FILE trad.ged
    0 @I1@ INDI
    1 NAME Nils Erik /Ström/
    2 _RUFNAME Nils                the name they went by, as German programs have it
    1 _FEATURED Y                  given a full card on the chart
    1 _SOURCES 4                   how many, when not all of them are listed

-}

import Format.GedcomNode as Node exposing (Node(..))


program : String
program =
    "ANCESTRY_CHART"


treeName : String
treeName =
    "_TREE"


imported : String
imported =
    "_IMPORTED"


madeWith : String
madeWith =
    "_MADE_WITH"


exportedOn : String
exportedOn =
    "_EXPORTED_ON"


originalFile : String
originalFile =
    "_ORIGINAL_FILE"


callName : String
callName =
    "_RUFNAME"


featured : String
featured =
    "_FEATURED"


sourceCount : String
sourceCount =
    "_SOURCES"


{-| Events whose sources the source notes list, and what they call them.
-}
citedFor : List ( String, String )
citedFor =
    [ ( "BIRT", "Birth" ), ( "CHR", "Christening" ), ( "DEAT", "Death" ), ( "BURI", "Burial" ), ( "OCCU", "Occupation" ) ]


isOurs : Node -> Bool
isOurs =
    Node.child "SOUR" >> Maybe.map Node.value >> (==) (Just program)


{-| The header of a file of ours, with what we wrote about that file itself
swapped back for what was known about the one the tree came from.
-}
headAsImported : Node -> Node
headAsImported (Node head) =
    let
        ofImported : List Node
        ofImported =
            Node.children imported (Node head) |> List.concatMap (\(Node node) -> node.children)

        aboutOurFile : Node -> Bool
        aboutOurFile node =
            List.any (\tag -> Node.hasTag tag node) [ "GEDC", "SOUR", "DATE", imported ]
    in
    Node { head | children = List.filter (not << aboutOurFile) head.children ++ ofImported }


{-| A slash in a name marks the surname, so one that belongs to the name is
written as a space there, and only kept in the parts of the name.
-}
slashesSpaced : String -> String
slashesSpaced =
    String.replace "/" " " >> spacesOnce


spacesOnce : String -> String
spacesOnce =
    String.words >> String.join " "
