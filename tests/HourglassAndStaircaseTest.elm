module HourglassAndStaircaseTest exposing (suite)

import Dict
import Expect
import Fuzzers
import Layout.Block exposing (ChipAction(..), LaidOut)
import Layout.Hourglass as Hourglass
import Layout.Lines exposing (Box)
import Layout.Staircase as Staircase
import Sample
import Set exposing (Set)
import Test exposing (Test)
import Tree exposing (FamilyId, PersonId, Tree)


suite : Test
suite =
    Test.describe "Hourglass and staircase"
        [ Test.test "centres on the person with the longest line of ancestors" <|
            \() ->
                Tree.youngestWithLongestAncestry Sample.tree
                    |> Expect.equal (Just "lily")
        , Test.test "shows the main person's ancestors and folds their brothers and sisters into chips" <|
            \() ->
                hourglass Set.empty "lily" Sample.tree
                    |> Expect.all
                        [ .layout >> .boxes >> Dict.keys >> Expect.equal (List.sort [ "lily", "grace", "david", "margaret", "raymond", "albert", "ingrid", "thomas", "ellen", "johan", "maria" ])
                        , .chips >> List.map (.action >> unfolds) >> List.sort >> Expect.equal [ ( "albert-ingrid", 1 ), ( "margaret-raymond", 1 ), ( "thomas-ellen", 2 ) ]
                        ]
        , Test.test "unfolding a family shows its children" <|
            \() ->
                hourglass (Set.singleton "thomas-ellen") "lily" Sample.tree
                    |> .layout
                    |> .boxes
                    |> Expect.all [ Dict.member "william" >> Expect.equal True, Dict.member "rose" >> Expect.equal True ]
        , Test.test "the main person's descendants are always shown" <|
            \() ->
                hourglass Set.empty "margaret" Sample.tree
                    |> .layout
                    |> .boxes
                    |> Expect.all (List.map (\id -> Dict.member id >> Expect.equal True) [ "grace", "samuel", "lily", "david" ])
        , Test.test "nothing overlaps, even with every family unfolded" <|
            \() ->
                hourglass (Sample.tree.families |> List.map .id |> Set.fromList) "lily" Sample.tree
                    |> overlaps
                    |> Expect.equal []
        , Test.test "an ancestor reached along two lines is drawn once, and leads there from the other" <|
            \() ->
                hourglass Set.empty "e" cousinsMarry
                    |> Expect.all
                        [ .layout >> .boxes >> Dict.keys >> Expect.equal [ "a", "b", "c", "d", "e", "g1", "g2", "x", "y" ]
                        , .chips >> List.map .action >> List.filter ((/=) (Unfold "g" 1)) >> Expect.equal [ GoTo "g1", GoTo "g2" ]
                        ]
        , Test.test "sideways, generations run left to right, and nothing overlaps" <|
            \() ->
                let
                    result : LaidOut
                    result =
                        Hourglass.sideways (\_ -> { width = 200, height = 50 }) (Sample.tree.families |> List.map .id |> Set.fromList) "lily" Sample.tree

                    left : String -> Float
                    left id =
                        Dict.get id result.layout.boxes |> Maybe.map .x |> Maybe.withDefault -1
                in
                Expect.all
                    [ \_ -> List.map left [ "thomas", "albert", "margaret", "grace", "lily" ] |> isIncreasing |> Expect.equal True
                    , \_ -> overlaps result |> Expect.equal []
                    , \_ -> Dict.get "lily" result.layout.boxes |> Maybe.map (\b -> ( b.width, b.height )) |> Expect.equal (Just ( 200, 50 ))
                    ]
                    ()
        , Test.test "sideways, an only child's line runs straight from where it leaves their parents" <|
            \() ->
                Hourglass.sideways (\_ -> { width = 200, height = 50 }) Set.empty "lily" Sample.tree
                    |> .layout
                    |> .connectors
                    |> List.filter (.joins >> List.member "lily")
                    |> List.concatMap .segments
                    |> List.map (\segment -> segment.y1 == segment.y2)
                    |> Expect.equal [ True, True, True ]
        , Test.test "the packed staircase shows every relative, each child below their parents" <|
            \() ->
                let
                    result : LaidOut
                    result =
                        staircase "lily" Sample.tree

                    top : PersonId -> Float
                    top id =
                        Dict.get id result.layout.boxes |> Maybe.map .y |> Maybe.withDefault -1
                in
                Expect.all
                    [ \_ -> Dict.keys result.layout.boxes |> Expect.equal (Dict.keys Sample.tree.people)
                    , \_ ->
                        Sample.tree.families
                            |> List.concatMap (\family -> List.concatMap (\parent -> List.map (\child -> top parent < top child) family.children) family.partners)
                            |> List.all identity
                            |> Expect.equal True
                    , \_ -> result.layout.bands |> Expect.equal []
                    ]
                    ()
        , Test.fuzz Fuzzers.treeWithSomeone "nothing in the packed staircase overlaps" <|
            \( tree, main ) ->
                staircase main tree
                    |> overlaps
                    |> Expect.equal []
        ]


isIncreasing : List Float -> Bool
isIncreasing values =
    List.map2 (\a b -> a < b) values (List.drop 1 values) |> List.all identity


unfolds : ChipAction -> ( FamilyId, Int )
unfolds action =
    case action of
        Unfold family count ->
            ( family, count )

        GoTo id ->
            ( id, 0 )


hourglass : Set FamilyId -> PersonId -> Tree -> LaidOut
hourglass unfolded main tree =
    Hourglass.downwards (\_ -> { width = 100, height = 50 }) unfolded main tree


staircase : PersonId -> Tree -> LaidOut
staircase main tree =
    Staircase.layout (\_ -> { width = 100, height = 50 }) main tree


overlaps : LaidOut -> List ( Box, Box )
overlaps result =
    let
        all : List Box
        all =
            Dict.values result.layout.boxes ++ List.map .box result.chips

        indexed : List ( Int, Box )
        indexed =
            List.indexedMap Tuple.pair all
    in
    indexed
        |> List.concatMap
            (\( i, a ) ->
                List.filterMap
                    (\( j, b ) ->
                        if i < j && a.x < b.x + b.width && b.x < a.x + a.width && a.y < b.y + b.height && b.y < a.y + a.height then
                            Just ( a, b )

                        else
                            Nothing
                    )
                    indexed
            )


cousinsMarry : Tree
cousinsMarry =
    { name = "Cousins"
    , about = Tree.unknownAbout
    , people = [ "g1", "g2", "a", "b", "x", "y", "c", "d", "e" ] |> List.map (\id -> ( id, Tree.unnamed id )) |> Dict.fromList
    , families =
        [ Sample.familyWithUnknownMarriage "g" [ "g1", "g2" ] [ "a", "b" ]
        , Sample.familyWithUnknownMarriage "ax" [ "a", "x" ] [ "c" ]
        , Sample.familyWithUnknownMarriage "by" [ "b", "y" ] [ "d" ]
        , Sample.familyWithUnknownMarriage "cd" [ "c", "d" ] [ "e" ]
        ]
    }
