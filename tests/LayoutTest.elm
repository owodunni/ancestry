module LayoutTest exposing (suite)

import Chart
import Dict exposing (Dict)
import Expect
import Fuzzers
import Layout exposing (Box, Layout)
import Sample
import Test exposing (Test)
import Tree exposing (Death(..), Person, Tree)


suite : Test
suite =
    Test.describe "Layout"
        [ Test.test "generations count down from the oldest, with partners side by side" <|
            \() ->
                Layout.generations Sample.tree
                    |> (\gens -> List.map (\id -> Dict.get id gens) [ "thomas", "maria", "ingrid", "raymond", "david", "lily" ])
                    |> Expect.equal [ Just 0, Just 0, Just 1, Just 2, Just 3, Just 4 ]
        , Test.test "nobody overlaps anybody" <|
            \() ->
                let
                    all : List ( String, Box )
                    all =
                        Dict.toList (sampleBoxes ())
                in
                all
                    |> List.concatMap (\( a, boxA ) -> List.filterMap (\( b, boxB ) -> pairIfOverlapping ( a, boxA ) ( b, boxB )) all)
                    |> Expect.equal []
        , Test.test "partners share a row and children sit below their parents" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    top : String -> Float
                    top id =
                        Dict.get id boxes |> Maybe.map .y |> Maybe.withDefault -1
                in
                Sample.tree.families
                    |> List.concatMap
                        (\family ->
                            List.map (\p -> ( "partners", Just (top p) == List.maximum (List.map top family.partners) )) family.partners
                                ++ List.concatMap (\c -> List.map (\p -> ( "child below parent", top c > top p )) family.partners) family.children
                        )
                    |> List.filter (not << Tuple.second)
                    |> Expect.equal []
        , Test.test "partners sit next to each other, the marriage line joining them" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    gap : String -> String -> Maybe Float
                    gap a b =
                        Maybe.map2 (\left right -> right.x - (left.x + left.width)) (Dict.get a boxes) (Dict.get b boxes)
                in
                List.map (\( a, b ) -> gap a b) [ ( "thomas", "ellen" ), ( "albert", "ingrid" ), ( "margaret", "raymond" ), ( "grace", "david" ) ]
                    |> Expect.equal (List.repeat 4 (Just 40))
        , Test.test "everyone in the tree gets a place, inside the chart" <|
            \() ->
                let
                    result : Layout
                    result =
                        Layout.layout (Chart.sizeOf Sample.tree) Sample.tree
                in
                Dict.values result.boxes
                    |> List.filter (\b -> b.x < 0 || b.y < 0 || b.x + b.width > result.width || b.y + b.height > result.height)
                    |> Expect.all
                        [ Expect.equal []
                        , \_ -> Dict.size result.boxes |> Expect.equal (Dict.size Sample.tree.people)
                        ]
        , Test.test "people born later sit lower, even in lines that are not joined" <|
            \() ->
                let
                    tree : Tree
                    tree =
                        { name = "Two lines"
                        , people = Dict.fromList (List.map (\( id, born ) -> ( id, bornIn born id )) [ ( "old", 1700 ), ( "oldChild", 1730 ), ( "new", 1900 ), ( "newChild", 1930 ) ])
                        , families =
                            [ { id = "f1", partners = [ "old" ], married = Nothing, children = [ "oldChild" ] }
                            , { id = "f2", partners = [ "new" ], married = Nothing, children = [ "newChild" ] }
                            ]
                        }
                in
                Layout.generations tree
                    |> (\gens -> Maybe.map2 (<) (Dict.get "oldChild" gens) (Dict.get "new" gens))
                    |> Expect.equal (Just True)
        , Test.test "a family not joined to the rest sits below it" <|
            \() ->
                let
                    tree : Tree
                    tree =
                        { name = "Hartleys and a stranger"
                        , people = Dict.insert "stranger" (bornIn 1900 "stranger") Sample.tree.people
                        , families = Sample.tree.families
                        }

                    result : Layout
                    result =
                        Layout.layout (Chart.sizeOf tree) tree
                in
                Maybe.map2 (\stranger lowestHartley -> stranger.y > lowestHartley)
                    (Dict.get "stranger" result.boxes)
                    (Dict.remove "stranger" result.boxes |> Dict.values |> List.map (\b -> b.y + b.height) |> List.maximum)
                    |> Expect.equal (Just True)
        , Test.test "siblings sit together, with only their partners between them" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    between : String -> String -> List String
                    between a b =
                        Maybe.map2
                            (\boxA boxB ->
                                boxes
                                    |> Dict.filter (\_ box -> box.y == boxA.y && box.x > min boxA.x boxB.x && box.x < max boxA.x boxB.x)
                                    |> Dict.keys
                            )
                            (Dict.get a boxes)
                            (Dict.get b boxes)
                            |> Maybe.withDefault []
                in
                [ between "william" "albert", between "samuel" "grace" ]
                    |> Expect.equal [ [ "rose" ], [] ]
        , Test.test "an only child sits centred under their parents" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    centre : String -> Float
                    centre id =
                        Dict.get id boxes |> Maybe.map (\b -> b.x + b.width / 2) |> Maybe.withDefault 0

                    rightOf : String -> Float
                    rightOf id =
                        Dict.get id boxes |> Maybe.map (\b -> b.x + b.width) |> Maybe.withDefault 0

                    leftOf : String -> Float
                    leftOf id =
                        Dict.get id boxes |> Maybe.map .x |> Maybe.withDefault 0
                in
                centre "lily"
                    |> Expect.within (Expect.Absolute 1) ((rightOf "grace" + leftOf "david") / 2)
        , Test.test "a child born generations after their siblings still sits under their parents" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        Layout.layout (\_ -> { width = 100, height = 50 }) intermarriedVillage |> .boxes

                    centre : String -> Float
                    centre id =
                        Dict.get id boxes |> Maybe.map (\box -> box.x + box.width / 2) |> Maybe.withDefault 0

                    nearestCouple : String -> Maybe String
                    nearestCouple late =
                        villageHouses
                            |> List.sortBy (\house -> abs (centre (house ++ "Father") - centre late))
                            |> List.head
                in
                villageHouses
                    |> List.filter (\house -> nearestCouple (house ++ "Late") /= Just house)
                    |> Expect.equal []
        , Test.test "families whose sibling bars would overlap draw them at different heights" <|
            \() ->
                Layout.layout (\_ -> { width = 100, height = 50 }) intermarriedVillage
                    |> overlappingBars
                    |> Expect.equal []
        , Test.test "the sample's sibling bars never overlap" <|
            \() ->
                Layout.layout (Chart.sizeOf Sample.tree) Sample.tree
                    |> overlappingBars
                    |> Expect.equal []
        , Test.test "parents that list each other as children still finish" <|
            \() ->
                Layout.generations loop
                    |> Dict.size
                    |> Expect.equal 2
        , Test.test "an empty tree lays out to nothing" <|
            \() ->
                Layout.layout (\_ -> { width = 100, height = 50 }) { name = "", people = Dict.empty, families = [] }
                    |> .boxes
                    |> Expect.equal Dict.empty
        , Test.describe "in any tree"
            [ Test.fuzz Fuzzers.tree "everyone gets a place, inside the chart" <|
                \tree ->
                    let
                        result : Layout
                        result =
                            Layout.layout (Chart.sizeOf tree) tree
                    in
                    Expect.all
                        [ \_ -> Dict.keys result.boxes |> Expect.equal (Dict.keys tree.people)
                        , \_ ->
                            Dict.filter (\_ b -> b.x < 0 || b.y < 0 || b.x + b.width > result.width || b.y + b.height > result.height) result.boxes
                                |> Dict.keys
                                |> Expect.equal []
                        ]
                        ()
            , Test.fuzz Fuzzers.tree "nobody overlaps anybody" <|
                \tree ->
                    let
                        all : List ( String, Box )
                        all =
                            Dict.toList (Layout.layout (Chart.sizeOf tree) tree).boxes
                    in
                    all
                        |> List.concatMap (\( a, boxA ) -> List.filterMap (\( b, boxB ) -> pairIfOverlapping ( a, boxA ) ( b, boxB )) all)
                        |> Expect.equal []
            , Test.fuzz Fuzzers.treeWithOneMarriageEach "children sit below their parents" <|
                \tree ->
                    let
                        boxes : Dict String Box
                        boxes =
                            (Layout.layout (Chart.sizeOf tree) tree).boxes

                        top : String -> Float
                        top id =
                            Dict.get id boxes |> Maybe.map .y |> Maybe.withDefault -1
                    in
                    tree.families
                        |> List.concatMap (\family -> List.concatMap (\child -> List.map (\parent -> ( parent, child )) family.partners) family.children)
                        |> List.filter (\( parent, child ) -> top child <= top parent)
                        |> Expect.equal []
            , Test.fuzz Fuzzers.treeWithOneMarriageEach "sibling bars never overlap" <|
                \tree ->
                    Layout.layout (Chart.sizeOf tree) tree
                        |> overlappingBars
                        |> Expect.equal []
            ]
        ]


sampleBoxes : () -> Dict String Box
sampleBoxes () =
    (Layout.layout (Chart.sizeOf Sample.tree) Sample.tree).boxes


{-| Pairs of families whose sibling bars share a height and some width.
-}
overlappingBars : Layout -> List ( List String, List String )
overlappingBars result =
    let
        bars : List ( List String, ( Float, Float, Float ) )
        bars =
            result.connectors
                |> List.filterMap
                    (\connector ->
                        case connector.segments of
                            [ _, bar, _ ] ->
                                Just ( ( connector.family, bar.y ), ( bar.x, bar.x + bar.length ) )

                            _ ->
                                Nothing
                    )
                |> List.foldl
                    (\( key, ( left, right ) ) ->
                        Dict.update key (Maybe.map (\( l, r ) -> ( min l left, max r right )) >> Maybe.withDefault ( left, right ) >> Just)
                    )
                    Dict.empty
                |> Dict.toList
                |> List.map (\( ( family, y ), ( left, right ) ) -> ( family, ( y, left, right ) ))

        overlap : ( Float, Float, Float ) -> ( Float, Float, Float ) -> Bool
        overlap ( y1, l1, r1 ) ( y2, l2, r2 ) =
            y1 == y2 && l1 <= r2 && l2 <= r1
    in
    bars
        |> List.concatMap
            (\( a, barA ) ->
                List.filterMap
                    (\( b, barB ) ->
                        if a < b && overlap barA barB then
                            Just ( a, b )

                        else
                            Nothing
                    )
                    bars
            )


pairIfOverlapping : ( String, Box ) -> ( String, Box ) -> Maybe ( String, String )
pairIfOverlapping ( a, boxA ) ( b, boxB ) =
    if a < b && boxA.x < boxB.x + boxB.width && boxB.x < boxA.x + boxA.width && boxA.y < boxB.y + boxB.height && boxB.y < boxA.y + boxA.height then
        Just ( a, b )

    else
        Nothing


bornIn : Int -> String -> Person
bornIn year id =
    { id = id
    , given = id
    , surname = "Line"
    , birthSurname = "Line"
    , born = Just year
    , birthPlace = Nothing
    , death = Living
    , occupation = Nothing
    , photoUrl = Nothing
    , story = Nothing
    , sources = 0
    , featured = False
    }


loop : Tree
loop =
    let
        somebody : String -> Person
        somebody id =
            { id = id
            , given = id
            , surname = "Loop"
            , birthSurname = "Loop"
            , born = Nothing
            , birthPlace = Nothing
            , death = Living
            , occupation = Nothing
            , photoUrl = Nothing
            , story = Nothing
            , sources = 0
            , featured = False
            }
    in
    { name = "Loop"
    , people = Dict.fromList [ ( "a", somebody "a" ), ( "b", somebody "b" ) ]
    , families =
        [ { id = "f3", partners = [ "a" ], married = Nothing, children = [ "b" ] }
        , { id = "f4", partners = [ "b" ], married = Nothing, children = [ "a" ] }
        ]
    }


villageHouses : List String
villageHouses =
    [ "a", "b", "c", "d", "e", "f" ]


{-| Houses whose eldest children marry into the next house and have a
child, and whose youngest child is born so late that they share that
grandchild's row, two rows below their parents.
-}
intermarriedVillage : Tree
intermarriedVillage =
    let
        house : Int -> String -> List ( String, Int )
        house index name =
            [ ( name ++ "Father", 1800 + index ), ( name ++ "Mother", 1800 + index ), ( name ++ "Eldest", 1830 + index ), ( name ++ "Late", 1875 ) ]

        pairs : List ( String, String )
        pairs =
            List.map2 Tuple.pair villageHouses (List.drop 1 villageHouses)
    in
    { name = "Village"
    , people =
        (List.concat (List.indexedMap house villageHouses)
            ++ List.map (\( left, right ) -> ( left ++ right ++ "Child", 1862 )) pairs
        )
            |> List.map (\( id, born ) -> ( id, bornIn born id ))
            |> Dict.fromList
    , families =
        List.map (\name -> { id = name, partners = [ name ++ "Father", name ++ "Mother" ], married = Nothing, children = [ name ++ "Eldest", name ++ "Late" ] }) villageHouses
            ++ List.map (\( left, right ) -> { id = left ++ right, partners = [ left ++ "Eldest", right ++ "Eldest" ], married = Nothing, children = [ left ++ right ++ "Child" ] }) pairs
    }
