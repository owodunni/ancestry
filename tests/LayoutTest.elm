module LayoutTest exposing (suite)

import Chart
import Dict exposing (Dict)
import Expect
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
        ]


sampleBoxes : () -> Dict String Box
sampleBoxes () =
    (Layout.layout (Chart.sizeOf Sample.tree) Sample.tree).boxes


pairIfOverlapping : ( String, Box ) -> ( String, Box ) -> Maybe ( String, String )
pairIfOverlapping ( a, boxA ) ( b, boxB ) =
    if a < b && boxA.x < boxB.x + boxB.width && boxB.x < boxA.x + boxA.width && boxA.y < boxB.y + boxB.height && boxB.y < boxA.y + boxA.height then
        Just ( a, b )

    else
        Nothing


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
        [ { partners = [ "a" ], married = Nothing, children = [ "b" ] }
        , { partners = [ "b" ], married = Nothing, children = [ "a" ] }
        ]
    }
