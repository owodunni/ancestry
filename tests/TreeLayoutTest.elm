module TreeLayoutTest exposing (suite)

import Dict
import Expect
import Layout exposing (Box, Layout, StubAction(..))
import Sample
import Set exposing (Set)
import Test exposing (Test)
import Tree exposing (Death(..), Person, PersonId, Tree)
import TreeLayout


suite : Test
suite =
    Test.describe "TreeLayout"
        [ Test.test "centres on the person with the longest line of ancestors" <|
            \() ->
                TreeLayout.mainPerson Sample.tree
                    |> Expect.equal (Just "lily")
        , Test.test "shows the main person's ancestors and folds their brothers and sisters into chips" <|
            \() ->
                hourglass Set.empty "lily" Sample.tree
                    |> Expect.all
                        [ .boxes >> Dict.keys >> Expect.equal (List.sort [ "lily", "grace", "david", "margaret", "raymond", "albert", "ingrid", "thomas", "ellen", "johan", "maria" ])
                        , .stubs >> List.map (.action >> unfolds) >> List.sort >> Expect.equal [ ( [ "albert", "ingrid" ], 1 ), ( [ "margaret", "raymond" ], 1 ), ( [ "thomas", "ellen" ], 2 ) ]
                        ]
        , Test.test "unfolding a family shows its children" <|
            \() ->
                hourglass (Set.singleton [ "thomas", "ellen" ]) "lily" Sample.tree
                    |> .boxes
                    |> Expect.all [ Dict.member "william" >> Expect.equal True, Dict.member "rose" >> Expect.equal True ]
        , Test.test "the main person's descendants are always shown" <|
            \() ->
                hourglass Set.empty "margaret" Sample.tree
                    |> .boxes
                    |> Expect.all (List.map (\id -> Dict.member id >> Expect.equal True) [ "grace", "samuel", "lily", "david" ])
        , Test.test "nothing overlaps, even with every family unfolded" <|
            \() ->
                hourglass (Sample.tree.families |> List.map .partners |> Set.fromList) "lily" Sample.tree
                    |> overlaps
                    |> Expect.equal []
        , Test.test "an ancestor reached along two lines is drawn once, and leads there from the other" <|
            \() ->
                hourglass Set.empty "e" cousinsMarry
                    |> Expect.all
                        [ .boxes >> Dict.keys >> Expect.equal [ "a", "b", "c", "d", "e", "g1", "g2", "x", "y" ]
                        , .stubs >> List.map .action >> List.filter ((/=) (Unfold [ "g1", "g2" ] 1)) >> Expect.equal [ GoTo "g1", GoTo "g2" ]
                        ]
        , Test.test "sideways, generations run left to right, and nothing overlaps" <|
            \() ->
                let
                    result : Layout
                    result =
                        TreeLayout.layout TreeLayout.Sideways (\_ -> { width = 200, height = 50 }) (Sample.tree.families |> List.map .partners |> Set.fromList) "lily" Sample.tree

                    left : String -> Float
                    left id =
                        Dict.get id result.boxes |> Maybe.map .x |> Maybe.withDefault -1
                in
                Expect.all
                    [ \_ -> List.map left [ "thomas", "albert", "margaret", "grace", "lily" ] |> isIncreasing |> Expect.equal True
                    , \_ -> overlaps result |> Expect.equal []
                    , \_ -> Dict.get "lily" result.boxes |> Maybe.map (\b -> ( b.width, b.height )) |> Expect.equal (Just ( 200, 50 ))
                    ]
                    ()
        , Test.test "a missing main person lays out to nothing" <|
            \() ->
                hourglass Set.empty "nobody" Sample.tree
                    |> .boxes
                    |> Expect.equal Dict.empty
        ]


isIncreasing : List Float -> Bool
isIncreasing values =
    List.map2 (\a b -> a < b) values (List.drop 1 values) |> List.all identity


unfolds : StubAction -> ( List PersonId, Int )
unfolds action =
    case action of
        Unfold family count ->
            ( family, count )

        GoTo id ->
            ( [ id ], 0 )


hourglass : Set (List PersonId) -> PersonId -> Tree -> Layout
hourglass unfolded main tree =
    TreeLayout.layout TreeLayout.Downwards (\_ -> { width = 100, height = 50 }) unfolded main tree


overlaps : Layout -> List ( Box, Box )
overlaps result =
    let
        all : List Box
        all =
            Dict.values result.boxes ++ List.map .box result.stubs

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


{-| Two cousins, c and d, marry; their grandparents g1 and g2 are e's
ancestors along both lines.
-}
cousinsMarry : Tree
cousinsMarry =
    let
        somebody : String -> Person
        somebody id =
            { id = id
            , given = id
            , surname = "Cousin"
            , birthSurname = "Cousin"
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
    { name = "Cousins"
    , people = [ "g1", "g2", "a", "b", "x", "y", "c", "d", "e" ] |> List.map (\id -> ( id, somebody id )) |> Dict.fromList
    , families =
        [ { partners = [ "g1", "g2" ], married = Nothing, children = [ "a", "b" ] }
        , { partners = [ "a", "x" ], married = Nothing, children = [ "c" ] }
        , { partners = [ "b", "y" ], married = Nothing, children = [ "d" ] }
        , { partners = [ "c", "d" ], married = Nothing, children = [ "e" ] }
        ]
    }
