module TreeTest exposing (suite)

import Expect
import Sample
import Set
import Test exposing (Test)
import Tree


suite : Test
suite =
    Test.describe "Tree"
        [ Test.test "ancestors follow both parents all the way up" <|
            \() ->
                Tree.ancestors "lily" Sample.tree
                    |> Expect.equal
                        (Set.fromList [ "grace", "david", "margaret", "raymond", "albert", "ingrid", "thomas", "ellen", "johan", "maria" ])
        , Test.test "someone with no known parents has no ancestors" <|
            \() ->
                Tree.ancestors "raymond" Sample.tree |> Expect.equal Set.empty
        , Test.test "a surname's bearers include those born with it and those who married into it" <|
            \() ->
                Tree.bearersOfSurname "Okafor" Sample.tree
                    |> Expect.equal (Set.fromList [ "raymond", "margaret", "samuel", "grace" ])
        , Test.test "surnames lists birth and married names once each" <|
            \() ->
                Tree.surnames Sample.tree
                    |> Expect.equal [ "Byrne", "Chen", "Hartley", "Lindqvist", "Okafor", "Svensson" ]
        , Test.test "featuring someone changes only them" <|
            \() ->
                Sample.tree
                    |> Tree.setFeatured "rose" True
                    |> (\tree -> List.filterMap (\id -> Tree.person id tree |> Maybe.map .featured) [ "rose", "albert" ])
                    |> Expect.equal [ True, False ]
        ]
