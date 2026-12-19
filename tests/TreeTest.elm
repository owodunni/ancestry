module TreeTest exposing (suite)

import Expect
import Sample
import Test exposing (Test)
import Tree


suite : Test
suite =
    Test.describe "Tree"
        [ Test.test "surnames lists birth and married names once each" <|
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
