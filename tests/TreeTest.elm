module TreeTest exposing (suite)

import Dict
import Expect
import Sample
import Set
import Test exposing (Test)
import Tree exposing (Lineage(..))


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
        , Test.test "the direct line is the person, their ancestors and descendants, without siblings or partners" <|
            \() ->
                Tree.directLine "albert" Sample.tree
                    |> Set.toList
                    |> Expect.equal [ "albert", "ellen", "grace", "lily", "margaret", "peter", "samuel", "thomas" ]
        , Test.test "focusing on ancestors keeps only them and the families joining them" <|
            \() ->
                Tree.focus Ancestors "margaret" Sample.tree
                    |> Expect.all
                        [ .people >> Dict.keys >> Expect.equal [ "albert", "ellen", "ingrid", "johan", "margaret", "maria", "thomas" ]
                        , .families
                            >> List.map (\family -> ( family.partners, family.children ))
                            >> Expect.equal
                                [ ( [ "thomas", "ellen" ], [ "albert" ] )
                                , ( [ "johan", "maria" ], [ "ingrid" ] )
                                , ( [ "albert", "ingrid" ], [ "margaret" ] )
                                ]
                        ]
        , Test.test "focusing on descendants keeps their partners too" <|
            \() ->
                Tree.focus Descendants "margaret" Sample.tree
                    |> .people
                    |> Dict.keys
                    |> Expect.equal [ "david", "grace", "lily", "margaret", "raymond", "samuel" ]
        , Test.test "focusing on both joins ancestors and descendants" <|
            \() ->
                Tree.focus Both "grace" Sample.tree
                    |> .people
                    |> Dict.keys
                    |> Expect.equal [ "albert", "david", "ellen", "grace", "ingrid", "johan", "lily", "margaret", "maria", "raymond", "thomas" ]
        ]
