module TreeTest exposing (suite)

import Dict
import Expect
import Fuzz exposing (Fuzzer)
import Fuzzers
import Sample
import Set exposing (Set)
import Test exposing (Test)
import Tree exposing (Lineage(..), PersonId, Tree)


suite : Test
suite =
    Test.describe "Tree"
        [ Test.test "surnames lists birth and married names once each" <|
            \() ->
                Tree.surnames Sample.tree
                    |> Expect.equal [ "Byrne", "Chen", "Hartley", "Lindqvist", "Okafor", "Svensson" ]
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
        , Test.describe "focusing on anyone in any tree"
            [ Test.fuzz anyFocus "keeps them" <|
                \( chosen, ( tree, id ) ) ->
                    Tree.focus chosen id tree
                        |> Tree.person id
                        |> Expect.equal (Tree.person id tree)
            , Test.fuzz anyFocus "leaves only families of people still in the tree" <|
                \( chosen, ( tree, id ) ) ->
                    Tree.focus chosen id tree
                        |> strangersInFamilies
                        |> Expect.equal []
            , Test.fuzz anyFocus "twice is the same as once" <|
                \( chosen, ( tree, id ) ) ->
                    let
                        once : Tree
                        once =
                            Tree.focus chosen id tree
                    in
                    Tree.focus chosen id once
                        |> Expect.equal once
            , Test.fuzz Fuzzers.treeWithSomeone "on both keeps exactly the ancestors and the descendants" <|
                \( tree, id ) ->
                    Tree.focus Both id tree
                        |> people
                        |> Expect.equal (Set.union (people (Tree.focus Ancestors id tree)) (people (Tree.focus Descendants id tree)))
            , Test.fuzz Fuzzers.treeWithSomeone "on both keeps their whole direct line" <|
                \( tree, id ) ->
                    Set.diff (Tree.directLine id tree) (people (Tree.focus Both id tree))
                        |> Expect.equal Set.empty
            ]
        ]


anyFocus : Fuzzer ( Lineage, ( Tree, PersonId ) )
anyFocus =
    Fuzz.pair (Fuzz.oneOfValues [ Ancestors, Descendants, Both ]) Fuzzers.treeWithSomeone


strangersInFamilies : Tree -> List PersonId
strangersInFamilies tree =
    List.concatMap (\family -> family.partners ++ family.children) tree.families
        |> List.filter (\member -> not (Dict.member member tree.people))


people : Tree -> Set Tree.PersonId
people tree =
    Set.fromList (Dict.keys tree.people)
