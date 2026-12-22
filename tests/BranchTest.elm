module BranchTest exposing (suite)

import Branch exposing (Branch(..))
import Chart.BranchToggle exposing (Toggle)
import Dict
import Expect
import Fuzz exposing (Fuzzer)
import Fuzzers
import Layout
import Sample
import Set exposing (Set)
import Test exposing (Test)
import Tree exposing (PersonId, Tree)


suite : Test
suite =
    Test.describe "Branch"
        [ Test.test "hiding someone's ancestors hides the whole family they came from" <|
            \() ->
                hiddenFromSample [ AncestorsOf "albert" ]
                    |> Expect.equal [ "ellen", "rose", "thomas", "william" ]
        , Test.test "hiding a couple's descendants hides those they married too" <|
            \() ->
                hiddenFromSample [ DescendantsOf "margaret-raymond" ]
                    |> Expect.equal [ "david", "grace", "lily", "samuel" ]
        , Test.test "a relative who married back into the part still shown stays" <|
            \() ->
                let
                    sample : Tree
                    sample =
                        Sample.tree

                    cousins : Tree
                    cousins =
                        { sample | families = Sample.familyWithUnknownMarriage "peter-lily" [ "peter", "lily" ] [] :: sample.families }
                in
                Branch.hideAll [ DescendantsOf "grace-david" ] cousins
                    |> hiddenFrom cousins
                    |> Expect.equal [ "lily" ]
        , Test.test "toggles are for people with a family of their own to keep, and couples with children" <|
            \() ->
                togglesOf [] Sample.tree
                    |> List.map .branch
                    |> Expect.equal
                        [ DescendantsOf "thomas-ellen"
                        , AncestorsOf "albert"
                        , DescendantsOf "johan-maria"
                        , AncestorsOf "ingrid"
                        , DescendantsOf "albert-ingrid"
                        , AncestorsOf "margaret"
                        , DescendantsOf "margaret-raymond"
                        , AncestorsOf "grace"
                        , DescendantsOf "grace-david"
                        ]
        , Test.describe "in any tree, any toggle"
            [ Test.fuzz treeAndToggle "hides someone, and leaves its plus to show them again" <|
                \( tree, chosen ) ->
                    case chosen of
                        Just { branch } ->
                            Expect.all
                                [ \_ -> hiddenFrom tree (Branch.hideAll [ branch ] tree) |> Expect.notEqual []
                                , \_ -> togglesOf [ branch ] tree |> List.filter .hidden |> List.map .branch |> Expect.equal [ branch ]
                                ]
                                ()

                        Nothing ->
                            Expect.pass
            , Test.fuzz treeAndToggle "hides the whole line it names" <|
                \( tree, chosen ) ->
                    case chosen of
                        Just { branch } ->
                            Set.diff (lineOf branch tree) (Set.fromList (hiddenFrom tree (Branch.hideAll [ branch ] tree)))
                                |> Expect.equal Set.empty

                        Nothing ->
                            Expect.pass
            , Test.fuzz (Fuzz.pair treeAndToggle (Fuzz.intRange 0 20)) "can be undone for anyone it hides" <|
                \( ( tree, chosen ), index ) ->
                    case chosen of
                        Just { branch } ->
                            hiddenFrom tree (Branch.hideAll [ branch ] tree)
                                |> Fuzzers.nthWrappingAround index
                                |> Maybe.map (\id -> Branch.withoutThoseHiding id tree [ branch ])
                                |> Expect.equal (Just [])

                        Nothing ->
                            Expect.pass
            ]
        ]


hiddenFromSample : List Branch -> List PersonId
hiddenFromSample branches =
    Branch.hideAll branches Sample.tree |> hiddenFrom Sample.tree


hiddenFrom : Tree -> Tree -> List PersonId
hiddenFrom whole shown =
    Dict.diff whole.people shown.people |> Dict.keys


togglesOf : List Branch -> Tree -> List Toggle
togglesOf hidden tree =
    Chart.BranchToggle.all
        { whole = tree
        , hidden = hidden
        , layout = Layout.layout (\_ -> { width = 100, height = 50 }) (Branch.hideAll hidden tree)
        }


lineOf : Branch -> Tree -> Set PersonId
lineOf branch tree =
    case branch of
        AncestorsOf id ->
            Set.remove id (Tree.ancestorsOf id tree)

        DescendantsOf familyId ->
            tree.families
                |> List.filter (\family -> family.id == familyId)
                |> List.concatMap .children
                |> List.foldl (\child -> Set.union (Tree.descendantsOf child tree)) Set.empty


treeAndToggle : Fuzzer ( Tree, Maybe Toggle )
treeAndToggle =
    Fuzz.map2 (\tree index -> ( tree, Fuzzers.nthWrappingAround index (togglesOf [] tree) ))
        Fuzzers.tree
        (Fuzz.intRange 0 20)
