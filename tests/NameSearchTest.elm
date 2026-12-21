module NameSearchTest exposing (suite)

import Dict
import Expect
import Fuzz
import Fuzzers
import NameSearch
import Sample
import Test exposing (Test)
import Tree


suite : Test
suite =
    Test.describe "NameSearch"
        [ Test.fuzz (Fuzz.pair Fuzzers.treeWithSomeone Fuzz.bool) "anyone is found by their full name, in either order" <|
            \( ( tree, id ), surnameFirst ) ->
                case Tree.person id tree of
                    Just p ->
                        (if surnameFirst then
                            p.surname ++ " " ++ p.given

                         else
                            p.given ++ " " ++ p.surname
                        )
                            |> (\typed -> NameSearch.matching typed (Dict.values tree.people))
                            |> (\found ->
                                    if String.isEmpty (String.trim (p.given ++ p.surname)) then
                                        Expect.pass

                                    else
                                        Expect.equal True (List.member p found)
                               )

                    Nothing ->
                        Expect.fail "the fuzzer gave someone not in the tree"
        , Test.fuzz (Fuzz.pair Fuzzers.tree Fuzz.string) "finds only from the people given" <|
            \( tree, typed ) ->
                NameSearch.matching typed (Dict.values tree.people)
                    |> List.filter (\found -> Tree.person found.id tree /= Just found)
                    |> Expect.equal []
        , Test.fuzz Fuzzers.tree "typing only spaces finds nobody" <|
            \tree ->
                NameSearch.matching " \t " (Dict.values tree.people)
                    |> Expect.equal []
        , Test.test "the starts of names are enough, in any case, and a surname at birth counts" <|
            \() ->
                [ "ro har", "ingrid lind", "LINDQ", "Hartley ROSE" ]
                    |> List.map (\typed -> NameSearch.matching typed (Dict.values Sample.tree.people) |> List.map .id)
                    |> Expect.equal [ [ "rose" ], [ "ingrid" ], [ "ingrid", "johan", "maria" ], [ "rose" ] ]
        , Test.test "a word inside a name does not count" <|
            \() ->
                NameSearch.matching "artley" (Dict.values Sample.tree.people)
                    |> Expect.equal []
        ]
