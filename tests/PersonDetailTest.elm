module PersonDetailTest exposing (suite)

import Date
import Dict
import Expect
import Fuzz exposing (Fuzzer)
import Fuzzers
import PersonDetail exposing (Detail(..))
import Sample
import Test exposing (Test)
import Tree exposing (Death(..), Person)


suite : Test
suite =
    Test.describe "PersonDetail"
        [ Test.fuzz (Fuzz.triple someone detail fieldText) "setting a detail to what its field then shows changes nothing" <|
            \( p, changed, typed ) ->
                let
                    edited : Person
                    edited =
                        (PersonDetail.field changed).set typed p
                in
                (PersonDetail.field changed).set ((PersonDetail.field changed).shown edited) edited
                    |> Expect.equal edited
        , Test.fuzz (Fuzz.triple someone detail fieldText) "setting one detail leaves the others" <|
            \( p, changed, typed ) ->
                let
                    others : Person -> List String
                    others q =
                        List.filter ((/=) changed) allDetails
                            |> List.map (\d -> (PersonDetail.field d).shown q)
                in
                others ((PersonDetail.field changed).set typed p)
                    |> Expect.equal (others p)
        , Test.test "text is trimmed, and an empty field means unknown" <|
            \() ->
                rose
                    |> (PersonDetail.field Given).set "  Rosie "
                    |> (PersonDetail.field BirthPlace).set "   "
                    |> (\p -> ( p.given, p.birthPlace ))
                    |> Expect.equal ( "Rosie", Nothing )
        , Test.test "a date is kept in any words, and an empty one is forgotten" <|
            \() ->
                [ (PersonDetail.field BirthDate).set "about 1897 " rose, (PersonDetail.field BirthDate).set "" rose, (PersonDetail.field BirthDate).set " 1898 " rose ]
                    |> List.map .born
                    |> Expect.equal [ Date.fromText "about 1897", Nothing, Just (Date.fromYear 1898) ]
        , Test.test "a place of death for someone living records them as dead" <|
            \() ->
                { rose | death = Living }
                    |> (PersonDetail.field DeathPlace).set "York"
                    |> .death
                    |> Expect.equal (Died { death = { date = Nothing, place = Just "York" }, burial = Tree.unknownEvent })
        , Test.test "an empty death field leaves the living alive" <|
            \() ->
                { rose | death = Living }
                    |> (PersonDetail.field DeathDate).set ""
                    |> .death
                    |> Expect.equal Living
        , Test.test "unticking living keeps nothing about a death that never was, and ticking it forgets the death" <|
            \() ->
                [ PersonDetail.setLiving False { rose | death = Living }, PersonDetail.setLiving True rose ]
                    |> List.map .death
                    |> Expect.equal [ Died Tree.unknownDeathAndBurial, Living ]
        , Test.test "sources are a count, never below nothing" <|
            \() ->
                [ (PersonDetail.field Sources).set "3" rose, (PersonDetail.field Sources).set "-2" rose, (PersonDetail.field Sources).set "several" rose ]
                    |> List.map .sources
                    |> Expect.equal [ 3, 0, 1 ]
        ]


rose : Person
rose =
    Dict.get "rose" Sample.tree.people
        |> Maybe.withDefault (Tree.unnamed "rose")


someone : Fuzzer Person
someone =
    Fuzz.map (\( tree, id ) -> Tree.person id tree |> Maybe.withDefault rose) Fuzzers.treeWithSomeone


allDetails : List Detail
allDetails =
    [ Given, CallName, Surname, BirthSurname, BirthDate, BirthPlace, ChristeningDate, ChristeningPlace, DeathDate, DeathPlace, BurialDate, BurialPlace, Occupation, Story, Sources, SourceNotes ]


detail : Fuzzer Detail
detail =
    Fuzz.oneOfValues allDetails


fieldText : Fuzzer String
fieldText =
    Fuzz.oneOf [ Fuzz.string, Fuzz.map String.fromInt Fuzz.int ]
