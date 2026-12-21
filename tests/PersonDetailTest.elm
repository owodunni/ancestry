module PersonDetailTest exposing (suite)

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
                        PersonDetail.set changed typed p
                in
                PersonDetail.set changed (PersonDetail.shown changed edited) edited
                    |> Expect.equal edited
        , Test.fuzz (Fuzz.triple someone detail fieldText) "setting one detail leaves the others" <|
            \( p, changed, typed ) ->
                let
                    others : Person -> List String
                    others q =
                        List.filter ((/=) changed) allDetails
                            |> List.map (\d -> PersonDetail.shown d q)
                in
                others (PersonDetail.set changed typed p)
                    |> Expect.equal (others p)
        , Test.test "text is trimmed, and an empty field means unknown" <|
            \() ->
                rose
                    |> PersonDetail.set Given "  Rosie "
                    |> PersonDetail.set BirthPlace "   "
                    |> (\p -> ( p.given, p.birthPlace ))
                    |> Expect.equal ( "Rosie", Nothing )
        , Test.test "a year that is not a number leaves the year as it was, and an empty one forgets it" <|
            \() ->
                [ PersonDetail.set Born "about 1897" rose, PersonDetail.set Born "" rose, PersonDetail.set Born " 1898 " rose ]
                    |> List.map .born
                    |> Expect.equal [ Just 1897, Nothing, Just 1898 ]
        , Test.test "a place of death for someone living records them as dead" <|
            \() ->
                { rose | death = Living }
                    |> PersonDetail.set DeathPlace "York"
                    |> .death
                    |> Expect.equal (Died { year = Nothing, place = Just "York" })
        , Test.test "an empty death field leaves the living alive" <|
            \() ->
                { rose | death = Living }
                    |> PersonDetail.set DeathYear ""
                    |> .death
                    |> Expect.equal Living
        , Test.test "unticking living keeps nothing about a death that never was, and ticking it forgets the death" <|
            \() ->
                [ PersonDetail.setLiving False { rose | death = Living }, PersonDetail.setLiving True rose ]
                    |> List.map .death
                    |> Expect.equal [ Died { year = Nothing, place = Nothing }, Living ]
        , Test.test "sources are a count, never below nothing" <|
            \() ->
                [ PersonDetail.set Sources "3" rose, PersonDetail.set Sources "-2" rose, PersonDetail.set Sources "several" rose ]
                    |> List.map .sources
                    |> Expect.equal [ 3, 0, 1 ]
        ]


rose : Person
rose =
    Dict.get "rose" Sample.tree.people
        |> Maybe.withDefault { id = "", given = "", surname = "", birthSurname = "", born = Nothing, birthPlace = Nothing, death = Living, occupation = Nothing, photoUrl = Nothing, story = Nothing, sources = 0, featured = False }


someone : Fuzzer Person
someone =
    Fuzz.map (\( tree, id ) -> Tree.person id tree |> Maybe.withDefault rose) Fuzzers.treeWithSomeone


allDetails : List Detail
allDetails =
    [ Given, Surname, BirthSurname, Born, BirthPlace, DeathYear, DeathPlace, Occupation, PhotoUrl, Story, Sources ]


detail : Fuzzer Detail
detail =
    Fuzz.oneOfValues allDetails


fieldText : Fuzzer String
fieldText =
    Fuzz.oneOf [ Fuzz.string, Fuzz.map String.fromInt Fuzz.int ]
