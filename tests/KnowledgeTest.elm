module KnowledgeTest exposing (suite)

import Dict
import Expect
import Knowledge exposing (Level(..))
import Sample
import Test exposing (Test)
import Tree exposing (Person, PersonId, Tree)


suite : Test
suite =
    Test.describe "Knowledge"
        [ Test.test "married people are asked for a marriage year, others are not" <|
            \() ->
                ( labels "thomas", labels "william" )
                    |> Expect.equal
                        ( [ "Birth year", "Birthplace", "Death year", "Place of death", "Occupation", "Marriage year", "Sources", "Photo", "Story" ]
                        , [ "Birth year", "Birthplace", "Death year", "Place of death", "Occupation", "Sources", "Photo", "Story" ]
                        )
        , Test.test "the details leave out photo and story" <|
            \() ->
                personOf "thomas"
                    |> Maybe.map (Knowledge.factsExceptPhotoAndStory Sample.tree >> List.map .label)
                    |> Expect.equal (Just [ "Birth year", "Birthplace", "Death year", "Place of death", "Occupation", "Marriage year", "Sources" ])
        , Test.test "a marriage without a year is unknown" <|
            \() ->
                factValue "johan" "Marriage year" |> Expect.equal (Just ( "Unknown", False ))
        , Test.test "the living count as known for death year and place" <|
            \() ->
                ( factValue "grace" "Death year", factValue "grace" "Place of death" )
                    |> Expect.equal ( Just ( "Living", True ), Just ( "Living", True ) )
        , Test.test "one source is not enough to count as sourced" <|
            \() ->
                factValue "david" "Sources" |> Expect.equal (Just ( "1", False ))
        , Test.test "levels follow how much is known" <|
            \() ->
                List.map levelOf [ "johan", "thomas", "david", "maria", "rose", "william" ]
                    |> Expect.equal [ Just Full, Just Middle, Just Middle, Just Sparse, Just Sparse, Just Featured ]
        , Test.test "a well documented person without photo or story is not a full card" <|
            \() ->
                personOf "thomas"
                    |> Maybe.map (\p -> ( Knowledge.knownCount (Knowledge.factsIncludingPhotoAndStory Sample.tree p), Knowledge.featuredOrLevelFromFactsKnown Sample.tree p ))
                    |> Expect.equal (Just ( 7, Middle ))
        , Test.test "featuring overrides what is known, and unfeaturing restores it" <|
            \() ->
                ( setFeatured "maria" True, setFeatured "william" False )
                    |> (\( featured, unfeatured ) ->
                            ( Tree.person "maria" featured |> Maybe.map (Knowledge.featuredOrLevelFromFactsKnown featured)
                            , Tree.person "william" unfeatured |> Maybe.map (Knowledge.featuredOrLevelFromFactsKnown unfeatured)
                            )
                       )
                    |> Expect.equal ( Just Featured, Just Full )
        ]


personOf : String -> Maybe Person
personOf id =
    Tree.person id Sample.tree


labels : String -> List String
labels id =
    personOf id |> Maybe.map (Knowledge.factsIncludingPhotoAndStory Sample.tree >> List.map .label) |> Maybe.withDefault []


factValue : String -> String -> Maybe ( String, Bool )
factValue id label =
    personOf id
        |> Maybe.map (Knowledge.factsIncludingPhotoAndStory Sample.tree)
        |> Maybe.andThen (List.filter (\fact -> fact.label == label) >> List.head)
        |> Maybe.map (\fact -> ( fact.value, fact.known ))


levelOf : String -> Maybe Level
levelOf id =
    personOf id |> Maybe.map (Knowledge.featuredOrLevelFromFactsKnown Sample.tree)


setFeatured : PersonId -> Bool -> Tree
setFeatured id featured =
    { tree | people = Dict.update id (Maybe.map (\p -> { p | featured = featured })) tree.people }


tree : Tree
tree =
    Sample.tree
