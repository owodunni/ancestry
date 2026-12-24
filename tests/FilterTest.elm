module FilterTest exposing (suite)

import Branch exposing (Branch(..))
import Expect
import Model exposing (Dialog(..), Model, Msg(..))
import OpenFile exposing (FilterChoice(..), Focus)
import Page exposing (cardIds, dialog, labelledButton, opened, page, step)
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Tree exposing (Lineage(..))


suite : Test
suite =
    let
        filteredBy : List FilterChoice -> Model -> Model
        filteredBy choices model =
            List.foldl (ChooseFilter >> step) model choices

        focusOf : Model -> Maybe Focus
        focusOf =
            .file >> Maybe.andThen .focus

        selected : Model -> Maybe String
        selected =
            .file >> Maybe.andThen OpenFile.selectedPerson

        margaretsParents : Model
        margaretsParents =
            opened |> filteredBy [ ChooseLineage (Just Ancestors), ChooseRelativesOf "margaret", ChooseGenerationsAway (Just 1) ]
    in
    Test.describe "Filtering the chart"
        [ Test.test "opens from the toolbar, once there is someone to filter" <|
            \() ->
                Expect.all
                    [ \() -> page opened |> labelledButton "Filter" |> Event.simulate Event.click |> Event.expect (OpenDialog Filter)
                    , \() -> opened |> step (OpenDialog Filter) |> dialog |> Query.has [ Selector.text "People" ]
                    , \() -> opened |> step (OpenDialog Filter) |> dialog |> Query.hasNot [ Selector.text "Generations away" ]
                    , \() -> margaretsParents |> step (OpenDialog Filter) |> dialog |> Query.has [ Selector.text "Generations away" ]
                    ]
                    ()
        , Test.test "shows only the chosen person's ancestors, no further than chosen, and says so" <|
            \() ->
                Expect.all
                    [ cardIds >> List.length >> Expect.equal 3
                    , page >> Query.has [ Selector.text "Margaret Okafor’s ancestors, up to 1 generation away" ]
                    , filteredBy [ ChooseGenerationsAway Nothing ] >> cardIds >> Expect.equal (cardIds (step (FocusOn "margaret" Ancestors) opened))
                    , filteredBy [ ChooseLineage Nothing ] >> cardIds >> Expect.equal (cardIds opened)
                    ]
                    margaretsParents
        , Test.test "starts from the selected person" <|
            \() ->
                opened
                    |> step (Select "margaret")
                    |> filteredBy [ ChooseLineage (Just Descendants) ]
                    |> focusOf
                    |> Expect.equal (Just { on = "margaret", lineage = Descendants, generationsAway = Nothing })
        , Test.test "shows someone chosen from a hidden branch" <|
            \() ->
                opened
                    |> step (ToggleBranch (DescendantsOf "margaret-raymond"))
                    |> filteredBy [ ChooseLineage (Just Ancestors), ChooseRelativesOf "lily" ]
                    |> cardIds
                    |> List.member "lily"
                    |> Expect.equal True
        , Test.test "closes the panel of someone it leaves out, but not of someone it keeps" <|
            \() ->
                Expect.equal [ Nothing, Just "margaret" ]
                    (List.map
                        (\id -> opened |> step (Select id) |> filteredBy [ ChooseLineage (Just Ancestors), ChooseRelativesOf "margaret" ] |> selected)
                        [ "lily", "margaret" ]
                    )
        , Test.test "the panel's Ancestors button stays pressed with fewer generations" <|
            \() ->
                margaretsParents
                    |> step (Select "margaret")
                    |> Page.sidePanel
                    |> Page.button "Ancestors"
                    |> Event.simulate Event.click
                    |> Event.expect ShowWholeTree
        ]
