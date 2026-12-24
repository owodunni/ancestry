module PictureTest exposing (suite)

import Document exposing (Relative(..))
import Expect
import Html.Attributes as Attr
import Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..))
import Page exposing (attribute, button, cardIds, dialog, menuItem, opened, step)
import Paper exposing (Paper(..), Sheets(..))
import Picture exposing (Cards(..), Choice(..), Format(..), Theme(..))
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Tree exposing (Lineage(..))


suite : Test
suite =
    let
        options : Format -> Model -> Query.Single Msg
        options format =
            step (OpenDialog (PictureOptions format)) >> dialog

        preview : Model -> Query.Single Msg
        preview =
            options Svg >> Query.find [ Selector.tag "picture-preview" ]

        pdf : Model -> Query.Single Msg
        pdf =
            options Pdf

        with : List Picture.Choice -> Model
        with =
            List.foldl (ChoosePictureOption >> step) opened

        showsAsManyCardsAs : Model -> Query.Single Msg -> Expect.Expectation
        showsAsManyCardsAs model =
            showsCards (List.length (cardIds model))

        showsCards : Int -> Query.Single Msg -> Expect.Expectation
        showsCards count =
            Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal count)

        margaretsAncestors : Model
        margaretsAncestors =
            step (FocusOn "margaret" Ancestors) opened
    in
    Test.describe "Saving a picture of the chart"
        [ Test.test "is in the File menu, once there is someone to draw" <|
            \() ->
                Expect.all
                    [ \() -> menuItem MainMenu "Save as PDF…" opened |> Event.simulate Event.click |> Event.expect (OpenDialog (PictureOptions Pdf))
                    , \() -> menuItem MainMenu "Save as SVG…" opened |> Event.simulate Event.click |> Event.expect (OpenDialog (PictureOptions Svg))
                    , \() -> menuItem MainMenu "Save as PDF…" Model.init |> Query.has [ Selector.disabled True ]
                    ]
                    ()
        , Test.test "is in the menu on a phone too" <|
            \() ->
                step (OpenDialog FileMenu) opened
                    |> dialog
                    |> button "Save as PDF…"
                    |> Event.simulate Event.click
                    |> Event.expect (OpenDialog (PictureOptions Pdf))
        , Test.test "starts out white, with its background" <|
            \() ->
                preview opened
                    |> Expect.all
                        [ Query.has [ Selector.class "theme-white" ]
                        , Query.has [ Selector.class "bg-paper" ]
                        , Query.has [ Selector.class "band" ]
                        ]
        , Test.test "the preview takes the chosen colours, and leaves out the background" <|
            \() ->
                preview (with [ ChooseTheme Dark, ShowBackground False ])
                    |> Expect.all
                        [ Query.has [ Selector.class "theme-dark" ]
                        , Query.hasNot [ Selector.class "bg-paper" ]
                        , Query.hasNot [ Selector.class "band" ]
                        ]
        , Test.test "the look is chosen in the dialog, and kept for the next picture" <|
            \() ->
                Expect.all
                    [ pdf
                        >> Query.find [ Selector.attribute (Attr.type_ "checkbox") ]
                        >> Event.simulate (Event.check False)
                        >> Event.expect (ChoosePictureOption (ShowBackground False))
                    , \_ ->
                        with [ ChooseTheme Paper, ShowBackground False ]
                            |> step (OpenDialog (PictureOptions Pdf))
                            |> step CloseDialog
                            |> preview
                            |> Query.has [ Selector.class "theme-paper" ]
                    ]
                    opened
        , Test.test "draws who the chart shows, without the selection or anything to press" <|
            \() ->
                let
                    focused : Model
                    focused =
                        margaretsAncestors |> step (Select "margaret")
                in
                preview focused
                    |> Expect.all
                        [ showsAsManyCardsAs focused
                        , Query.hasNot [ Selector.class "is-selected" ]
                        , Query.hasNot [ Selector.class "is-faded" ]
                        , Query.hasNot [ Selector.class "branch-toggle" ]
                        , Query.has [ attribute "inert" "" ]
                        ]
        , Test.test "a PDF is laid out on paper, an SVG is not" <|
            \() ->
                Expect.all
                    [ preview >> Query.hasNot [ Selector.class "picture-sheet--paper" ]
                    , pdf >> Query.has [ Selector.class "picture-sheet--paper" ]
                    , pdf >> Query.has [ Selector.text "Paper size" ]
                    , pdf >> Query.hasNot [ Selector.class "picture-join" ]
                    ]
                    opened
        , Test.test "shows where several sheets meet, and says how to join them" <|
            \() ->
                with [ ChoosePaper Letter, ChooseSheets (UpTo 2) ]
                    |> pdf
                    |> Expect.all
                        [ Query.findAll [ Selector.class "picture-join" ] >> Query.count (Expect.equal 2)
                        , Query.has [ Selector.containing [ Selector.text "2 sheets, US Letter" ] ]
                        ]
        , Test.test "prints on the paper shown" <|
            \() ->
                with [ ChoosePaper A3 ]
                    |> pdf
                    |> button "Save as PDF"
                    |> Event.simulate Event.click
                    |> Event.toResult
                    |> Result.map
                        (\msg ->
                            case msg of
                                PrintPicture { pageWidth, pageHeight } ->
                                    round (pageWidth + pageHeight)

                                _ ->
                                    0
                        )
                    |> Expect.equal (Ok (297 + 420))
        , Test.test "warns when the text comes out too small to read" <|
            \() ->
                Expect.all
                    [ \() -> with [ ChoosePaper A0 ] |> pdf |> Query.hasNot [ Selector.containing [ Selector.text "too small to read easily" ] ]
                    , \() ->
                        List.range 1 12
                            |> List.foldl (\_ -> step (AddRelative "margaret" Sibling)) opened
                            |> step Relayout
                            |> pdf
                            |> Query.has [ Selector.containing [ Selector.text "too small to read easily" ] ]
                    ]
                    ()
        , Test.test "draws only the chosen person's ancestors, no further than chosen" <|
            \() ->
                let
                    ancestors : Maybe Int -> Query.Single Msg
                    ancestors generationsAway =
                        with [ ChooseLineage (Just Ancestors), ChooseRelativesOf (Just "margaret"), ChooseGenerationsAway generationsAway ]
                            |> preview
                in
                Expect.all
                    [ \() -> ancestors Nothing |> showsAsManyCardsAs margaretsAncestors
                    , \() -> ancestors (Just 1) |> showsCards 3
                    ]
                    ()
        , Test.test "starts from the selected person when choosing whose relatives" <|
            \() ->
                with [ ChooseLineage (Just Ancestors) ]
                    |> step (Select "margaret")
                    |> preview
                    |> showsAsManyCardsAs margaretsAncestors
        , Test.test "a picture of fewer people leaves the chart alone" <|
            \() ->
                with [ ChooseLineage (Just Ancestors), ChooseRelativesOf (Just "margaret") ]
                    |> cardIds
                    |> Expect.equal (cardIds opened)
        , Test.test "small cards show everyone with only names and dates" <|
            \() ->
                with [ ChooseCards SmallCards ]
                    |> preview
                    |> Expect.all
                        [ Query.findAll [ Selector.class "card--sparse" ] >> Query.count (Expect.equal (List.length (cardIds opened)))
                        , Query.hasNot [ Selector.tag "img" ]
                        ]
        ]
