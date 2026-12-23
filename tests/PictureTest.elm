module PictureTest exposing (suite)

import Expect
import Html.Attributes as Attr
import Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..))
import Page exposing (attribute, button, cardIds, dialog, menuItem, opened, step)
import Picture exposing (Format(..), Theme(..))
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Tree exposing (Lineage(..))


suite : Test
suite =
    let
        preview : Model -> Query.Single Msg
        preview =
            step (OpenDialog (PictureOptions Svg)) >> dialog >> Query.find [ Selector.tag "picture-preview" ]

        withLook : Picture.Look -> Model
        withLook look =
            step (ChangePictureLook look) opened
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
                preview (withLook { theme = Dark, background = False })
                    |> Expect.all
                        [ Query.has [ Selector.class "theme-dark" ]
                        , Query.hasNot [ Selector.class "bg-paper" ]
                        , Query.hasNot [ Selector.class "band" ]
                        ]
        , Test.test "the look is chosen in the dialog, and kept for the next picture" <|
            \() ->
                Expect.all
                    [ step (OpenDialog (PictureOptions Pdf))
                        >> dialog
                        >> Query.find [ Selector.attribute (Attr.type_ "checkbox") ]
                        >> Event.simulate (Event.check False)
                        >> Event.expect (ChangePictureLook { theme = White, background = False })
                    , \_ ->
                        withLook { theme = Paper, background = False }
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
                        opened |> step (FocusOn "margaret" Ancestors) |> step (Select "margaret")
                in
                preview focused
                    |> Expect.all
                        [ Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal (List.length (cardIds focused)))
                        , Query.hasNot [ Selector.class "is-selected" ]
                        , Query.hasNot [ Selector.class "is-faded" ]
                        , Query.hasNot [ Selector.class "branch-toggle" ]
                        , Query.has [ attribute "inert" "" ]
                        ]
        ]
