module ChartTest exposing (suite)

import Chart exposing (ZoomDetail(..))
import Chart.Card
import Date
import Expect
import Html.Attributes as Attr
import Layout
import Sample
import Test exposing (Test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Tree exposing (Divorce(..), Marriage, PersonId, Tree)


suite : Test
suite =
    Test.describe "Chart"
        [ Test.test "cards show less the further out the zoom" <|
            \() ->
                List.map Chart.zoomDetail [ 2, 1, 0.6, 0.4, 0.25, 0.1 ]
                    |> Expect.equal [ AllDetails, AllDetails, AllDetails, NamesOnly, NamesOnly, ShapeOnly ]
        , Test.test "far out, the chart shows only the shape of the family" <|
            \() ->
                Chart.view (atZoom 0.1)
                    |> Query.fromHtml
                    |> Query.has [ Selector.class "chart--shape" ]
        , Test.test "cards change detail only once the zoom settles" <|
            \() ->
                Chart.view { config | camera = { x = 0, y = 0, zoom = 0.1 }, moving = True }
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.has [ Selector.class "chart--close" ]
                        , Query.find [ Selector.class "chart" ] >> Query.has [ Selector.class "is-moving" ]
                        ]
        , Test.test "the camera moves and scales the chart as one" <|
            \() ->
                Chart.view { config | camera = { x = 10, y = -20, zoom = 0.5 } }
                    |> Query.fromHtml
                    |> Query.find [ Selector.class "chart" ]
                    |> Query.has
                        [ Selector.attribute
                            (Attr.attribute "style"
                                ("width:"
                                    ++ String.fromFloat config.layout.width
                                    ++ "px;height:"
                                    ++ String.fromFloat config.layout.height
                                    ++ "px;--settled-zoom:1;transform:translate(10px,-20px) scale(0.5)"
                                )
                            )
                        ]
        , Test.test "the bands follow the camera, across the whole view" <|
            \() ->
                Chart.view { config | camera = { x = 10, y = -20, zoom = 0.5 } }
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "band" ]
                    |> Query.first
                    |> Query.has [ Selector.attribute (Attr.style "top" "-22px") ]
        , Test.test "each row is labelled with when its people were born" <|
            \() ->
                Chart.view (atZoom 1)
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "band-label" ]
                    |> Query.count (Expect.equal 5)
        , Test.test "far out, rows too thin for a label leave it out" <|
            \() ->
                Chart.view (atZoom 0.05)
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "band-label" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "cards are coloured by the family they were born into" <|
            \() ->
                Chart.view (atZoom 1)
                    |> Query.fromHtml
                    |> Query.find [ Selector.class "card", Selector.containing [ Selector.text "Ellen " ] ]
                    |> Query.has [ Selector.class "house-1" ]
        , Test.test "a marriage hangs below the couple, in words for screen readers" <|
            \() ->
                Chart.view (atZoom 1)
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.findAll [ Selector.class "marriage" ] >> Query.count (Expect.equal 4)
                        , Query.find [ Selector.class "marriage", Selector.attribute (Attr.attribute "aria-label" "Married 1889") ] >> Query.has [ Selector.text "1889" ]
                        ]
        , Test.test "with someone selected, only marriages into their direct line are shown" <|
            \() ->
                Chart.view { config | selected = Just "ingrid" }
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "marriage" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 3)
                        , Query.each (Query.hasNot [ Selector.text "1889" ])
                        ]
        , Test.test "a divorce ends the years of the marriage" <|
            \() ->
                Chart.view { config | tree = withMarriages { date = Just (Date.fromYear 1950), place = Just "Leeds", note = Nothing, divorce = Divorced Nothing } }
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "marriage" ]
                    |> Query.first
                    |> Query.has [ Selector.text "1950 – ?", Selector.attribute (Attr.attribute "aria-label" "Married 1950, Leeds, divorced") ]
        ]


withMarriages : Marriage -> Tree
withMarriages marriage =
    let
        sample : Tree
        sample =
            Sample.tree
    in
    { sample | families = List.map (\family -> { family | marriage = marriage }) sample.families }


config : Chart.Config PersonId
config =
    atZoom 1


atZoom : Float -> Chart.Config PersonId
atZoom zoom =
    { tree = Sample.tree
    , layout = Layout.layout (Chart.Card.sizeOf Sample.tree) Sample.tree
    , selected = Nothing
    , onSelect = identity
    , branchToggles = []
    , chips = []
    , onChip = \_ -> ""
    , onToggleBranch = \_ -> ""
    , camera = { x = 0, y = 0, zoom = zoom }
    , settledZoom = zoom
    , moving = False
    }
