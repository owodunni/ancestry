module ChartTest exposing (suite)

import Chart exposing (ZoomDetail(..))
import Expect
import Layout
import Sample
import Test exposing (Test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    Test.describe "Chart"
        [ Test.test "cards show less the further out the zoom" <|
            \() ->
                List.map Chart.zoomDetail [ 2, 1, 0.6, 0.4, 0.25, 0.1 ]
                    |> Expect.equal [ AllDetails, AllDetails, AllDetails, NamesOnly, NamesOnly, ShapeOnly ]
        , Test.test "far out, the chart shows only the shape of the family" <|
            \() ->
                Chart.view
                    { tree = Sample.tree
                    , layout = Layout.layout (Chart.sizeOf Sample.tree) Sample.tree
                    , selected = Nothing
                    , onSelect = identity
                    , zoomLevel = 0.1
                    }
                    |> Query.fromHtml
                    |> Query.has [ Selector.class "chart--shape" ]
        , Test.test "each row is labelled with when its people were born" <|
            \() ->
                Chart.view
                    { tree = Sample.tree
                    , layout = Layout.layout (Chart.sizeOf Sample.tree) Sample.tree
                    , selected = Nothing
                    , onSelect = identity
                    , zoomLevel = 1
                    }
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "band-label" ]
                    |> Query.count (Expect.equal 5)
        , Test.test "cards are coloured by the family they were born into" <|
            \() ->
                Chart.view
                    { tree = Sample.tree
                    , layout = Layout.layout (Chart.sizeOf Sample.tree) Sample.tree
                    , selected = Nothing
                    , onSelect = identity
                    , zoomLevel = 1
                    }
                    |> Query.fromHtml
                    |> Query.find [ Selector.class "card", Selector.containing [ Selector.text "Ellen " ] ]
                    |> Query.has [ Selector.class "house-1" ]
        ]
