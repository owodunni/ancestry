module ChartTest exposing (suite)

import Chart exposing (ZoomDetail(..))
import Dict
import Expect
import Html.Attributes as Attr
import Layout
import Media
import Sample
import Test exposing (Test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Tree exposing (PersonId, Tree)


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
        , Test.test "a photo kept with the tree is shown from its file" <|
            \() ->
                Chart.view { config | tree = withPhoto "johan" "media/johan.jpg", media = Media.add "media/johan.jpg" "data:image/jpeg;base64,AA==" Media.empty }
                    |> Query.fromHtml
                    |> Query.find [ Selector.class "card", Selector.containing [ Selector.text "Johan " ] ]
                    |> Query.find [ Selector.tag "img" ]
                    |> Query.has [ Selector.attribute (Attr.src "data:image/jpeg;base64,AA==") ]
        , Test.test "cards are coloured by the family they were born into" <|
            \() ->
                Chart.view (atZoom 1)
                    |> Query.fromHtml
                    |> Query.find [ Selector.class "card", Selector.containing [ Selector.text "Ellen " ] ]
                    |> Query.has [ Selector.class "house-1" ]
        ]


config : Chart.Config PersonId
config =
    atZoom 1


atZoom : Float -> Chart.Config PersonId
atZoom zoom =
    { tree = Sample.tree
    , media = Media.empty
    , layout = Layout.layout (Chart.sizeOf Sample.tree) Sample.tree
    , selected = Nothing
    , onSelect = identity
    , camera = { x = 0, y = 0, zoom = zoom }
    , settledZoom = zoom
    , moving = False
    }


withPhoto : PersonId -> String -> Tree
withPhoto id path =
    let
        sample : Tree
        sample =
            Sample.tree
    in
    { sample | people = Dict.update id (Maybe.map (\p -> { p | photoUrl = Just path })) sample.people }
