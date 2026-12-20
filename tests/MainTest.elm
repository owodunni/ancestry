module MainTest exposing (suite)

import Dict
import Expect
import Format.Json as Json
import Html.Attributes as Attr
import Json.Encode as Encode
import Main exposing (Model, Msg(..))
import Sample
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    Test.describe "Main"
        [ Test.test "nothing is open at first, and there is nothing to export" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "No family tree open" ]
                        , Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 0)
                        , button "Export" >> Query.has [ Selector.disabled True ]
                        ]
        , Test.test "the header imports a file" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> button "Import…"
                    |> Event.simulate Event.click
                    |> Event.expect Import
        , Test.test "the header exports the open tree" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> button "Export"
                    |> Event.simulate Event.click
                    |> Event.expect Export
        , Test.test "the page accepts files dragged onto it" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Event.simulate (Event.custom "dragover" (Encode.object []))
                    |> Event.expectPreventDefault
        , Test.test "a tree opens with nobody selected" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.hasNot [ Selector.tag "aside" ]
        , Test.test "a file that is not a tree says why and keeps the open tree" <|
            \() ->
                opened
                    |> step (Read "notes.txt" "hello")
                    |> Main.view
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.find [ Selector.attribute (Attr.attribute "role" "alert") ]
                            >> Query.has [ Selector.text "notes.txt: This is not a family tree file." ]
                        , Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "The Hartley family" ]
                        ]
        , Test.test "importing a good file clears the last import error" <|
            \() ->
                Main.init
                    |> step (Read "notes.txt" "hello")
                    |> step (Read "hartley.json" (Json.encode Sample.tree))
                    |> .importError
                    |> Expect.equal Nothing
        , Test.test "a GEDCOM file opens too" <|
            \() ->
                Main.init
                    |> step (Read "trad.ged" "0 HEAD\n1 FILE trad.ged\n0 @1@ INDI\n1 NAME Ann /Moss/\n0 TRLR")
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "h1" ]
                    |> Query.has [ Selector.text "trad" ]
        , Test.test "the page is titled after the tree" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.each (Query.has [ Selector.text "The Hartley family" ])
                        ]
        , Test.test "everyone gets a card" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "card" ]
                    |> Query.count (Expect.equal 15)
        , Test.test "cards are sized by what is known" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Expect.all
                        [ card "Johan" >> Query.has [ Selector.class "card--full" ]
                        , card "Thomas" >> Query.has [ Selector.class "card--middle" ]
                        , card "Rose" >> Query.has [ Selector.class "card--sparse" ]
                        , card "William" >> Query.has [ Selector.class "card--featured" ]
                        ]
        , Test.test "clicking a card selects that person" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> card "Rose"
                    |> Event.simulate Event.click
                    |> Event.expect (Select "rose")
        , Test.test "the panel shows the selected person" <|
            \() ->
                Main.view (step (Select "rose") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "h2" ]
                    |> Query.has [ Selector.text "Rose Hartley" ]
        , Test.test "the feature checkbox features the selected person" <|
            \() ->
                Main.view (step (Select "rose") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "input" ]
                    |> Event.simulate (Event.check True)
                    |> Event.expect (SetFeatured "rose" True)
        , Test.test "a featured person gets a featured card" <|
            \() ->
                Main.view (step (SetFeatured "rose" True) opened)
                    |> Query.fromHtml
                    |> card "Rose"
                    |> Query.has [ Selector.class "card--featured" ]
        , Test.test "lines are drawn as one SVG path per marriage and per child" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Query.findAll [ Selector.tag "path" ]
                    |> Query.count (Expect.equal (5 + 9))
        , Test.test "clicking the open person again closes the panel" <|
            \() ->
                opened
                    |> step (Select "rose")
                    |> step (Select "rose")
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.hasNot [ Selector.tag "aside" ]
        , Test.test "clicking someone else while the panel is open shows them instead" <|
            \() ->
                opened
                    |> step (Select "rose")
                    |> step (Select "thomas")
                    |> .file
                    |> Maybe.andThen .selected
                    |> Expect.equal (Just "thomas")
        , Test.test "the panel lists the details but not photo or story" <|
            \() ->
                Main.view (step (Select "johan") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "dl" ]
                    |> Expect.all
                        [ Query.has [ Selector.text "Birthplace" ]
                        , Query.hasNot [ Selector.text "Photo" ]
                        , Query.hasNot [ Selector.text "Story" ]
                        ]
        , Test.test "the panel has no what-we-know header or feature hint" <|
            \() ->
                Main.view (step (Select "william") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "aside" ]
                    |> Expect.all
                        [ Query.hasNot [ Selector.text "What we know" ]
                        , Query.hasNot [ Selector.text "Featured people get" ]
                        ]
        , Test.test "there is no legend bar" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "footer" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a photo is shown from its URL" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> card "Johan"
                    |> Query.find [ Selector.tag "img" ]
                    |> Query.has [ Selector.attribute (Attr.src "photos/silhouette.svg") ]
        , Test.test "cards carry no fact dots" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "dot" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "surnames are coloured from the theme" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> card "Lily"
                    |> Query.has [ Selector.class "text-surname-2" ]
        , Test.test "featuring someone changes their card at once, then makes room for it" <|
            \() ->
                let
                    roseWidth : Model -> Maybe Float
                    roseWidth =
                        .file >> Maybe.andThen (\file -> Dict.get "rose" file.layout.boxes) >> Maybe.map .width

                    featured : Model
                    featured =
                        step (SetFeatured "rose" True) opened
                in
                [ roseWidth opened, roseWidth featured, roseWidth (step Relayout featured) ]
                    |> Expect.equal [ Just 168, Just 168, Just 250 ]
        , Test.test "a tree opens at full size, then zooms to fit" <|
            \() ->
                Main.update (Read "hartley.json" (Json.encode Sample.tree)) Main.init
                    |> Tuple.first
                    |> zoomOf
                    |> Expect.equal (Just 1)
        , Test.test "zooming around a point keeps that point where it was" <|
            \() ->
                opened
                    |> step (ZoomAround 2 { scrollX = 100, scrollY = 50, x = 200, y = 100 })
                    |> .file
                    |> Maybe.map (\file -> ( file.zoomLevel, file.scrollTo |> Maybe.map (\s -> ( s.x, s.y )) ))
                    |> Expect.equal (Just ( 2, Just ( 400, 200 ) ))
        , Test.test "zooming again before scrolling carries on from where the last zoom was going" <|
            \() ->
                opened
                    |> step (ZoomAround 0.5 { scrollX = 400, scrollY = 400, x = 100, y = 100 })
                    |> step (ZoomAround 0.5 { scrollX = 400, scrollY = 400, x = 100, y = 100 })
                    |> .file
                    |> Maybe.andThen .scrollTo
                    |> Maybe.map (\s -> ( s.x, s.y ))
                    |> Expect.equal (Just ( 25, 25 ))
        , Test.test "zoom stops at its smallest and largest" <|
            \() ->
                [ opened |> step (ZoomAround 100 anchor) |> zoomOf
                , opened |> step (ZoomAround 0.0001 anchor) |> zoomOf
                ]
                    |> Expect.equal [ Just 2, Just 0.03 ]
        , Test.test "the zoom buttons show the zoom" <|
            \() ->
                Main.view (step (ZoomAround 0.5 anchor) opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "output" ]
                    |> Query.has [ Selector.text "50%" ]
        , Test.test "zoom out asks to zoom by a step" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "button", Selector.attribute (Attr.attribute "aria-label" "Zoom out") ]
                    |> Event.simulate Event.click
                    |> Event.expect (ZoomBy (1 / 1.5))
        , Test.test "pinching zooms, but the wheel alone scrolls" <|
            \() ->
                let
                    wheel : Bool -> Encode.Value
                    wheel ctrl =
                        Encode.object
                            [ ( "ctrlKey", Encode.bool ctrl )
                            , ( "deltaY", Encode.float 0 )
                            , ( "clientX", Encode.float 300 )
                            , ( "clientY", Encode.float 200 )
                            , ( "currentTarget"
                              , Encode.object
                                    [ ( "scrollLeft", Encode.float 10 )
                                    , ( "scrollTop", Encode.float 20 )
                                    , ( "offsetLeft", Encode.float 0 )
                                    , ( "offsetTop", Encode.float 0 )
                                    , ( "offsetParent", Encode.object [ ( "offsetLeft", Encode.float 0 ), ( "offsetTop", Encode.float 100 ) ] )
                                    ]
                              )
                            ]

                    chart : Query.Single Msg
                    chart =
                        Main.view opened |> Query.fromHtml |> Query.find [ Selector.id "chart" ]
                in
                Expect.all
                    [ \_ -> chart |> Event.simulate (Event.custom "wheel" (wheel True)) |> Event.expect (ZoomAround 1 { scrollX = 10, scrollY = 20, x = 300, y = 100 })
                    , \_ -> chart |> Event.simulate (Event.custom "wheel" (wheel False)) |> Event.toResult |> Expect.err
                    ]
                    ()
        ]


anchor : Main.Anchor
anchor =
    { scrollX = 0, scrollY = 0, x = 0, y = 0 }


zoomOf : Model -> Maybe Float
zoomOf =
    .file >> Maybe.map .zoomLevel


{-| The sample tree, as if opened from a file.
-}
opened : Model
opened =
    step (Read "hartley.json" (Json.encode Sample.tree)) Main.init


step : Msg -> Model -> Model
step msg model =
    Tuple.first (Main.update msg model)


button : String -> Query.Single msg -> Query.Single msg
button label =
    Query.find [ Selector.tag "button", Selector.containing [ Selector.text label ] ]


card : String -> Query.Single msg -> Query.Single msg
card given =
    Query.find [ Selector.class "card", Selector.containing [ Selector.text (given ++ " ") ] ]
