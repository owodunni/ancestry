module CameraTest exposing (suite)

import Camera exposing (Camera, Point)
import Expect exposing (FloatingPointTolerance(..))
import Fuzz exposing (Fuzzer)
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Camera"
        [ Test.test "zooming around a point keeps what is under it there" <|
            \() ->
                let
                    camera : Camera
                    camera =
                        { x = -100, y = -50, zoom = 1 }

                    onChart : Point
                    onChart =
                        { x = 300, y = 150 }
                in
                Camera.zoomAround 2 (Camera.chartToView camera onChart) camera
                    |> Expect.all
                        [ \zoomed -> Camera.chartToView zoomed onChart |> expectPoint (Camera.chartToView camera onChart)
                        , .zoom >> Expect.within (Absolute 1.0e-9) 2
                        ]
        , Test.test "zoom stops at its smallest and largest" <|
            \() ->
                [ Camera.zoomAround 100 origin Camera.initial |> .zoom
                , Camera.zoomAround 0.0001 origin Camera.initial |> .zoom
                ]
                    |> Expect.equal [ Camera.maxZoom, Camera.minZoom ]
        , Test.test "zooming past the limit keeps the point still too" <|
            \() ->
                Camera.zoomAround 100 { x = 50, y = 50 } { x = 10, y = 10, zoom = 1 }
                    |> Expect.equal { x = -30, y = -30, zoom = 2 }
        , Test.test "panning moves the chart by as much as the pointer" <|
            \() ->
                Camera.panBy 30 -20 { x = 5, y = 5, zoom = 0.5 }
                    |> Expect.equal { x = 35, y = -15, zoom = 0.5 }
        , Test.test "spreading two fingers zooms around the point between them" <|
            \() ->
                let
                    camera : Camera
                    camera =
                        Camera.pinch
                            { before = ( { x = 90, y = 100 }, { x = 110, y = 100 } )
                            , after = ( { x = 80, y = 100 }, { x = 120, y = 100 } )
                            }
                            Camera.initial
                in
                Expect.all
                    [ .zoom >> Expect.within (Absolute 1.0e-9) 2
                    , \c -> Camera.chartToView c { x = 100, y = 100 } |> expectPoint { x = 100, y = 100 }
                    ]
                    camera
        , Test.test "moving two fingers together pans" <|
            \() ->
                Camera.pinch
                    { before = ( { x = 0, y = 0 }, { x = 10, y = 0 } )
                    , after = ( { x = 5, y = 7 }, { x = 15, y = 7 } )
                    }
                    Camera.initial
                    |> Expect.equal { x = 5, y = 7, zoom = 1 }
        , Test.test "a small chart fits at full size, centred" <|
            \() ->
                Camera.fit { width = 1000, height = 800 } { width = 600, height = 400 }
                    |> Expect.equal { x = 200, y = 200, zoom = 1 }
        , Test.test "a big chart shrinks to fit, from the top" <|
            \() ->
                Camera.fit { width = 1000, height = 500 } { width = 2000, height = 2000 }
                    |> Expect.equal { x = 250, y = 0, zoom = 0.25 }
        , Test.test "a very wide chart keeps its cards big enough to tell apart" <|
            \() ->
                Camera.fit { width = 1000, height = 500 } { width = 40000, height = 500 }
                    |> .zoom
                    |> Expect.within (Absolute 1.0e-9) 0.03
        , Test.describe "for any camera"
            [ Test.fuzz (Fuzz.triple zoomFactor point anyCamera) "zooming keeps what is under the pointer there" <|
                \( factor, pointer, before ) ->
                    let
                        onChart : Point
                        onChart =
                            viewToChart before pointer
                    in
                    Camera.zoomAround factor pointer before
                        |> (\after -> Camera.chartToView after onChart)
                        |> expectPoint pointer
            , Test.fuzz (Fuzz.triple zoomFactor point anyCamera) "zoom stays between its smallest and largest" <|
                \( factor, pointer, before ) ->
                    Camera.zoomAround factor pointer before
                        |> .zoom
                        |> Expect.all [ Expect.atLeast Camera.minZoom, Expect.atMost Camera.maxZoom ]
            , Test.fuzz (Fuzz.triple point point anyCamera) "two fingers moving together pan as one would" <|
                \( finger, move, before ) ->
                    Camera.pinch
                        { before = ( finger, { finger | x = finger.x + 10 } )
                        , after = ( { x = finger.x + move.x, y = finger.y + move.y }, { x = finger.x + 10 + move.x, y = finger.y + move.y } )
                        }
                        before
                        |> expectCamera (Camera.panBy move.x move.y before)
            , Test.fuzz (Fuzz.pair size size) "fitting centres the chart across the view, at no more than full size" <|
                \( view, chart ) ->
                    Camera.fit view chart
                        |> Expect.all
                            [ \fitted -> fitted.x + chart.width * fitted.zoom / 2 |> Expect.within (Relative 1.0e-9) (view.width / 2)
                            , .zoom >> Expect.all [ Expect.atLeast Camera.minZoom, Expect.atMost 1 ]
                            ]
            ]
        ]


origin : Point
origin =
    { x = 0, y = 0 }


expectPoint : Point -> Point -> Expect.Expectation
expectPoint expected actual =
    Expect.all
        [ \_ -> Expect.within (Absolute 1.0e-6) expected.x actual.x
        , \_ -> Expect.within (Absolute 1.0e-6) expected.y actual.y
        ]
        ()


viewToChart : Camera -> Point -> Point
viewToChart c p =
    { x = (p.x - c.x) / c.zoom, y = (p.y - c.y) / c.zoom }


expectCamera : Camera -> Camera -> Expect.Expectation
expectCamera expected actual =
    Expect.all
        [ \_ -> expectPoint { x = expected.x, y = expected.y } { x = actual.x, y = actual.y }
        , \_ -> Expect.within (Absolute 1.0e-9) expected.zoom actual.zoom
        ]
        ()


anyCamera : Fuzzer Camera
anyCamera =
    Fuzz.map2 (\{ x, y } zoom -> { x = x, y = y, zoom = zoom }) point (Fuzz.floatRange Camera.minZoom Camera.maxZoom)


point : Fuzzer Point
point =
    Fuzz.map2 Point (Fuzz.floatRange -5000 5000) (Fuzz.floatRange -5000 5000)


{-| From a hard pinch in to a hard pinch out.
-}
zoomFactor : Fuzzer Float
zoomFactor =
    Fuzz.floatRange 0.01 100


size : Fuzzer Camera.Size
size =
    Fuzz.map2 Camera.Size (Fuzz.floatRange 1 100000) (Fuzz.floatRange 1 100000)
