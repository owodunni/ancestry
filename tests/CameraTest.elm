module CameraTest exposing (suite)

import Camera exposing (Camera, Point)
import Expect exposing (FloatingPointTolerance(..))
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
