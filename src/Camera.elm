module Camera exposing (Camera, Point, Size, fit, initial, maxZoom, minZoom, panBy, pinch, toScreen, zoomAround)

{-| Where the chart sits in its view: a point on the chart at (cx, cy) is drawn
at (x + cx \* zoom, y + cy \* zoom) in the view. Panning and zooming only
change these three numbers, so the browser moves the chart as one picture.
-}


type alias Camera =
    { x : Float
    , y : Float
    , zoom : Float
    }


{-| A point in the view, in CSS pixels from its top-left corner.
-}
type alias Point =
    { x : Float
    , y : Float
    }


type alias Size =
    { width : Float
    , height : Float
    }


initial : Camera
initial =
    { x = 0, y = 0, zoom = 1 }


minZoom : Float
minZoom =
    0.03


maxZoom : Float
maxZoom =
    2


toScreen : Camera -> Point -> Point
toScreen camera point =
    { x = camera.x + point.x * camera.zoom
    , y = camera.y + point.y * camera.zoom
    }


panBy : Float -> Float -> Camera -> Camera
panBy dx dy camera =
    { camera | x = camera.x + dx, y = camera.y + dy }


{-| Zooms by a factor, keeping what is under the given point of the view
under it.
-}
zoomAround : Float -> Point -> Camera -> Camera
zoomAround factor at camera =
    let
        zoom : Float
        zoom =
            clamp minZoom maxZoom (camera.zoom * factor)

        ratio : Float
        ratio =
            zoom / camera.zoom
    in
    { x = at.x - (at.x - camera.x) * ratio
    , y = at.y - (at.y - camera.y) * ratio
    , zoom = zoom
    }


{-| Two fingers moved from one pair of points to another: the chart follows
the point between them and grows or shrinks as they spread or close.
-}
pinch : ( Point, Point ) -> ( Point, Point ) -> Camera -> Camera
pinch ( fromA, fromB ) ( toA, toB ) camera =
    let
        from : Point
        from =
            midpoint fromA fromB

        to : Point
        to =
            midpoint toA toB

        spread : Float
        spread =
            if distance fromA fromB < 1 then
                1

            else
                distance toA toB / distance fromA fromB
    in
    camera
        |> panBy (to.x - from.x) (to.y - from.y)
        |> zoomAround spread to


{-| The whole chart in view, centred, at no more than full size. A chart much
wider than it is tall fills a quarter of the view's width at least, so its
cards stay big enough to tell apart.
-}
fit : Size -> Size -> Camera
fit view chart =
    let
        zoom : Float
        zoom =
            min (view.width / chart.width) (view.height / chart.height)
                |> max (view.width / chart.width / 4)
                |> clamp minZoom 1

        centred : Float -> Float -> Float
        centred viewLength chartLength =
            max 0 ((viewLength - chartLength * zoom) / 2)
    in
    { x = (view.width - chart.width * zoom) / 2
    , y = centred view.height chart.height
    , zoom = zoom
    }


midpoint : Point -> Point -> Point
midpoint a b =
    { x = (a.x + b.x) / 2, y = (a.y + b.y) / 2 }


distance : Point -> Point -> Float
distance a b =
    sqrt ((a.x - b.x) ^ 2 + (a.y - b.y) ^ 2)
