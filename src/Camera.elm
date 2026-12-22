module Camera exposing (Camera, Point, Size, centreOn, fit, initial, maxZoom, minZoom, panBy, pinch, zoomAround)


type alias Camera =
    { x : Float
    , y : Float
    , zoom : Float
    }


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


panBy : Float -> Float -> Camera -> Camera
panBy dx dy camera =
    { camera | x = camera.x + dx, y = camera.y + dy }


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


pinch : { before : ( Point, Point ), after : ( Point, Point ) } -> Camera -> Camera
pinch { before, after } camera =
    let
        ( fromA, fromB ) =
            before

        ( toA, toB ) =
            after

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


centreOn : { a | width : Float, height : Float } -> { b | x : Float, y : Float, width : Float, height : Float } -> Camera -> Camera
centreOn view box camera =
    { camera
        | x = view.width / 2 - (box.x + box.width / 2) * camera.zoom
        , y = view.height / 2 - (box.y + box.height / 2) * camera.zoom
    }


fit : Size -> Size -> Camera
fit view chart =
    let
        wholeChart : Float
        wholeChart =
            min (view.width / chart.width) (view.height / chart.height)

        -- A long thin chart fit whole would have cards too small to tell apart.
        aQuarterOfTheWidth : Float
        aQuarterOfTheWidth =
            view.width / chart.width / 4

        zoom : Float
        zoom =
            max wholeChart aQuarterOfTheWidth |> clamp minZoom 1
    in
    { x = (view.width - chart.width * zoom) / 2
    , y = max 0 ((view.height - chart.height * zoom) / 2)
    , zoom = zoom
    }


midpoint : Point -> Point -> Point
midpoint a b =
    { x = (a.x + b.x) / 2, y = (a.y + b.y) / 2 }


distance : Point -> Point -> Float
distance a b =
    sqrt ((a.x - b.x) ^ 2 + (a.y - b.y) ^ 2)
