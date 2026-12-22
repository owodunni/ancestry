module PanZoom exposing (PanZoom, Pointer, forgetDrag, initial, jump, move, pointerDown, pointerMove, pointerUp, settle, wasDragged)

{-| How the chart is seen, and the pointers and wheel moving it.
-}

import Camera exposing (Camera, Point)
import Dict exposing (Dict)
import Ui


type alias PanZoom =
    { camera : Camera
    , settledZoom : Float
    , cameraMoves : Int
    , moving : Bool
    , pressedPointers : Dict Int Point
    , dragDistance : Float
    }


type alias Pointer =
    { id : Int
    , at : Point
    }


initial : PanZoom
initial =
    { camera = Camera.initial
    , settledZoom = Camera.initial.zoom
    , cameraMoves = 0
    , moving = False
    , pressedPointers = Dict.empty
    , dragDistance = 0
    }


jump : (Camera -> Camera) -> PanZoom -> PanZoom
jump change panZoom =
    let
        camera : Camera
        camera =
            change panZoom.camera
    in
    { panZoom | camera = camera, settledZoom = camera.zoom }


move : (Camera -> Camera) -> PanZoom -> PanZoom
move change panZoom =
    { panZoom | camera = change panZoom.camera, cameraMoves = panZoom.cameraMoves + 1, moving = True }


settle : Int -> PanZoom -> PanZoom
settle cameraMoves panZoom =
    if cameraMoves == panZoom.cameraMoves && Dict.isEmpty panZoom.pressedPointers then
        { panZoom | settledZoom = panZoom.camera.zoom, moving = False }

    else
        panZoom


pointerDown : Pointer -> PanZoom -> PanZoom
pointerDown { id, at } panZoom =
    { panZoom
        | pressedPointers = Dict.insert id at panZoom.pressedPointers
        , dragDistance =
            if Dict.isEmpty panZoom.pressedPointers then
                0

            else
                panZoom.dragDistance
    }


pointerMove : Pointer -> PanZoom -> PanZoom
pointerMove { id, at } panZoom =
    case Dict.get id panZoom.pressedPointers of
        Just from ->
            let
                pressedAfterMove : Dict Int Point
                pressedAfterMove =
                    Dict.insert id at panZoom.pressedPointers

                follow : Camera -> Camera
                follow =
                    case ( Dict.values panZoom.pressedPointers, Dict.values pressedAfterMove ) of
                        ( [ a, b ], [ a2, b2 ] ) ->
                            Camera.pinch { before = ( a, b ), after = ( a2, b2 ) }

                        _ ->
                            Camera.panBy (at.x - from.x) (at.y - from.y)
            in
            move follow
                { panZoom
                    | pressedPointers = pressedAfterMove
                    , dragDistance = panZoom.dragDistance + abs (at.x - from.x) + abs (at.y - from.y)
                }

        Nothing ->
            panZoom


pointerUp : Int -> PanZoom -> PanZoom
pointerUp id panZoom =
    { panZoom | pressedPointers = Dict.remove id panZoom.pressedPointers }


wasDragged : PanZoom -> Bool
wasDragged { dragDistance } =
    dragDistance > Ui.maxClickWobble


forgetDrag : PanZoom -> PanZoom
forgetDrag panZoom =
    if Dict.isEmpty panZoom.pressedPointers then
        { panZoom | dragDistance = 0 }

    else
        panZoom
