module Main exposing (Model, Msg(..), OpenFile, Pointer, init, main, update, view)

import Browser
import Browser.Dom as Dom
import Camera exposing (Camera, Point)
import Chart
import Dict exposing (Dict)
import File exposing (File)
import File.Download
import File.Select
import Format.Gedcom as Gedcom
import Format.Json as Json
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Knowledge
import Layout exposing (Layout)
import Process
import Task
import Tree exposing (Person, PersonId, Tree)


main : Program () Model Msg
main =
    Browser.element
        { init = \() -> ( init, Cmd.none )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }



-- MODEL


type alias Model =
    { file : Maybe OpenFile
    , importError : Maybe String
    }


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as our own JSON.
-}
type alias OpenFile =
    { name : String
    , tree : Tree

    -- Cached: slow to compute for a big tree.
    , layout : Layout
    , selected : Maybe PersonId
    , camera : Camera
    , settledZoom : Float

    -- Counts camera moves, so that a pause after the last one settles it.
    , moves : Int
    , moving : Bool

    -- Fingers or the mouse button on the chart, by pointer id.
    , pointers : Dict Int Point

    -- How far the pointers have dragged the chart since they went down: a
    -- drag is not a click on the card it started on.
    , dragged : Float
    }


type alias Pointer =
    { id : Int
    , at : Point
    }


init : Model
init =
    { file = Nothing
    , importError = Nothing
    }



-- UPDATE


type Msg
    = Import
    | Imported File
    | Read String String
    | Export
    | Select PersonId
    | SetFeatured PersonId Bool
    | Relayout
    | ZoomBy Float
    | ZoomAround Float Point
    | StepZoomAround Float Point
    | PanBy Float Float
    | PointerDown Pointer
    | PointerMove Pointer
    | PointerUp Int
    | ForgetDrag
    | Settle Int
    | ScrolledBy Float Float
    | Fit
    | Fitted Dom.Viewport
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Import ->
            ( model, File.Select.file [ "application/json", ".json", ".ged" ] Imported )

        Imported file ->
            ( model
            , Task.perform (Read (File.name file))
                (if isGedcom (File.name file) then
                    Task.map Gedcom.latin1 (File.toBytes file)

                 else
                    File.toString file
                )
            )

        Read name text ->
            case
                if isGedcom name then
                    Gedcom.parse text

                else
                    Json.decode text
            of
                Ok tree ->
                    ( { file =
                            Just
                                { name = name
                                , tree = tree
                                , layout = layoutOf tree
                                , selected = Nothing
                                , camera = Camera.initial
                                , settledZoom = Camera.initial.zoom
                                , moves = 0
                                , moving = False
                                , pointers = Dict.empty
                                , dragged = 0
                                }
                      , importError = Nothing
                      }
                    , zoomToFit
                    )

                Err error ->
                    ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )

        Export ->
            ( model
            , model.file
                |> Maybe.map (\file -> File.Download.string (jsonName file.name) "application/json" (Json.encode file.tree))
                |> Maybe.withDefault Cmd.none
            )

        Select id ->
            ( mapFile
                (\file ->
                    if file.dragged > clickSlop then
                        file

                    else
                        { file
                            | selected =
                                if file.selected == Just id then
                                    Nothing

                                else
                                    Just id
                        }
                )
                model
            , Cmd.none
            )

        SetFeatured id featured ->
            ( mapFile
                (\file ->
                    { file | tree = Tree.setFeatured id featured file.tree }
                )
                model
              -- Deferred so the card repaints before the slow relayout.
            , Process.sleep 30 |> Task.perform (\_ -> Relayout)
            )

        Relayout ->
            ( mapFile (\file -> { file | layout = layoutOf file.tree }) model, Cmd.none )

        ZoomBy factor ->
            ( model
            , Dom.getViewportOf chartId
                |> Task.attempt
                    (Result.map (\{ viewport } -> StepZoomAround factor (Point (viewport.width / 2) (viewport.height / 2)))
                        >> Result.withDefault NoOp
                    )
            )

        ZoomAround factor at ->
            moveCamera (Camera.zoomAround factor at) model

        StepZoomAround factor at ->
            ( mapFile
                (\file ->
                    let
                        camera : Camera
                        camera =
                            Camera.zoomAround factor at file.camera
                    in
                    { file | camera = camera, settledZoom = camera.zoom }
                )
                model
            , Cmd.none
            )

        PanBy dx dy ->
            moveCamera (Camera.panBy dx dy) model

        PointerDown pointer ->
            ( mapFile
                (\file ->
                    { file
                        | pointers = Dict.insert pointer.id pointer.at file.pointers
                        , dragged =
                            if Dict.isEmpty file.pointers then
                                0

                            else
                                file.dragged
                    }
                )
                model
            , Cmd.none
            )

        PointerMove pointer ->
            case model.file |> Maybe.andThen (\file -> Dict.get pointer.id file.pointers |> Maybe.map (Tuple.pair file)) of
                Just ( file, from ) ->
                    let
                        pointers : Dict Int Point
                        pointers =
                            Dict.insert pointer.id pointer.at file.pointers

                        follow : Camera -> Camera
                        follow =
                            case ( Dict.values file.pointers, Dict.values pointers ) of
                                ( [ a, b ], [ a2, b2 ] ) ->
                                    Camera.pinch ( a, b ) ( a2, b2 )

                                _ ->
                                    Camera.panBy (pointer.at.x - from.x) (pointer.at.y - from.y)
                    in
                    moveCamera follow
                        { model
                            | file =
                                Just
                                    { file
                                        | pointers = pointers
                                        , dragged = file.dragged + abs (pointer.at.x - from.x) + abs (pointer.at.y - from.y)
                                    }
                        }

                Nothing ->
                    ( model, Cmd.none )

        PointerUp id ->
            case model.file of
                Just file ->
                    ( { model | file = Just { file | pointers = Dict.remove id file.pointers } }
                    , Cmd.batch
                        [ settleAfterPause file.moves

                        -- After the click that ends this drag, if there is one.
                        , Process.sleep 0 |> Task.perform (\_ -> ForgetDrag)
                        ]
                    )

                Nothing ->
                    ( model, Cmd.none )

        ForgetDrag ->
            ( mapFile
                (\file ->
                    if Dict.isEmpty file.pointers then
                        { file | dragged = 0 }

                    else
                        file
                )
                model
            , Cmd.none
            )

        Settle moves ->
            ( mapFile
                (\file ->
                    if moves == file.moves && Dict.isEmpty file.pointers then
                        { file | settledZoom = file.camera.zoom, moving = False }

                    else
                        file
                )
                model
            , Cmd.none
            )

        ScrolledBy dx dy ->
            -- The browser scrolls the view to show a card that gets focus;
            -- move the camera instead, so the view itself never scrolls.
            ( mapFile (\file -> { file | camera = Camera.panBy -dx -dy file.camera }) model
            , Dom.setViewportOf chartId 0 0 |> Task.attempt (\_ -> NoOp)
            )

        Fit ->
            ( model, zoomToFit )

        Fitted { viewport } ->
            ( mapFile
                (\file ->
                    let
                        camera : Camera
                        camera =
                            Camera.fit { width = viewport.width, height = viewport.height }
                                { width = file.layout.width, height = file.layout.height }
                    in
                    { file | camera = camera, settledZoom = camera.zoom }
                )
                model
            , Cmd.none
            )

        NoOp ->
            ( model, Cmd.none )


{-| Moves the camera at once, and settles it once it has been still for a
moment: only then do the cards change detail and the text redraw sharp.
-}
moveCamera : (Camera -> Camera) -> Model -> ( Model, Cmd Msg )
moveCamera move model =
    case model.file of
        Just file ->
            ( { model | file = Just { file | camera = move file.camera, moves = file.moves + 1, moving = True } }
            , settleAfterPause (file.moves + 1)
            )

        Nothing ->
            ( model, Cmd.none )


settleAfterPause : Int -> Cmd Msg
settleAfterPause moves =
    Process.sleep 150 |> Task.perform (\_ -> Settle moves)


{-| How far, in pixels, a press may wander and still be a click.
-}
clickSlop : Float
clickSlop =
    4


zoomToFit : Cmd Msg
zoomToFit =
    Dom.getViewportOf chartId |> Task.attempt (Result.map Fitted >> Result.withDefault NoOp)


chartId : String
chartId =
    "chart"


{-| Ctrl+wheel, and pinching a touchpad, zoom around the pointer; the wheel
alone pans, sideways with Shift.
-}
panOrZoomOnWheel : Html.Attribute Msg
panOrZoomOnWheel =
    let
        pixels : Decode.Decoder (Float -> Float)
        pixels =
            Decode.map
                (\mode ->
                    case mode of
                        1 ->
                            (*) 16

                        2 ->
                            (*) 400

                        _ ->
                            identity
                )
                (Decode.oneOf [ Decode.field "deltaMode" Decode.int, Decode.succeed 0 ])
    in
    Events.preventDefaultOn "wheel"
        (Decode.map5
            (\ctrl shift toPixels ( dx, dy ) at ->
                ( if ctrl then
                    ZoomAround (e ^ (clamp -50 50 (toPixels dy) * -0.01)) at

                  else if shift && dx == 0 then
                    PanBy -(toPixels dy) 0

                  else
                    PanBy -(toPixels dx) -(toPixels dy)
                , True
                )
            )
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.oneOf [ Decode.field "shiftKey" Decode.bool, Decode.succeed False ])
            pixels
            (Decode.map2 Tuple.pair
                (Decode.oneOf [ Decode.field "deltaX" Decode.float, Decode.succeed 0 ])
                (Decode.field "deltaY" Decode.float)
            )
            pointInView
        )


{-| Drag with the mouse or a finger to pan, two fingers to pinch.
-}
panOrPinchOnPointers : List (Html.Attribute Msg)
panOrPinchOnPointers =
    let
        pointer : Decode.Decoder Pointer
        pointer =
            Decode.map2 Pointer (Decode.field "pointerId" Decode.int) pointInView

        primaryButton : Decode.Decoder Pointer
        primaryButton =
            Decode.field "button" Decode.int
                |> Decode.andThen
                    (\button ->
                        if button == 0 then
                            pointer

                        else
                            Decode.fail "only the primary button drags"
                    )

        up : Decode.Decoder Msg
        up =
            Decode.map PointerUp (Decode.field "pointerId" Decode.int)
    in
    [ Events.on "pointerdown" (Decode.map PointerDown primaryButton)
    , Events.on "pointermove" (Decode.map PointerMove pointer)
    , Events.on "pointerup" up
    , Events.on "pointercancel" up
    , Events.on "pointerleave" up
    ]


scrolledBy : Html.Attribute Msg
scrolledBy =
    Events.on "scroll"
        (Decode.map2 ScrolledBy
            (Decode.at [ "currentTarget", "scrollLeft" ] Decode.float)
            (Decode.at [ "currentTarget", "scrollTop" ] Decode.float)
        )


{-| Where the event happened, from the top-left corner of the chart's view.
-}
pointInView : Decode.Decoder Point
pointInView =
    let
        viewOffsetFromPage : String -> Decode.Decoder Float
        viewOffsetFromPage field =
            Decode.map2 (+)
                (Decode.at [ "currentTarget", field ] Decode.float)
                (Decode.oneOf [ Decode.at [ "currentTarget", "offsetParent", field ] Decode.float, Decode.succeed 0 ])
    in
    Decode.map2 Point
        (Decode.map2 (-) (Decode.field "pageX" Decode.float) (viewOffsetFromPage "offsetLeft"))
        (Decode.map2 (-) (Decode.field "pageY" Decode.float) (viewOffsetFromPage "offsetTop"))


layoutOf : Tree -> Layout
layoutOf tree =
    Layout.layout (Chart.sizeOf tree) tree


isGedcom : String -> Bool
isGedcom name =
    String.endsWith ".ged" (String.toLower name)


{-| "trad.ged" is exported as "trad.json".
-}
jsonName : String -> String
jsonName name =
    if isGedcom name then
        String.dropRight 4 name ++ ".json"

    else
        name


mapFile : (OpenFile -> OpenFile) -> Model -> Model
mapFile f model =
    { model | file = Maybe.map f model.file }



-- VIEW


view : Model -> Html Msg
view model =
    Html.div
        [ Attr.class "flex min-h-screen flex-col md:h-screen"
        , Events.preventDefaultOn "dragover" (Decode.succeed ( NoOp, True ))
        , Events.preventDefaultOn "drop" (Decode.map (\file -> ( Imported file, True )) droppedFile)
        ]
        [ viewHeader model
        , case model.file of
            Just file ->
                viewTree file

            Nothing ->
                Html.main_ [ Attr.class "flex-1" ] []
        ]


{-| The family's name and summary, with the file buttons on the right, above
where the side panel opens.
-}
viewHeader : Model -> Html Msg
viewHeader model =
    let
        ( title, subtitle ) =
            case model.file of
                Just file ->
                    ( file.tree.name, generationsSurnamesAndSpan file )

                Nothing ->
                    ( "No family tree open", "Import a family tree file from your computer, or drop one on the page, to see it here." )
    in
    Html.header [ Attr.class "flex flex-wrap items-start gap-x-6 gap-y-3 border-b border-rule px-8 pt-6 pb-4" ]
        [ Html.div [ Attr.class "mr-auto" ]
            [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ] [ Html.text title ]
            , Html.p [ Attr.class "mt-1 text-lg text-ink-soft italic" ] [ Html.text subtitle ]
            , case model.importError of
                Just error ->
                    Html.p [ Attr.class "mt-2 font-sans text-[15px] text-unknown", Attr.attribute "role" "alert" ] [ Html.text error ]

                Nothing ->
                    Html.text ""
            ]
        , Html.nav [ Attr.class "flex gap-2 font-sans text-[15px] print:hidden", Attr.attribute "aria-label" "File" ]
            [ fileButton [ Events.onClick Import ] "Import…"
            , fileButton [ Events.onClick Export, Attr.disabled (model.file == Nothing) ] "Export"
            ]
        ]


{-| The first file dropped on the page; a drop with no file is ignored.
-}
droppedFile : Decode.Decoder File
droppedFile =
    Decode.at [ "dataTransfer", "files" ] (Decode.index 0 File.decoder)


fileButton : List (Html.Attribute Msg) -> String -> Html Msg
fileButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 cursor-pointer rounded-lg border border-rule bg-card px-4 font-medium disabled:cursor-default disabled:opacity-50"
            :: attributes
        )
        [ Html.text label ]


viewTree : OpenFile -> Html Msg
viewTree { tree, layout, selected, camera, settledZoom, moving } =
    Html.main_ [ Attr.class "relative flex min-h-0 flex-1 flex-wrap" ]
        [ Html.section
            ([ Attr.id chartId
             , Attr.class "relative min-h-[60vh] min-w-0 flex-[999_1_560px] touch-none overflow-hidden md:max-h-full md:min-h-0 print:overflow-visible"
             , Attr.attribute "aria-label" "Family tree"
             , panOrZoomOnWheel
             , scrolledBy
             ]
                ++ panOrPinchOnPointers
            )
            [ Chart.view
                { tree = tree
                , layout = layout
                , selected = selected
                , onSelect = Select
                , camera = camera
                , settledZoom = settledZoom
                , moving = moving
                }
            ]
        , viewZoomButtons camera.zoom
        , selected
            |> Maybe.andThen (\id -> Tree.person id tree)
            |> Maybe.map (viewPanel tree)
            |> Maybe.withDefault (Html.text "")
        ]


viewZoomButtons : Float -> Html Msg
viewZoomButtons zoom =
    Html.div
        [ Attr.class "zoom absolute bottom-4 left-4 flex items-center rounded-lg border border-rule bg-card font-sans text-[15px] shadow-sm print:hidden"
        , Attr.attribute "role" "group"
        , Attr.attribute "aria-label" "Zoom"
        ]
        [ zoomButton [ Events.onClick (ZoomBy (1 / 1.5)), Attr.disabled (zoom <= Camera.minZoom), Attr.attribute "aria-label" "Zoom out" ] "−"
        , Html.output [ Attr.class "w-14 text-center tabular-nums", Attr.attribute "aria-live" "polite" ]
            [ Html.text (String.fromInt (round (zoom * 100)) ++ "%") ]
        , zoomButton [ Events.onClick (ZoomBy 1.5), Attr.disabled (zoom >= Camera.maxZoom), Attr.attribute "aria-label" "Zoom in" ] "+"
        , zoomButton [ Events.onClick Fit, Attr.class "border-l border-rule px-3 font-medium" ] "Fit"
        ]


zoomButton : List (Html.Attribute Msg) -> String -> Html Msg
zoomButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 min-w-11 cursor-pointer text-lg disabled:cursor-default disabled:opacity-40"
            :: attributes
        )
        [ Html.text label ]


generationsSurnamesAndSpan : OpenFile -> String
generationsSurnamesAndSpan { tree, layout } =
    let
        generations : Int
        generations =
            List.length layout.bands

        earliest : String
        earliest =
            Dict.values tree.people |> List.filterMap .born |> List.minimum |> Maybe.map String.fromInt |> Maybe.withDefault "?"

        surnames : Int
        surnames =
            List.length (Tree.surnames tree)
    in
    String.fromInt generations ++ " generations · " ++ String.fromInt surnames ++ " surnames · " ++ earliest ++ " – today"


viewPanel : Tree -> Person -> Html Msg
viewPanel tree p =
    Html.aside
        [ Attr.class "flex flex-[1_1_340px] flex-col gap-3.5 overflow-y-auto border-t md:max-h-full border-rule bg-panel p-7 font-sans text-[15px] md:max-w-[420px] md:border-t-0 md:border-l print:hidden"
        , Attr.attribute "aria-label" "Selected person"
        ]
        [ Html.div [ Attr.class "flex items-center gap-4" ]
            ((case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo photo--large", Attr.src url, Attr.alt "" ] [] ]

                Nothing ->
                    []
             )
                ++ [ Html.div [ Attr.class "text-ink-soft" ]
                        [ Html.h2 [ Attr.class "mb-1 font-serif text-[28px]/tight font-bold text-ink" ] [ Html.text (p.given ++ " " ++ p.surname) ]
                        , Html.p [] [ Html.text (Chart.lifespan p) ]
                        , Html.p []
                            [ Html.text
                                (if p.birthSurname == p.surname then
                                    "Born " ++ p.birthSurname

                                 else
                                    "Born " ++ p.birthSurname ++ ", " ++ p.surname ++ " by marriage"
                                )
                            ]
                        ]
                   ]
            )
        , Html.label [ Attr.class "flex min-h-11 cursor-pointer items-center gap-3 rounded-lg border border-rule bg-card px-3.5 font-medium" ]
            [ Html.input
                [ Attr.type_ "checkbox"
                , Attr.class "size-5 accent-gold"
                , Attr.checked p.featured
                , Events.onCheck (SetFeatured p.id)
                ]
                []
            , Html.text "Feature on the chart"
            ]
        , Html.dl [ Attr.class "grid grid-cols-[auto_1fr]" ]
            (List.concatMap
                (\fact ->
                    [ Html.dt [ Attr.class "border-b border-rule py-1.5 text-ink-soft" ] [ Html.text fact.label ]
                    , Html.dd
                        [ Attr.classList
                            [ ( "border-b border-rule py-1.5 text-right font-medium", True )
                            , ( "text-unknown", not fact.known )
                            ]
                        ]
                        [ Html.text fact.value ]
                    ]
                )
                (Knowledge.factsExceptPhotoAndStory tree p)
            )
        , case p.story of
            Just story ->
                Html.div []
                    [ Html.h3 [ Attr.class "mt-2 text-xs font-semibold tracking-[0.14em] text-ink-soft uppercase" ] [ Html.text "Story" ]
                    , Html.p [ Attr.class "mt-1 font-serif text-lg/snug" ] [ Html.text story ]
                    ]

            Nothing ->
                Html.text ""
        ]
