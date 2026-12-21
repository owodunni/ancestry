module Main exposing (Focus, Model, Msg(..), OpenFile, Opening(..), Pointer, init, main, update, view)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Camera exposing (Camera, Point)
import Chart
import Dict exposing (Dict)
import Document exposing (Document)
import File exposing (File)
import File.Download
import File.Select
import Format.Gedcom as Gedcom
import Format.Json as Json
import History exposing (History)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Knowledge
import Layout exposing (Layout)
import Process
import Random
import Task
import Tree exposing (Lineage(..), Person, PersonId, Tree)


main : Program Int Model Msg
main =
    Browser.element
        { init = \randomSeed -> ( { init | seed = Random.initialSeed randomSeed }, Cmd.none )
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- MODEL


type alias Model =
    { file : Maybe OpenFile
    , importError : Maybe String
    , seed : Random.Seed
    }


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as our own JSON.
-}
type alias OpenFile =
    { name : String
    , document : Document
    , history : History

    -- Cached: slow to compute for a big tree.
    , tree : Tree
    , layout : Layout
    , focus : Maybe Focus
    , selected : Maybe PersonId
    , camera : Camera
    , settledZoom : Float
    , cameraMoves : Int
    , moving : Bool
    , pressedPointers : Dict Int Point
    , dragDistance : Float
    }


{-| Shows only part of the tree; the file keeps the whole of it.
-}
type alias Focus =
    { on : PersonId
    , lineage : Lineage
    }


type alias Pointer =
    { id : Int
    , at : Point
    }


init : Model
init =
    { file = Nothing
    , importError = Nothing
    , seed = Random.initialSeed 0
    }



-- UPDATE


type Opening
    = Replace
    | Merge


type Msg
    = Import Opening
    | Imported Opening File
    | Read Opening String String
    | Export
    | Select PersonId
    | SetFeatured PersonId Bool
    | Undo
    | Redo
    | FocusOn PersonId Lineage
    | ShowWholeTree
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
        Import opening ->
            ( model, File.Select.file [ "application/json", ".json", ".ged" ] (Imported opening) )

        Imported opening file ->
            ( model
            , Task.perform (Read opening (File.name file))
                (if isGedcom (File.name file) then
                    Task.map Gedcom.latin1 (File.toBytes file)

                 else
                    File.toString file
                )
            )

        Read opening name text ->
            case
                ( if isGedcom name then
                    Gedcom.parse text |> Result.map Document.fromTree

                  else
                    Json.decode text
                , ( opening, model.file )
                )
            of
                ( Ok theirs, ( Merge, Just file ) ) ->
                    let
                        document : Document
                        document =
                            Document.reconcile file.document theirs
                    in
                    ( { model
                        | file = Just { file | document = document, tree = Document.toTree document }
                        , importError = Nothing
                      }
                    , relayoutAfterRepaint
                    )

                ( Ok document, _ ) ->
                    let
                        tree : Tree
                        tree =
                            Document.toTree document
                    in
                    ( { model
                        | file =
                            Just
                                { name = name
                                , document = document
                                , history = History.empty
                                , tree = tree
                                , layout = layoutOf tree Nothing
                                , focus = Nothing
                                , selected = Nothing
                                , camera = Camera.initial
                                , settledZoom = Camera.initial.zoom
                                , cameraMoves = 0
                                , moving = False
                                , pressedPointers = Dict.empty
                                , dragDistance = 0
                                }
                        , importError = Nothing
                      }
                    , zoomToFit
                    )

                ( Err error, _ ) ->
                    ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )

        Export ->
            ( model
            , model.file
                |> Maybe.map (\file -> File.Download.string (jsonName file.name) "application/json" (Json.encode file.document))
                |> Maybe.withDefault Cmd.none
            )

        Select id ->
            ( mapFile
                (\file ->
                    if file.dragDistance > maxClickWobble then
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
            ( editAndRecord (\tieBreaker -> Document.updatePerson tieBreaker id (\p -> { p | featured = featured })) model
            , relayoutAfterRepaint
            )

        Undo ->
            ( updateDocumentAndHistory History.undo model, relayoutAfterRepaint )

        Redo ->
            ( updateDocumentAndHistory History.redo model, relayoutAfterRepaint )

        FocusOn id lineage ->
            refocus (Just (Focus id lineage)) model

        ShowWholeTree ->
            refocus Nothing model

        Relayout ->
            ( mapFile (\file -> { file | layout = layoutOf file.tree file.focus }) model, Cmd.none )

        ZoomBy factor ->
            ( model
            , Dom.getViewportOf chartId
                |> Task.attempt
                    (Result.map (\{ viewport } -> StepZoomAround factor (Point (viewport.width / 2) (viewport.height / 2)))
                        >> Result.withDefault NoOp
                    )
            )

        ZoomAround factor at ->
            moveCameraThenSettle (Camera.zoomAround factor at) model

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
            moveCameraThenSettle (Camera.panBy dx dy) model

        PointerDown pointer ->
            ( mapFile
                (\file ->
                    { file
                        | pressedPointers = Dict.insert pointer.id pointer.at file.pressedPointers
                        , dragDistance =
                            if Dict.isEmpty file.pressedPointers then
                                0

                            else
                                file.dragDistance
                    }
                )
                model
            , Cmd.none
            )

        PointerMove pointer ->
            case model.file |> Maybe.andThen (\file -> Dict.get pointer.id file.pressedPointers |> Maybe.map (Tuple.pair file)) of
                Just ( file, from ) ->
                    let
                        pressedAfterMove : Dict Int Point
                        pressedAfterMove =
                            Dict.insert pointer.id pointer.at file.pressedPointers

                        follow : Camera -> Camera
                        follow =
                            case ( Dict.values file.pressedPointers, Dict.values pressedAfterMove ) of
                                ( [ a, b ], [ a2, b2 ] ) ->
                                    Camera.pinch { before = ( a, b ), after = ( a2, b2 ) }

                                _ ->
                                    Camera.panBy (pointer.at.x - from.x) (pointer.at.y - from.y)
                    in
                    moveCameraThenSettle follow
                        { model
                            | file =
                                Just
                                    { file
                                        | pressedPointers = pressedAfterMove
                                        , dragDistance = file.dragDistance + abs (pointer.at.x - from.x) + abs (pointer.at.y - from.y)
                                    }
                        }

                Nothing ->
                    ( model, Cmd.none )

        PointerUp id ->
            case model.file of
                Just file ->
                    ( { model | file = Just { file | pressedPointers = Dict.remove id file.pressedPointers } }
                    , Cmd.batch
                        [ settleAfterPause file.cameraMoves
                        , forgetDragAfterItsClick
                        ]
                    )

                Nothing ->
                    ( model, Cmd.none )

        ForgetDrag ->
            ( mapFile
                (\file ->
                    if Dict.isEmpty file.pressedPointers then
                        { file | dragDistance = 0 }

                    else
                        file
                )
                model
            , Cmd.none
            )

        Settle cameraMoves ->
            ( mapFile
                (\file ->
                    if cameraMoves == file.cameraMoves && Dict.isEmpty file.pressedPointers then
                        { file | settledZoom = file.camera.zoom, moving = False }

                    else
                        file
                )
                model
            , Cmd.none
            )

        ScrolledBy dx dy ->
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


moveCameraThenSettle : (Camera -> Camera) -> Model -> ( Model, Cmd Msg )
moveCameraThenSettle move model =
    case model.file of
        Just file ->
            ( { model | file = Just { file | camera = move file.camera, cameraMoves = file.cameraMoves + 1, moving = True } }
            , settleAfterPause (file.cameraMoves + 1)
            )

        Nothing ->
            ( model, Cmd.none )


settleAfterPause : Int -> Cmd Msg
settleAfterPause cameraMoves =
    Process.sleep 150 |> Task.perform (\_ -> Settle cameraMoves)


{-| A timeout runs after the click event that follows the pointerup, if any.
-}
forgetDragAfterItsClick : Cmd Msg
forgetDragAfterItsClick =
    Process.sleep 0 |> Task.perform (\_ -> ForgetDrag)


maxClickWobble : Float
maxClickWobble =
    4


zoomToFit : Cmd Msg
zoomToFit =
    Dom.getViewportOf chartId |> Task.attempt (Result.map Fitted >> Result.withDefault NoOp)


chartId : String
chartId =
    "chart"


panOrZoomOnWheel : Html.Attribute Msg
panOrZoomOnWheel =
    let
        toPixels : Decode.Decoder (Float -> Float)
        toPixels =
            Decode.map
                (\deltaMode ->
                    if deltaMode == domDeltaLine then
                        (*) lineHeight

                    else if deltaMode == domDeltaPage then
                        (*) pageHeight

                    else
                        identity
                )
                (Decode.oneOf [ Decode.field "deltaMode" Decode.int, Decode.succeed 0 ])

        ( domDeltaLine, domDeltaPage ) =
            ( 1, 2 )

        ( lineHeight, pageHeight ) =
            ( 16, 400 )
    in
    Events.preventDefaultOn "wheel"
        (Decode.map5
            (\ctrl shift pixels ( dx, dy ) at ->
                ( if ctrl then
                    ZoomAround (e ^ (clamp -50 50 (pixels dy) * -0.01)) at

                  else if shift && dx == 0 then
                    PanBy -(pixels dy) 0

                  else
                    PanBy -(pixels dx) -(pixels dy)
                , True
                )
            )
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.oneOf [ Decode.field "shiftKey" Decode.bool, Decode.succeed False ])
            toPixels
            (Decode.map2 Tuple.pair
                (Decode.oneOf [ Decode.field "deltaX" Decode.float, Decode.succeed 0 ])
                (Decode.field "deltaY" Decode.float)
            )
            pointInView
        )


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


{-| The view still scrolls when a card off screen gets focus.
-}
panInsteadOfScrolling : Html.Attribute Msg
panInsteadOfScrolling =
    Events.on "scroll"
        (Decode.map2 ScrolledBy
            (Decode.at [ "currentTarget", "scrollLeft" ] Decode.float)
            (Decode.at [ "currentTarget", "scrollTop" ] Decode.float)
        )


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


{-| Cards are sized from the whole tree, so that a card shows the same facts
whether or not the focus hides the people they mention.
-}
layoutOf : Tree -> Maybe Focus -> Layout
layoutOf tree focus =
    Layout.layout (Chart.sizeOf tree)
        (case focus of
            Just { on, lineage } ->
                Tree.focus lineage on tree

            Nothing ->
                tree
        )


refocus : Maybe Focus -> Model -> ( Model, Cmd Msg )
refocus focus model =
    ( mapFile (\file -> { file | focus = focus, layout = layoutOf file.tree focus }) model, zoomToFit )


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


editAndRecord : (Document.TieBreaker -> Document -> Document) -> Model -> Model
editAndRecord change =
    updateDocumentAndHistory
        (\tieBreaker before history ->
            let
                after : Document
                after =
                    change tieBreaker before
            in
            Just ( after, History.record { before = before, after = after } history )
        )


updateDocumentAndHistory : (Document.TieBreaker -> Document -> History -> Maybe ( Document, History )) -> Model -> Model
updateDocumentAndHistory change model =
    let
        ( tieBreaker, seed ) =
            Random.step Document.randomTieBreaker model.seed
    in
    mapFile
        (\file ->
            case change tieBreaker file.document file.history of
                Just ( document, history ) ->
                    { file | document = document, history = history, tree = Document.toTree document }

                Nothing ->
                    file
        )
        { model | seed = seed }


relayoutAfterRepaint : Cmd Msg
relayoutAfterRepaint =
    Process.sleep 30 |> Task.perform (\_ -> Relayout)


mapFile : (OpenFile -> OpenFile) -> Model -> Model
mapFile f model =
    { model | file = Maybe.map f model.file }



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    if model.file == Nothing then
        Sub.none

    else
        Browser.Events.onKeyDown undoShortcut


undoShortcut : Decode.Decoder Msg
undoShortcut =
    Decode.map4
        (\key control meta shift ->
            case ( control || meta, String.toLower key, shift ) of
                ( True, "z", False ) ->
                    Decode.succeed Undo

                ( True, "z", True ) ->
                    Decode.succeed Redo

                ( True, "y", _ ) ->
                    Decode.succeed Redo

                _ ->
                    Decode.fail "not an undo shortcut"
        )
        (Decode.field "key" Decode.string)
        (Decode.field "ctrlKey" Decode.bool)
        (Decode.field "metaKey" Decode.bool)
        (Decode.field "shiftKey" Decode.bool)
        |> Decode.andThen identity



-- VIEW


view : Model -> Html Msg
view model =
    Html.div
        [ Attr.class "flex min-h-screen flex-col md:h-screen"
        , Events.preventDefaultOn "dragover" (Decode.succeed ( NoOp, True ))
        , Events.preventDefaultOn "drop" (Decode.map (\file -> ( Imported Replace file, True )) droppedFile)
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
        , case model.file of
            Just { history } ->
                Html.div [ toolbarClass, Attr.attribute "role" "group", Attr.attribute "aria-label" "Edit" ]
                    [ fileButton [ Events.onClick Undo, Attr.disabled (List.isEmpty history.past), Attr.attribute "aria-keyshortcuts" "Control+Z Meta+Z" ] "Undo"
                    , fileButton [ Events.onClick Redo, Attr.disabled (List.isEmpty history.future), Attr.attribute "aria-keyshortcuts" "Control+Shift+Z Meta+Shift+Z Control+Y" ] "Redo"
                    ]

            Nothing ->
                Html.text ""
        , Html.nav [ toolbarClass, Attr.attribute "aria-label" "File" ]
            [ fileButton [ Events.onClick (Import Replace) ] "Import…"
            , fileButton [ Events.onClick (Import Merge), Attr.disabled (model.file == Nothing) ] "Merge…"
            , fileButton [ Events.onClick Export, Attr.disabled (model.file == Nothing) ] "Export"
            ]
        ]


{-| The first file dropped on the page; a drop with no file is ignored.
-}
droppedFile : Decode.Decoder File
droppedFile =
    Decode.at [ "dataTransfer", "files" ] (Decode.index 0 File.decoder)


toolbarClass : Html.Attribute msg
toolbarClass =
    Attr.class "flex gap-2 font-sans text-[15px] print:hidden"


fileButton : List (Html.Attribute Msg) -> String -> Html Msg
fileButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 cursor-pointer rounded-lg border border-rule bg-card px-4 font-medium disabled:cursor-default disabled:opacity-50"
            :: attributes
        )
        [ Html.text label ]


viewTree : OpenFile -> Html Msg
viewTree { tree, layout, focus, selected, camera, settledZoom, moving } =
    Html.main_ [ Attr.class "relative flex min-h-0 flex-1 flex-wrap" ]
        [ Html.section
            ([ Attr.id chartId
             , Attr.class "relative min-h-[60vh] min-w-0 flex-[999_1_560px] touch-none overflow-hidden md:max-h-full md:min-h-0 print:overflow-visible"
             , Attr.attribute "aria-label" "Family tree"
             , panOrZoomOnWheel
             , panInsteadOfScrolling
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
        , focus
            |> Maybe.andThen (\{ on, lineage } -> Tree.person on tree |> Maybe.map (viewFocus lineage))
            |> Maybe.withDefault (Html.text "")
        , selected
            |> Maybe.andThen (\id -> Tree.person id tree)
            |> Maybe.map (viewPanel tree focus)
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


viewFocus : Lineage -> Person -> Html Msg
viewFocus lineage p =
    let
        shown : String
        shown =
            case lineage of
                Ancestors ->
                    "ancestors"

                Descendants ->
                    "descendants"

                Both ->
                    "ancestors and descendants"
    in
    Html.div [ Attr.class "absolute top-4 left-4 flex items-center gap-3 rounded-lg border border-rule bg-card py-1 pr-1 pl-3.5 font-sans text-[15px] shadow-sm print:hidden" ]
        [ Html.p [] [ Html.text (p.given ++ " " ++ p.surname ++ "’s " ++ shown) ]
        , fileButton [ Events.onClick ShowWholeTree ] "Show whole tree"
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


viewPanel : Tree -> Maybe Focus -> Person -> Html Msg
viewPanel tree focus p =
    let
        focusButton : Lineage -> String -> Html Msg
        focusButton lineage label =
            let
                pressed : Bool
                pressed =
                    focus == Just (Focus p.id lineage)
            in
            Html.button
                [ Attr.type_ "button"
                , Attr.classList
                    [ ( "min-h-11 flex-1 cursor-pointer font-medium not-first:border-l not-first:border-rule", True )
                    , ( "bg-ink text-paper", pressed )
                    ]
                , Attr.attribute "aria-pressed"
                    (if pressed then
                        "true"

                     else
                        "false"
                    )
                , Events.onClick
                    (if pressed then
                        ShowWholeTree

                     else
                        FocusOn p.id lineage
                    )
                ]
                [ Html.text label ]
    in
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
        , Html.div
            [ Attr.class "flex shrink-0 overflow-hidden rounded-lg border border-rule bg-card"
            , Attr.attribute "role" "group"
            , Attr.attribute "aria-label" "Show only"
            ]
            [ focusButton Ancestors "Ancestors"
            , focusButton Descendants "Descendants"
            , focusButton Both "Both"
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
