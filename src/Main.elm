port module Main exposing (Draft, Focus, LinkForm, Model, Msg(..), OpenFile, Pointer, SheetPull, init, main, update, view)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Camera exposing (Camera, Point)
import Chart
import Dict exposing (Dict)
import Document exposing (Document, LinkProblem(..), Relative(..))
import File exposing (File)
import File.Download
import File.Select
import Format.Gedcom as Gedcom
import Format.Json as Json
import History exposing (History)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Json.Decode as Decode
import Knowledge
import Layout exposing (Layout)
import PersonDetail exposing (Detail(..))
import Process
import Random
import Task
import Tree exposing (Death(..), Family, FamilyId, Lineage(..), Person, PersonId, Tree)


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
    , editing : Bool

    -- What is typed in a field until it is left, so that a redraw meanwhile keeps it.
    , draft : Maybe Draft
    , linkForm : LinkForm

    -- As last imported or exported, to tell whether there are changes to lose.
    , savedTree : Tree
    , unsaved : Bool
    , camera : Camera
    , settledZoom : Float
    , cameraMoves : Int
    , moving : Bool
    , pressedPointers : Dict Int Point
    , dragDistance : Float
    , sheetPull : Maybe SheetPull
    }


{-| On a phone the panel is a sheet over the chart, pulled down by its handle
to close it.
-}
type alias SheetPull =
    { from : Float
    , to : Float
    , held : Bool
    }


sheetPulledBy : SheetPull -> Float
sheetPulledBy pull =
    max 0 (pull.to - pull.from)


pullToClose : Float
pullToClose =
    80


{-| Shows only part of the tree; the file keeps the whole of it.
-}
type alias Focus =
    { on : PersonId
    , lineage : Lineage
    }


type alias Draft =
    { field : String
    , text : String
    }


{-| Choosing someone already in the tree to tie to the selected person.
-}
type alias LinkForm =
    { relative : Relative
    , other : Maybe PersonId
    , problem : Maybe LinkProblem
    }


emptyLinkForm : LinkForm
emptyLinkForm =
    { relative = Spouse, other = Nothing, problem = Nothing }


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


type Msg
    = Import
    | Imported File
    | Read String String
    | Export
    | Select PersonId
    | SetFeatured PersonId Bool
    | Edit Bool
    | GrabSheet Float
    | PullSheet Float
    | LetGoOfSheet
    | TapSheetHandle
    | TypeInto String String
    | SetDetail PersonId Detail String
    | SetLiving PersonId Bool
    | SetMarried FamilyId String
    | AddRelative PersonId Relative
    | DeletePerson PersonId
    | AddPerson
    | StartNewTree
    | ChooseLinkRelative Relative
    | ChooseLinkPerson (Maybe PersonId)
    | Link PersonId Relative PersonId
    | Unlink FamilyId PersonId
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


{-| Tells the page whether leaving it would lose changes.
-}
port warnBeforeLeaving : Bool -> Cmd msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( next, cmd ) =
            updateModel msg model

        unsaved : Model -> Bool
        unsaved =
            .file >> Maybe.map .unsaved >> Maybe.withDefault False
    in
    if unsaved next /= unsaved model then
        ( next, Cmd.batch [ cmd, warnBeforeLeaving (unsaved next) ] )

    else
        ( next, cmd )


updateModel : Msg -> Model -> ( Model, Cmd Msg )
updateModel msg model =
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
                    Gedcom.parse text |> Result.map Document.fromTree

                else
                    Json.decode text
            of
                Ok document ->
                    ( { model | file = Just (openFile name document), importError = Nothing }, zoomToFit )

                Err error ->
                    ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )

        Export ->
            ( mapFile (\file -> { file | savedTree = file.tree, unsaved = False }) model
            , model.file
                |> Maybe.map (\file -> File.Download.string (jsonName file.name) "application/json" (Json.encode file.document))
                |> Maybe.withDefault Cmd.none
            )

        Select id ->
            ( mapFile
                (\file ->
                    if file.dragDistance > maxClickWobble then
                        file

                    else if file.selected == Just id then
                        closePanel file

                    else
                        { file | selected = Just id, draft = Nothing, linkForm = emptyLinkForm, sheetPull = Nothing }
                )
                model
            , Cmd.none
            )

        SetFeatured id featured ->
            ( editAndRecord (\tieBreaker -> Document.updatePerson tieBreaker id (\p -> { p | featured = featured })) model
            , relayoutAfterRepaint
            )

        Edit editing ->
            ( mapFile (\file -> { file | editing = editing, draft = Nothing }) model
            , if editing then
                focusField Given

              else
                Cmd.none
            )

        GrabSheet y ->
            ( mapFile (\file -> { file | sheetPull = Just { from = y, to = y, held = True } }) model, Cmd.none )

        PullSheet y ->
            ( mapFile
                (\file ->
                    case file.sheetPull of
                        Just pull ->
                            if pull.held then
                                { file | sheetPull = Just { pull | to = y } }

                            else
                                file

                        Nothing ->
                            file
                )
                model
            , Cmd.none
            )

        LetGoOfSheet ->
            ( mapFile
                (\file ->
                    case file.sheetPull of
                        Just pull ->
                            if sheetPulledBy pull >= pullToClose then
                                closePanel file

                            else
                                { file | sheetPull = Just { pull | held = False } }

                        Nothing ->
                            file
                )
                model
            , Cmd.none
            )

        TapSheetHandle ->
            ( mapFile
                (\file ->
                    case file.sheetPull of
                        Just pull ->
                            if sheetPulledBy pull > maxClickWobble then
                                { file | sheetPull = Nothing }

                            else
                                closePanel file

                        Nothing ->
                            closePanel file
                )
                model
            , Cmd.none
            )

        TypeInto field text ->
            ( mapFile (\file -> { file | draft = Just (Draft field text) }) model, Cmd.none )

        SetDetail id detail typed ->
            ( editPersonIfChanged id (PersonDetail.set detail typed) model |> mapFile (\file -> { file | draft = Nothing })
            , relayoutAfterRepaint
            )

        SetLiving id living ->
            ( editPersonIfChanged id (PersonDetail.setLiving living) model, relayoutAfterRepaint )

        SetMarried family typed ->
            let
                married : Maybe Int
                married =
                    String.toInt (String.trim typed)
            in
            ( (if married /= Nothing || String.isEmpty (String.trim typed) then
                editAndRecord (\tieBreaker -> Document.updateFamily tieBreaker family (\partnership -> { partnership | married = married })) model

               else
                model
              )
                |> mapFile (\file -> { file | draft = Nothing })
            , relayoutAfterRepaint
            )

        AddRelative id relative ->
            let
                ( ids, seed ) =
                    Random.step Document.newIds model.seed

                added : Model
                added =
                    { model | seed = seed }
                        |> updateDocumentAndHistory
                            (\tieBreaker before history ->
                                Document.addRelative ids tieBreaker relative id before
                                    |> Maybe.map (\after -> ( after, History.record { before = before, after = after } history ))
                            )
                        |> mapFile (openNewcomer ids.person)
            in
            ( added, focusField Given )

        AddPerson ->
            ( addPerson model, Cmd.batch [ focusField Given, zoomToFit ] )

        StartNewTree ->
            ( addPerson { model | file = Just (openFile "family-tree.json" (Document.emptyTree "Our family")), importError = Nothing }
            , Cmd.batch [ focusField Given, zoomToFit ]
            )

        ChooseLinkRelative relative ->
            ( mapFile (\file -> { file | linkForm = { relative = relative, other = file.linkForm.other, problem = Nothing } }) model, Cmd.none )

        ChooseLinkPerson other ->
            ( mapFile (\file -> { file | linkForm = { relative = file.linkForm.relative, other = other, problem = Nothing } }) model, Cmd.none )

        Link id relative other ->
            let
                ( familyIds, afterIds ) =
                    Random.step Document.newIds model.seed

                ( tieBreaker, seed ) =
                    Random.step Document.randomTieBreaker afterIds
            in
            case model.file |> Maybe.map (.document >> Document.link tieBreaker familyIds.family relative id other) of
                Just (Ok after) ->
                    ( { model | seed = seed }
                        |> updateDocumentAndHistory (\_ before history -> Just ( after, History.record { before = before, after = after } history ))
                        |> mapFile (\file -> { file | linkForm = emptyLinkForm, layout = layoutOf file.tree file.focus })
                    , Cmd.none
                    )

                Just (Err problem) ->
                    ( mapFile (\file -> { file | linkForm = { relative = relative, other = Just other, problem = Just problem } }) model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        DeletePerson id ->
            ( editAndRecord (\tieBreaker -> Document.deletePerson tieBreaker id) model
                |> mapFile (\file -> { file | layout = layoutOf file.tree file.focus })
            , Cmd.none
            )

        Unlink family id ->
            ( editAndRecord (\tieBreaker -> Document.unlink tieBreaker family id) model
                |> mapFile (\file -> { file | layout = layoutOf file.tree file.focus })
            , Cmd.none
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


openFile : String -> Document -> OpenFile
openFile name document =
    let
        tree : Tree
        tree =
            Document.toTree document
    in
    { name = name
    , document = document
    , history = History.empty
    , tree = tree
    , layout = layoutOf tree Nothing
    , focus = Nothing
    , selected = Nothing
    , editing = False
    , draft = Nothing
    , linkForm = emptyLinkForm
    , savedTree = tree
    , unsaved = False
    , camera = Camera.initial
    , settledZoom = Camera.initial.zoom
    , cameraMoves = 0
    , moving = False
    , pressedPointers = Dict.empty
    , dragDistance = 0
    , sheetPull = Nothing
    }


{-| Someone with no relatives yet. The whole tree is shown again, since a
focus on someone else would hide them.
-}
addPerson : Model -> Model
addPerson model =
    let
        ( ids, seed ) =
            Random.step Document.newIds model.seed
    in
    { model | seed = seed }
        |> editAndRecord (\tieBreaker -> Document.addPerson tieBreaker ids.person)
        |> mapFile (\file -> openNewcomer ids.person { file | focus = Nothing })


{-| Selects someone just added and opens them for editing, with a card.
-}
openNewcomer : PersonId -> OpenFile -> OpenFile
openNewcomer id file =
    if Dict.member id file.tree.people then
        { file | selected = Just id, editing = True, draft = Nothing, linkForm = emptyLinkForm, layout = layoutOf file.tree file.focus }

    else
        file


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


closePanel : OpenFile -> OpenFile
closePanel file =
    { file | selected = Nothing, editing = False, draft = Nothing, linkForm = emptyLinkForm, sheetPull = Nothing }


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


editPersonIfChanged : PersonId -> (Person -> Person) -> Model -> Model
editPersonIfChanged id change model =
    case model.file |> Maybe.andThen (\file -> Tree.person id file.tree) of
        Just p ->
            if change p == p then
                model

            else
                editAndRecord (\tieBreaker -> Document.updatePerson tieBreaker id change) model

        Nothing ->
            model


focusField : Detail -> Cmd Msg
focusField detail =
    Dom.focus (fieldId detail) |> Task.attempt (\_ -> NoOp)


fieldId : Detail -> String
fieldId detail =
    "detail-" ++ String.replace " " "-" (String.toLower (PersonDetail.label detail))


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
                    let
                        tree : Tree
                        tree =
                            Document.toTree document
                    in
                    forgetWhoIsGone
                        { file | document = document, history = history, tree = tree, unsaved = tree /= file.savedTree, draft = Nothing }

                Nothing ->
                    file
        )
        { model | seed = seed }


{-| After a change, undo included, lets go of people and families that are
no longer in the tree.
-}
forgetWhoIsGone : OpenFile -> OpenFile
forgetWhoIsGone file =
    let
        stillThere : PersonId -> Bool
        stillThere id =
            Dict.member id file.tree.people

        selected : Maybe PersonId
        selected =
            file.selected |> Maybe.andThen (\id -> Tree.person id file.tree |> Maybe.map .id)

        linkForm : LinkForm
        linkForm =
            case file.linkForm.relative of
                Child (Just family) ->
                    if List.any (\f -> f.id == family) file.tree.families then
                        file.linkForm

                    else
                        emptyLinkForm

                _ ->
                    file.linkForm
    in
    { file
        | selected = selected
        , editing = file.editing && selected /= Nothing
        , focus = file.focus |> Maybe.andThen (\f -> Maybe.map (always f) (Tree.person f.on file.tree))
        , linkForm =
            if Maybe.map stillThere linkForm.other == Just False then
                emptyLinkForm

            else
                linkForm
    }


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
    Decode.map5
        (\key control meta shift inTextField ->
            if inTextField then
                Decode.fail "a text field undoes its own typing"

            else
                undoOrRedo ( control || meta, String.toLower key, shift )
        )
        (Decode.field "key" Decode.string)
        (Decode.field "ctrlKey" Decode.bool)
        (Decode.field "metaKey" Decode.bool)
        (Decode.field "shiftKey" Decode.bool)
        (Decode.oneOf
            [ Decode.map2 (\tag inputType -> tag == "TEXTAREA" || (tag == "INPUT" && inputType == "text"))
                (Decode.at [ "target", "tagName" ] Decode.string)
                (Decode.oneOf [ Decode.at [ "target", "type" ] Decode.string, Decode.succeed "" ])
            , Decode.succeed False
            ]
        )
        |> Decode.andThen identity


undoOrRedo : ( Bool, String, Bool ) -> Decode.Decoder Msg
undoOrRedo shortcut =
    case shortcut of
        ( True, "z", False ) ->
            Decode.succeed Undo

        ( True, "z", True ) ->
            Decode.succeed Redo

        ( True, "y", _ ) ->
            Decode.succeed Redo

        _ ->
            Decode.fail "not an undo shortcut"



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
                Html.main_ [ Attr.class "flex flex-1 items-center justify-center" ]
                    [ placeholderCard StartNewTree "start a new tree" ]
        ]


{-| An outlined card for someone not yet in the tree; choosing it adds them.
-}
placeholderCard : Msg -> String -> Html Msg
placeholderCard action purpose =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "card-placeholder"
        , Attr.attribute "aria-label" ("John Doe: " ++ purpose)
        , Events.onClick action
        ]
        [ Html.span [ Attr.class "card-line card-name" ] [ Html.text "John Doe" ]
        , Html.span [ Attr.class "card-line card-dates" ] [ Html.text "? – ?" ]
        , Html.span [ Attr.class "card-placeholder-action" ]
            [ Html.text ("+ " ++ String.left 1 (String.toUpper purpose) ++ String.dropLeft 1 purpose) ]
        ]


{-| The family's name and summary, with the file buttons on the right, above
where the side panel opens.
-}
viewHeader : Model -> Html Msg
viewHeader model =
    Html.header [ Attr.class "flex flex-wrap items-start gap-x-6 gap-y-3 border-b border-rule px-8 pt-6 pb-4" ]
        [ Html.div [ Attr.class "mr-auto" ]
            (case model.file of
                Just file ->
                    [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ] [ Html.text file.tree.name ]
                    , Html.p [ Attr.class "mt-1 text-lg text-ink-soft italic" ] [ Html.text (generationsSurnamesAndSpan file) ]
                    , importErrorAlert model.importError
                    ]

                Nothing ->
                    [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ] [ Html.text "Ancestry" ]
                    , importErrorAlert model.importError
                    ]
            )
        , case model.file of
            Just file ->
                Html.div [ toolbarClass, Attr.attribute "role" "group", Attr.attribute "aria-label" "Edit" ]
                    [ fileButton [ Events.onClick AddPerson ] "Add person"
                    , fileButton [ Events.onClick Undo, Attr.disabled (List.isEmpty file.history.past), Attr.attribute "aria-keyshortcuts" "Control+Z Meta+Z" ] "Undo"
                    , fileButton [ Events.onClick Redo, Attr.disabled (List.isEmpty file.history.future), Attr.attribute "aria-keyshortcuts" "Control+Shift+Z Meta+Shift+Z Control+Y" ] "Redo"
                    ]

            Nothing ->
                Html.text ""
        , Html.nav [ toolbarClass, Attr.attribute "aria-label" "File" ]
            [ fileButton [ Events.onClick Import ] "Import…"
            , fileButton [ Events.onClick Export, Attr.disabled (model.file == Nothing) ] "Export"
            ]
        ]


importErrorAlert : Maybe String -> Html Msg
importErrorAlert importError =
    case importError of
        Just error ->
            Html.p [ Attr.class "mt-2 font-sans text-[15px] text-unknown", Attr.attribute "role" "alert" ] [ Html.text error ]

        Nothing ->
            Html.text ""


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
viewTree { tree, layout, focus, selected, editing, draft, linkForm, camera, settledZoom, moving, sheetPull } =
    Html.main_ [ Attr.class "flex min-h-0 flex-1 flex-wrap" ]
        [ Html.div [ Attr.class "relative flex min-h-[60vh] min-w-0 flex-[999_1_560px] md:max-h-full md:min-h-0" ]
            [ Html.section
                ([ Attr.id chartId
                 , Attr.class "relative min-w-0 flex-1 touch-none overflow-hidden print:overflow-visible"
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
            , if Dict.isEmpty tree.people then
                Html.div [ Attr.class "absolute inset-0 flex items-center justify-center" ]
                    [ placeholderCard AddPerson "add the first person" ]

              else
                Html.text ""
            , viewZoomButtons { coveredOnPhone = selected /= Nothing } camera.zoom
            , focus
                |> Maybe.andThen (\{ on, lineage } -> Tree.person on tree |> Maybe.map (viewFocus lineage))
                |> Maybe.withDefault (Html.text "")
            ]
        , selected
            |> Maybe.andThen (\id -> Tree.person id tree)
            |> Maybe.map
                (if editing then
                    viewEditor tree draft linkForm

                 else
                    viewPanel tree focus
                )
            |> Maybe.map (panel sheetPull)
            |> Maybe.withDefault (Html.text "")
        ]


viewZoomButtons : { coveredOnPhone : Bool } -> Float -> Html Msg
viewZoomButtons { coveredOnPhone } zoom =
    Html.div
        [ Attr.classList
            [ ( "zoom absolute bottom-4 left-4 flex items-center rounded-lg border border-rule bg-card font-sans text-[15px] shadow-sm print:hidden", True )
            , ( "max-md:hidden", coveredOnPhone )
            ]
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
    if Dict.isEmpty tree.people then
        ""

    else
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


viewPanel : Tree -> Maybe Focus -> Person -> List (Html Msg)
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
    , fileButton [ Events.onClick (Edit True) ] "Edit details"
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
                [ Html.h3 [ sectionHeadingClass ] [ Html.text "Story" ]
                , Html.p [ Attr.class "mt-1 font-serif text-lg/snug" ] [ Html.text story ]
                ]

        Nothing ->
            Html.text ""
    ]


{-| Beside the chart on a wide screen; on a phone, a sheet over its lower part.
-}
panel : Maybe SheetPull -> List (Html Msg) -> Html Msg
panel pull content =
    let
        held : Bool
        held =
            Maybe.map .held pull |> Maybe.withDefault False
    in
    Html.aside
        [ Attr.classList
            [ ( "sheet fixed inset-x-0 bottom-0 z-10 flex max-h-[60dvh] flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] shadow-[0_-4px_24px_rgb(0_0_0/0.15)] md:static md:z-auto md:max-h-full md:max-w-[420px] md:flex-[1_1_340px] md:rounded-none md:border-t-0 md:border-l md:shadow-none print:hidden", True )
            , ( "transition-transform", not held )
            ]
        , Attr.style "transform"
            (if held then
                "translateY(" ++ String.fromFloat (Maybe.map sheetPulledBy pull |> Maybe.withDefault 0) ++ "px)"

             else
                ""
            )
        , Attr.attribute "aria-label" "Selected person"
        ]
        [ sheetHandle
        , Html.div [ Attr.class "flex min-h-0 flex-1 flex-col gap-3.5 overflow-y-auto px-7 pb-7 md:pt-7" ] content
        ]


sheetHandle : Html Msg
sheetHandle =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "sheet-handle flex h-8 w-full shrink-0 cursor-grab touch-none items-center justify-center md:hidden"
        , Attr.attribute "aria-label" "Close"
        , Events.on "pointerdown" (Decode.map GrabSheet (Decode.field "clientY" Decode.float))
        , Events.on "pointermove" (Decode.map PullSheet (Decode.field "clientY" Decode.float))
        , Events.on "pointerup" (Decode.succeed LetGoOfSheet)
        , Events.on "pointercancel" (Decode.succeed LetGoOfSheet)
        , Events.onClick TapSheetHandle
        ]
        [ Html.span [ Attr.class "h-1.5 w-10 rounded-full bg-rule" ] [] ]


fullName : Person -> String
fullName p =
    case String.trim (p.given ++ " " ++ p.surname) of
        "" ->
            "Unnamed"

        name ->
            name


{-| The selected person's details as fields, and their family with ways to
add, remove and unlink relatives. Each field changes the tree when it is
left, so that one field is one step to undo.
-}
viewEditor : Tree -> Maybe Draft -> LinkForm -> Person -> List (Html Msg)
viewEditor tree draft linkForm p =
    let
        field : Detail -> Html Msg
        field detail =
            let
                attributes : List (Html.Attribute Msg)
                attributes =
                    draftable draft (fieldId detail) (PersonDetail.shown detail p)
                        ++ [ Attr.id (fieldId detail)
                           , Attr.class "min-h-11 min-w-0 rounded-lg border border-rule bg-card px-3 py-2 text-ink"
                           , Events.on "change" (Decode.map (SetDetail p.id detail) Events.targetValue)
                           ]

                input : Html Msg
                input =
                    case detail of
                        Story ->
                            Html.textarea (Attr.rows 4 :: attributes) []

                        _ ->
                            Html.input
                                (Attr.type_ "text"
                                    :: (if List.member detail [ Born, DeathYear, Sources ] then
                                            -- Not type=number: browsers report a half-typed number as empty, which would forget the year.
                                            Attr.attribute "inputmode" "numeric" :: attributes

                                        else
                                            attributes
                                       )
                                )
                                []
            in
            Html.label [ Attr.class "flex min-w-0 flex-col gap-1 text-ink-soft" ]
                [ Html.text (PersonDetail.label detail), input ]

        living : Bool
        living =
            p.death == Living

        birthFamily : Maybe Family
        birthFamily =
            Tree.birthFamily p.id tree

        families : List Family
        families =
            Tree.familiesOf p.id tree

        canAddParent : Bool
        canAddParent =
            Maybe.map (\family -> List.length family.partners < 2) birthFamily |> Maybe.withDefault True
    in
    [ Html.div [ Attr.class "flex items-start justify-between gap-4" ]
        [ Html.h2 [ Attr.class "font-serif text-[28px]/tight font-bold" ] [ Html.text (fullName p) ]
        , fileButton [ Events.onClick (Edit False) ] "Done"
        ]
    , Html.div [ Attr.class "grid grid-cols-2 gap-3" ]
        [ field Given, field Surname, field BirthSurname, field Born ]
    , field BirthPlace
    , Html.label [ Attr.class "flex min-h-11 cursor-pointer items-center gap-3 rounded-lg border border-rule bg-card px-3.5 font-medium" ]
        [ Html.input
            [ Attr.type_ "checkbox"
            , Attr.class "size-5 accent-gold"
            , Attr.checked living
            , Events.onCheck (SetLiving p.id)
            ]
            []
        , Html.text "Living"
        ]
    , if living then
        Html.text ""

      else
        Html.div [ Attr.class "grid grid-cols-2 gap-3" ] [ field DeathYear, field DeathPlace ]
    , Html.div [ Attr.class "grid grid-cols-2 gap-3" ] [ field Occupation, field Sources ]
    , field PhotoUrl
    , field Story
    , Html.h3 [ sectionHeadingClass ] [ Html.text "Family" ]
    , case birthFamily of
        Just family ->
            relativeRow
                { label = "Parents"
                , people = List.filterMap (\id -> Tree.person id tree) family.partners
                , remove = Unlink family.id p.id
                , removeLabel = "Remove " ++ fullName p ++ " from their parents"
                }

        Nothing ->
            Html.text ""
    , Html.div [ Attr.class "flex flex-col gap-3" ] (List.map (viewFamily tree draft p) families)
    , Html.div [ Attr.class "flex flex-wrap items-center gap-2", Attr.attribute "role" "group", Attr.attribute "aria-label" "Add a relative" ]
        (Html.span [ Attr.class "text-ink-soft" ] [ Html.text "Add" ]
            :: fileButton [ Events.onClick (AddRelative p.id Parent), Attr.disabled (not canAddParent) ] "Parent"
            :: fileButton [ Events.onClick (AddRelative p.id Spouse) ] "Spouse"
            :: fileButton [ Events.onClick (AddRelative p.id Sibling), Attr.disabled (birthFamily == Nothing) ] "Sibling"
            :: (if List.isEmpty families then
                    [ fileButton [ Events.onClick (AddRelative p.id (Child Nothing)) ] "Child" ]

                else
                    []
               )
        )
    , Html.Lazy.lazy3 viewLinkForm tree linkForm p
    , Html.button
        [ Attr.type_ "button"
        , Attr.class "mt-2 min-h-11 cursor-pointer rounded-lg border border-unknown px-4 font-medium text-unknown"
        , Events.onClick (DeletePerson p.id)
        ]
        [ Html.text ("Delete " ++ fullName p) ]
    ]


{-| A field shows what is being typed in it, or else what the tree holds.
-}
draftable : Maybe Draft -> String -> String -> List (Html.Attribute Msg)
draftable draft field stored =
    [ Attr.value
        (case draft of
            Just typing ->
                if typing.field == field then
                    typing.text

                else
                    stored

            Nothing ->
                stored
        )
    , Events.onInput (TypeInto field)
    ]


{-| Ties the person to someone already in the tree: pick how they are
related, and who.
-}
viewLinkForm : Tree -> LinkForm -> Person -> Html Msg
viewLinkForm tree linkForm p =
    let
        relatives : List ( String, String, Relative )
        relatives =
            ( "parent", "Parent", Parent )
                :: ( "spouse", "Spouse", Spouse )
                :: ( "sibling", "Sibling", Sibling )
                :: (case Tree.familiesOf p.id tree of
                        [] ->
                            [ ( "child", "Child", Child Nothing ) ]

                        families ->
                            List.map
                                (\family ->
                                    ( "child-" ++ family.id
                                    , case family.partners |> List.filter ((/=) p.id) |> List.filterMap (\id -> Tree.person id tree) of
                                        [] ->
                                            "Child"

                                        partners ->
                                            "Child with " ++ String.join " and " (List.map fullName partners)
                                    , Child (Just family.id)
                                    )
                                )
                                families
                   )

        others : List Person
        others =
            Dict.values tree.people
                |> List.filter (\other -> other.id /= p.id)
                |> List.sortBy (\other -> ( other.surname, other.given, Maybe.withDefault 0 other.born ))

        selectClass : Html.Attribute msg
        selectClass =
            Attr.class "min-h-11 min-w-0 rounded-lg border border-rule bg-card px-3 text-ink"
    in
    Html.fieldset [ Attr.class "flex flex-col gap-2 rounded-lg border border-rule p-3" ]
        [ Html.legend [ Attr.class "px-1 text-ink-soft" ] [ Html.text "Link someone already in the tree" ]
        , Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "As their"
            , Html.select
                [ selectClass
                , Events.on "change"
                    (Events.targetValue
                        |> Decode.andThen
                            (\value ->
                                case List.filter (\( key, _, _ ) -> key == value) relatives of
                                    ( _, _, relative ) :: _ ->
                                        Decode.succeed (ChooseLinkRelative relative)

                                    [] ->
                                        Decode.fail "not a relative"
                            )
                    )
                ]
                (List.map
                    (\( key, label, relative ) ->
                        Html.option [ Attr.value key, Attr.selected (relative == linkForm.relative) ] [ Html.text label ]
                    )
                    relatives
                )
            ]
        , Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "Person"
            , Html.select
                [ selectClass
                , Events.on "change"
                    (Decode.map
                        (\value ->
                            ChooseLinkPerson
                                (if String.isEmpty value then
                                    Nothing

                                 else
                                    Just value
                                )
                        )
                        Events.targetValue
                    )
                ]
                (Html.option [ Attr.value "", Attr.selected (linkForm.other == Nothing) ] [ Html.text "Choose someone…" ]
                    :: List.map
                        (\other ->
                            Html.option [ Attr.value other.id, Attr.selected (linkForm.other == Just other.id) ]
                                [ Html.text (fullName other ++ " (" ++ Chart.lifespan other ++ ")") ]
                        )
                        others
                )
            ]
        , Html.div []
            [ fileButton
                (case linkForm.other of
                    Just other ->
                        [ Events.onClick (Link p.id linkForm.relative other) ]

                    Nothing ->
                        [ Attr.disabled True ]
                )
                "Link"
            ]
        , case linkForm.problem of
            Just problem ->
                Html.p [ Attr.class "text-unknown", Attr.attribute "role" "alert" ] [ Html.text (linkProblemText problem) ]

            Nothing ->
                Html.text ""
        ]


linkProblemText : LinkProblem -> String
linkProblemText problem =
    case problem of
        SamePerson ->
            "Someone cannot be their own relative."

        NotInTree ->
            "That person is no longer in the tree."

        AlreadyRelated ->
            "They are already related that way."

        HasTwoParents ->
            "Both parents are already known."

        HasParents ->
            "Their parents are already known; link the parents instead."

        NoParentsKnown ->
            "Neither has known parents. Add a parent first."

        NotTheirFamily ->
            "That family is not theirs."

        TanglesTheLine ->
            "That would make someone their own ancestor, or marry them into their own line."


sectionHeadingClass : Html.Attribute msg
sectionHeadingClass =
    Attr.class "mt-2 text-xs font-semibold tracking-[0.14em] text-ink-soft uppercase"


{-| One of the person's marriages, or the family they head alone: the
partner, the marriage year and the children.
-}
viewFamily : Tree -> Maybe Draft -> Person -> Family -> Html Msg
viewFamily tree draft p family =
    let
        partners : List Person
        partners =
            family.partners |> List.filter ((/=) p.id) |> List.filterMap (\id -> Tree.person id tree)

        marriedField : List (Html Msg)
        marriedField =
            if List.isEmpty partners then
                []

            else
                [ Html.label [ Attr.class "flex items-center justify-between gap-3 text-ink-soft" ]
                    [ Html.text "Marriage year"
                    , Html.input
                        (draftable draft ("married-" ++ family.id) (Maybe.map String.fromInt family.married |> Maybe.withDefault "")
                            ++ [ Attr.type_ "text"
                               , Attr.attribute "inputmode" "numeric"
                               , Attr.class "min-h-11 w-28 rounded-lg border border-rule bg-card px-3 text-ink"
                               , Events.on "change" (Decode.map (SetMarried family.id) Events.targetValue)
                               ]
                        )
                        []
                    ]
                ]
    in
    Html.div [ Attr.class "flex flex-col gap-2 rounded-lg border border-rule p-3" ]
        (List.map
            (\partner ->
                relativeRow
                    { label = "Spouse"
                    , people = [ partner ]
                    , remove = Unlink family.id partner.id
                    , removeLabel = "Remove " ++ fullName partner ++ " as spouse"
                    }
            )
            partners
            ++ marriedField
            ++ List.map
                (\child ->
                    relativeRow
                        { label = "Child"
                        , people = [ child ]
                        , remove = Unlink family.id child.id
                        , removeLabel = "Remove " ++ fullName child ++ " as child"
                        }
                )
                (List.filterMap (\id -> Tree.person id tree) family.children)
            ++ [ Html.div []
                    [ fileButton
                        [ Events.onClick (AddRelative p.id (Child (Just family.id))) ]
                        (case partners of
                            [] ->
                                "Add child"

                            _ ->
                                "Add child with " ++ String.join " and " (List.map fullName partners)
                        )
                    ]
               ]
        )


relativeRow : { label : String, people : List Person, remove : Msg, removeLabel : String } -> Html Msg
relativeRow { label, people, remove, removeLabel } =
    Html.div [ Attr.class "flex items-center gap-2" ]
        [ Html.span [ Attr.class "w-16 shrink-0 text-ink-soft" ] [ Html.text label ]
        , Html.span [ Attr.class "flex min-w-0 flex-1 flex-wrap gap-x-2" ]
            (List.map
                (\relative ->
                    Html.button
                        [ Attr.type_ "button"
                        , Attr.class "min-h-11 cursor-pointer text-left font-medium underline decoration-rule underline-offset-4"
                        , Events.onClick (Select relative.id)
                        ]
                        [ Html.text (fullName relative) ]
                )
                people
            )
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "min-h-11 min-w-11 cursor-pointer rounded-lg text-ink-soft"
            , Attr.attribute "aria-label" removeLabel
            , Attr.title removeLabel
            , Events.onClick remove
            ]
            [ Html.text "✕" ]
        ]
