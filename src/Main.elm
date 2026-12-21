port module Main exposing (Draft, Flags, Focus, LinkForm, Model, Msg(..), OpenFile, Pointer, SheetPull, UnopenedSession, exportName, init, main, sessionOf, start, update, view)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Bytes exposing (Bytes)
import Camera exposing (Camera, Point)
import Chart
import Dict exposing (Dict)
import Document exposing (Document, LinkProblem(..), Relative(..))
import File exposing (File)
import File.Download
import File.Select
import Format.Archive as Archive
import Format.Gedcom as Gedcom
import Format.Json as Json
import History exposing (History)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Json.Decode as Decode
import Json.Encode as Encode
import Knowledge
import Layout exposing (Layout)
import Media exposing (Media)
import NameSearch
import PersonDetail exposing (Detail(..))
import Process
import Random
import Session exposing (Session)
import Svg
import Svg.Attributes as SvgAttr
import Task
import Time
import Tree exposing (Death(..), Family, FamilyId, Lineage(..), Person, PersonId, Tree)


main : Program Flags Model Msg
main =
    Browser.element
        { init = start
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- MODEL


type alias Model =
    { file : Maybe OpenFile
    , importError : Maybe String
    , menuOpen : Bool
    , unopenedSession : Maybe UnopenedSession
    , seed : Random.Seed
    }


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as our own JSON, or as an `.ancestry`
file with the photos once it has some.
-}
type alias OpenFile =
    { name : String
    , document : Document
    , media : Media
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
    , photoProblem : Maybe String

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


{-| Stays stored, to download, until the next tree opened replaces it.
-}
type alias UnopenedSession =
    { text : String
    , problem : Session.Unreadable
    }


type alias SheetPull =
    { from : Float
    , to : Float
    , held : Bool
    }


sheetPulledBy : Maybe SheetPull -> Float
sheetPulledBy =
    Maybe.map (\pull -> max 0 (pull.to - pull.from)) >> Maybe.withDefault 0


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


type alias LinkForm =
    { relative : Relative
    , typedName : String
    , highlightedSuggestion : Int
    , other : Maybe PersonId
    , problem : Maybe LinkProblem
    }


emptyLinkForm : LinkForm
emptyLinkForm =
    { relative = Spouse, typedName = "", highlightedSuggestion = 0, other = Nothing, problem = Nothing }


type alias Pointer =
    { id : Int
    , at : Point
    }


init : Model
init =
    { file = Nothing
    , importError = Nothing
    , menuOpen = False
    , unopenedSession = Nothing
    , seed = Random.initialSeed 0
    }


type alias Flags =
    { randomSeed : Int
    , storedSession : Maybe String
    }


start : Flags -> ( Model, Cmd Msg )
start flags =
    let
        seeded : Model
        seeded =
            { init | seed = Random.initialSeed flags.randomSeed }
    in
    case flags.storedSession of
        Nothing ->
            ( seeded, Cmd.none )

        Just text ->
            case Session.decode text of
                Ok session ->
                    let
                        file : OpenFile
                        file =
                            openFile session.name session.document

                        unsaved : Bool
                        unsaved =
                            file.tree /= session.savedTree
                    in
                    ( { seeded | file = Just { file | savedTree = session.savedTree, unsaved = unsaved } }
                    , Cmd.batch [ zoomToFit, warnBeforeLeaving unsaved, loadMediaFor file.tree ]
                    )

                Err problem ->
                    ( { seeded | unopenedSession = Just { text = text, problem = problem } }, Cmd.none )


loadMediaFor : Tree -> Cmd msg
loadMediaFor tree =
    case Dict.values tree.people |> List.filterMap .photoUrl |> List.filter Media.isPath of
        [] ->
            Cmd.none

        paths ->
            loadMedia paths


downloadJson : String -> String -> Cmd msg
downloadJson name =
    File.Download.string name "application/json"


sessionOf : Model -> Maybe Session
sessionOf =
    .file >> Maybe.map (\file -> { name = file.name, document = file.document, savedTree = file.savedTree })



-- UPDATE


type Msg
    = ToggleMenu
    | Import
    | Imported File
    | Read String String
    | ReadArchive String Bytes
    | Export
    | DownloadArchive String Bytes
    | DownloadUnopenedSession
    | DismissUnopenedSession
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
    | ChoosePhoto PersonId
    | PhotoChosen PersonId File
    | ResizePhoto PersonId String
    | PhotoResized Decode.Value
    | RemovePhoto PersonId
    | MediaLoaded Decode.Value
    | SetMarried FamilyId String
    | AddRelative PersonId Relative
    | DeletePerson PersonId
    | AddPerson
    | StartNewTree
    | ChooseLinkRelative Relative
    | TypeLinkName String
    | HighlightLinkSuggestion Int
    | ChooseLinkPerson PersonId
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


port warnBeforeLeaving : Bool -> Cmd msg


port storeSession : String -> Cmd msg


{-| Asks for a photo to be made small enough to keep in the file, answered
by `photoResized`.
-}
port resizePhoto : Encode.Value -> Cmd msg


port photoResized : (Decode.Value -> msg) -> Sub msg


{-| Keeps files for the tab, so that reloading the page still shows them;
`loadMedia` asks for them back, answered by `mediaLoaded`.
-}
port storeMedia : Encode.Value -> Cmd msg


port loadMedia : List String -> Cmd msg


port mediaLoaded : (Decode.Value -> msg) -> Sub msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( next, cmd ) =
            updateModel msg model

        unsaved : Model -> Bool
        unsaved =
            .file >> Maybe.map .unsaved >> Maybe.withDefault False

        -- Unchanged parts are the same objects, so comparing them is cheap.
        sessionChanged : Bool
        sessionChanged =
            sessionOf next /= sessionOf model
    in
    ( if sessionChanged then
        { next | unopenedSession = Nothing }

      else
        next
    , Cmd.batch
        [ cmd
        , if unsaved next /= unsaved model then
            warnBeforeLeaving (unsaved next)

          else
            Cmd.none
        , case ( sessionChanged, sessionOf next ) of
            ( True, Just session ) ->
                storeSession (Session.encode session)

            _ ->
                Cmd.none
        ]
    )


updateModel : Msg -> Model -> ( Model, Cmd Msg )
updateModel msg model =
    case msg of
        ToggleMenu ->
            ( { model | menuOpen = not model.menuOpen }, Cmd.none )

        Import ->
            ( { model | menuOpen = False }, File.Select.file [ ".ged", ".ancestry", "application/zip", ".zip" ] Imported )

        Imported file ->
            ( model
            , if Archive.isArchive (File.name file) then
                Task.perform (ReadArchive (File.name file)) (File.toBytes file)

              else
                Task.perform (Read (File.name file))
                    (if isGedcom (File.name file) then
                        Task.map Gedcom.latin1 (File.toBytes file)

                     else
                        File.toString file
                    )
            )

        ReadArchive name bytes ->
            case Archive.decode bytes of
                Ok ( document, media ) ->
                    let
                        file : OpenFile
                        file =
                            openFile name document
                    in
                    ( { model | file = Just { file | media = media }, importError = Nothing }
                    , Cmd.batch [ zoomToFit, storeMedia (encodeMedia media) ]
                    )

                Err error ->
                    ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )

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
            ( mapFile (\file -> { file | savedTree = file.tree, unsaved = False }) { model | menuOpen = False }
            , model.file
                |> Maybe.map export
                |> Maybe.withDefault Cmd.none
            )

        DownloadArchive name bytes ->
            ( model, File.Download.bytes name "application/zip" bytes )

        DownloadUnopenedSession ->
            ( model
            , model.unopenedSession
                |> Maybe.map (.text >> downloadJson "unopened-tree.json")
                |> Maybe.withDefault Cmd.none
            )

        DismissUnopenedSession ->
            ( { model | unopenedSession = Nothing }, Cmd.none )

        Select id ->
            ( mapFile
                (\file ->
                    if file.dragDistance > maxClickWobble then
                        file

                    else if file.selected == Just id then
                        closePanel file

                    else
                        showPanelFor (Just id) file.editing file
                )
                model
            , Cmd.none
            )

        SetFeatured id featured ->
            ( editPerson id (\p -> { p | featured = featured }) model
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
                    { file
                        | sheetPull =
                            Maybe.map
                                (\pull ->
                                    if pull.held then
                                        { pull | to = y }

                                    else
                                        pull
                                )
                                file.sheetPull
                    }
                )
                model
            , Cmd.none
            )

        LetGoOfSheet ->
            ( mapFile
                (\file ->
                    if sheetPulledBy file.sheetPull >= pullToClose then
                        closePanel file

                    else
                        { file | sheetPull = Maybe.map (\pull -> { pull | held = False }) file.sheetPull }
                )
                model
            , Cmd.none
            )

        TapSheetHandle ->
            ( mapFile
                (\file ->
                    if sheetPulledBy file.sheetPull > maxClickWobble then
                        { file | sheetPull = Nothing }

                    else
                        closePanel file
                )
                model
            , Cmd.none
            )

        TypeInto field text ->
            ( mapFile (\file -> { file | draft = Just (Draft field text) }) model, Cmd.none )

        SetDetail id detail typed ->
            ( editPerson id (PersonDetail.set detail typed) model |> mapFile (\file -> { file | draft = Nothing })
            , relayoutAfterRepaint
            )

        SetLiving id living ->
            ( editPerson id (PersonDetail.setLiving living) model, relayoutAfterRepaint )

        ChoosePhoto id ->
            ( model, File.Select.file [ "image/*" ] (PhotoChosen id) )

        PhotoChosen id photo ->
            ( model, Task.perform (ResizePhoto id) (File.toUrl photo) )

        ResizePhoto id dataUrl ->
            ( model, resizePhoto (Encode.object [ ( "person", Encode.string id ), ( "dataUrl", Encode.string dataUrl ) ]) )

        PhotoResized answer ->
            case Decode.decodeValue resizedPhoto answer of
                Ok ( id, Just ( path, dataUrl ) ) ->
                    ( model
                        |> mapFile (\file -> { file | media = Media.add path dataUrl file.media, photoProblem = Nothing })
                        |> editPerson id (\p -> { p | photoUrl = Just path })
                    , Cmd.batch [ storeMedia (encodeMedia (Media.add path dataUrl Media.empty)), relayoutAfterRepaint ]
                    )

                Ok ( _, Nothing ) ->
                    ( mapFile (\file -> { file | photoProblem = Just "That file is not a photo this browser can open." }) model, Cmd.none )

                Err _ ->
                    ( model, Cmd.none )

        RemovePhoto id ->
            ( editPerson id (\p -> { p | photoUrl = Nothing }) model, relayoutAfterRepaint )

        MediaLoaded files ->
            ( mapFile
                (\file ->
                    { file
                        | media =
                            Decode.decodeValue (Decode.keyValuePairs Decode.string) files
                                |> Result.withDefault []
                                |> List.foldl (\( path, dataUrl ) -> Media.add path dataUrl) file.media
                    }
                )
                model
            , Cmd.none
            )

        SetMarried family typed ->
            ( editAndRecord (\tieBreaker -> Document.updateFamily tieBreaker family (\p -> { p | married = PersonDetail.parseYear typed p.married })) model
                |> mapFile (\file -> { file | draft = Nothing })
            , relayoutAfterRepaint
            )

        AddRelative id relative ->
            let
                ( ids, seed ) =
                    Random.step Document.randomIds model.seed

                added : Model
                added =
                    { model | seed = seed }
                        |> updateDocumentAndHistory
                            (\tieBreaker before history ->
                                Document.addRelative ids tieBreaker relative id before
                                    |> Result.toMaybe
                                    |> Maybe.map (\after -> ( after, History.record { before = before, after = after } history ))
                            )
                        |> mapFile (selectForEditing ids.person)
            in
            ( added, focusField Given )

        AddPerson ->
            ( addPerson model, Cmd.batch [ focusField Given, zoomToFit ] )

        StartNewTree ->
            ( addPerson { model | file = Just (openFile "family-tree.json" (Document.empty "Our family")), importError = Nothing }
            , Cmd.batch [ focusField Given, zoomToFit ]
            )

        ChooseLinkRelative relative ->
            ( mapLinkForm (\form -> { form | relative = relative, problem = Nothing }) model, Cmd.none )

        TypeLinkName typedName ->
            ( mapLinkForm (\form -> { form | typedName = typedName, highlightedSuggestion = 0, other = Nothing, problem = Nothing }) model, Cmd.none )

        HighlightLinkSuggestion index ->
            ( mapLinkForm (\form -> { form | highlightedSuggestion = index }) model, Cmd.none )

        ChooseLinkPerson other ->
            let
                otherName : Maybe String
                otherName =
                    model.file |> Maybe.andThen (.tree >> Tree.person other) |> Maybe.map fullName
            in
            ( mapLinkForm (\form -> { form | other = Just other, typedName = Maybe.withDefault form.typedName otherName, problem = Nothing }) model, Cmd.none )

        Link id relative other ->
            let
                ( familyIds, afterIds ) =
                    Random.step Document.randomIds model.seed

                ( tieBreaker, seed ) =
                    Random.step Document.randomTieBreaker afterIds
            in
            case model.file |> Maybe.map (.document >> Document.link tieBreaker familyIds.family relative id other) of
                Just (Ok after) ->
                    ( { model | seed = seed }
                        |> updateDocumentAndHistory (\_ before history -> Just ( after, History.record { before = before, after = after } history ))
                        |> mapFile (\file -> relayout { file | linkForm = emptyLinkForm })
                    , Cmd.none
                    )

                Just (Err problem) ->
                    ( mapLinkForm (\form -> { form | relative = relative, other = Just other, problem = Just problem }) model, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        DeletePerson id ->
            ( editAndRecord (\tieBreaker -> Document.deletePerson tieBreaker id) model
                |> mapFile relayout
            , Cmd.none
            )

        Unlink family id ->
            ( editAndRecord (\tieBreaker -> Document.unlink tieBreaker family id) model
                |> mapFile relayout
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
            ( mapFile relayout model, Cmd.none )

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
    , media = Media.empty
    , history = History.empty
    , tree = tree
    , layout = layoutOf tree Nothing
    , focus = Nothing
    , selected = Nothing
    , editing = False
    , draft = Nothing
    , linkForm = emptyLinkForm
    , photoProblem = Nothing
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


addPerson : Model -> Model
addPerson model =
    let
        ( ids, seed ) =
            Random.step Document.randomIds model.seed
    in
    { model | seed = seed }
        |> editAndRecord (\tieBreaker -> Document.addPerson tieBreaker ids.person)
        -- A focus on someone else would hide them.
        |> mapFile (\file -> selectForEditing ids.person { file | focus = Nothing })


selectForEditing : PersonId -> OpenFile -> OpenFile
selectForEditing id file =
    if Dict.member id file.tree.people then
        relayout (showPanelFor (Just id) True file)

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


mapLinkForm : (LinkForm -> LinkForm) -> Model -> Model
mapLinkForm change =
    mapFile (\file -> { file | linkForm = change file.linkForm })


closePanel : OpenFile -> OpenFile
closePanel =
    showPanelFor Nothing False


showPanelFor : Maybe PersonId -> Bool -> OpenFile -> OpenFile
showPanelFor selected editing file =
    { file | selected = selected, editing = editing, draft = Nothing, linkForm = emptyLinkForm, sheetPull = Nothing }


relayout : OpenFile -> OpenFile
relayout file =
    { file | layout = layoutOf file.tree file.focus }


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
    ( mapFile (\file -> relayout { file | focus = focus }) model, zoomToFit )


isGedcom : String -> Bool
isGedcom name =
    String.endsWith ".ged" (String.toLower name)


{-| Our own JSON, or an `.ancestry` file once there are photos to go with it.
-}
export : OpenFile -> Cmd Msg
export file =
    if Archive.isArchive file.name || not (Dict.isEmpty (Media.usedIn file.tree file.media)) then
        Task.map2 (\zone now -> Archive.encode ( zone, now ) file.media file.document) Time.here Time.now
            |> Task.perform (DownloadArchive (exportName Archive.extension file.name))

    else
        downloadJson (exportName ".json" file.name) (Json.encode file.document)


{-| "trad.ged" is exported as "trad.json", or "trad.ancestry" with photos.
-}
exportName : String -> String -> String
exportName extension name =
    let
        knownExtension : Maybe String
        knownExtension =
            List.filter (\known -> String.endsWith known (String.toLower name)) [ ".ged", ".json", Archive.extension, ".zip" ] |> List.head
    in
    String.dropRight (knownExtension |> Maybe.map String.length |> Maybe.withDefault 0) name ++ extension


{-| A file as `storeMedia` and `mediaLoaded` pass it: `{ path: dataUrl }`.
-}
encodeMedia : Media -> Encode.Value
encodeMedia =
    Encode.dict identity Encode.string


{-| Who the photo is for, and the photo unless it could not be opened.
-}
resizedPhoto : Decode.Decoder ( PersonId, Maybe ( Media.Path, Media.DataUrl ) )
resizedPhoto =
    Decode.map2 Tuple.pair
        (Decode.field "person" Decode.string)
        (Decode.maybe (Decode.map2 Tuple.pair (Decode.field "path" Decode.string) (Decode.field "dataUrl" Decode.string)))


focusField : Detail -> Cmd Msg
focusField detail =
    Dom.focus (fieldId detail) |> Task.attempt (\_ -> NoOp)


fieldId : Detail -> String
fieldId detail =
    "detail-" ++ String.replace " " "-" (String.toLower (PersonDetail.label detail))


editPerson : PersonId -> (Person -> Person) -> Model -> Model
editPerson id change =
    editAndRecord (\tieBreaker -> Document.updatePerson tieBreaker id change)


editAndRecord : (Document.TieBreaker -> Document -> Document) -> Model -> Model
editAndRecord change =
    updateDocumentAndHistory
        (\tieBreaker before history ->
            let
                after : Document
                after =
                    change tieBreaker before
            in
            if Document.toTree after == Document.toTree before then
                Nothing

            else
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


forgetWhoIsGone : OpenFile -> OpenFile
forgetWhoIsGone file =
    let
        stillThere : PersonId -> Bool
        stillThere id =
            Dict.member id file.tree.people

        selected : Maybe PersonId
        selected =
            keepIf stillThere file.selected

        linkFormGone : Bool
        linkFormGone =
            Maybe.map stillThere file.linkForm.other
                == Just False
                || (case file.linkForm.relative of
                        Child (Just family) ->
                            not (List.any (\f -> f.id == family) file.tree.families)

                        HalfSibling parent ->
                            not (stillThere parent)

                        _ ->
                            False
                   )
    in
    { file
        | selected = selected
        , editing = file.editing && selected /= Nothing
        , focus = keepIf (.on >> stillThere) file.focus
        , linkForm =
            if linkFormGone then
                emptyLinkForm

            else
                file.linkForm
    }


keepIf : (a -> Bool) -> Maybe a -> Maybe a
keepIf keep =
    Maybe.andThen
        (\a ->
            if keep a then
                Just a

            else
                Nothing
        )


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
        Sub.batch [ Browser.Events.onKeyDown undoShortcut, photoResized PhotoResized, mediaLoaded MediaLoaded ]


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
        [ Attr.class "flex h-dvh flex-col print:h-auto"
        , Events.preventDefaultOn "dragover" (Decode.succeed ( NoOp, True ))
        , Events.preventDefaultOn "drop" (Decode.map (\file -> ( Imported file, True )) droppedFile)
        ]
        [ viewHeader model
        , case model.file of
            Just file ->
                viewTree file

            Nothing ->
                Html.main_ [ Attr.class "flex flex-1 items-center justify-center" ]
                    [ placeholderCard StartNewTree "Start a new tree" ]
        ]


placeholderCard : Msg -> String -> Html Msg
placeholderCard action label =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "card-placeholder"
        , Attr.attribute "aria-label" ("John Doe: " ++ String.toLower label)
        , Events.onClick action
        ]
        [ Html.span [ Attr.class "card-line card-name" ] [ Html.text "John Doe" ]
        , Html.span [ Attr.class "card-line card-dates" ] [ Html.text "? – ?" ]
        , Html.span [ Attr.class "card-placeholder-action" ]
            [ Html.text ("+ " ++ label) ]
        ]


{-| The family's name and summary, with the file buttons on the right, above
where the side panel opens. On a phone the file buttons are in a menu that
drops down over the chart.
-}
viewHeader : Model -> Html Msg
viewHeader model =
    Html.header
        [ Attr.classList [ ( "z-20", model.menuOpen ) ]
        , Attr.class "relative flex flex-wrap items-center gap-x-3 gap-y-2 border-b border-rule px-4 py-2 md:items-start md:gap-x-6 md:gap-y-3 md:px-8 md:pt-6 md:pb-4"
        ]
        [ if model.menuOpen then
            Html.div [ Attr.class "fixed inset-0 md:hidden", Attr.attribute "aria-hidden" "true", Events.onClick ToggleMenu ] []

          else
            Html.text ""
        , Html.div [ Attr.class "mr-auto min-w-0 max-md:flex-1 max-md:basis-0" ]
            [ Html.h1 [ Attr.class "truncate text-xl/tight font-semibold md:text-4xl/tight" ]
                [ Html.text (model.file |> Maybe.map (.tree >> .name) |> Maybe.withDefault "Ancestry") ]
            , model.file
                |> Maybe.map (\file -> Html.p [ Attr.class "truncate text-xs text-ink-soft italic md:mt-1 md:text-lg" ] [ Html.text (generationsSurnamesAndSpan file) ])
                |> Maybe.withDefault (Html.text "")
            , importErrorAlert model.importError
            , unopenedSessionAlert model.unopenedSession
            ]
        , iconButton
            [ Attr.class "relative rounded-lg border border-rule bg-card md:hidden print:hidden"
            , Attr.attribute "aria-label" "Menu"
            , Attr.attribute "aria-expanded" (boolAttribute model.menuOpen)
            , Attr.attribute "aria-controls" headerMenuId
            , Events.onClick ToggleMenu
            ]
            [ icon "M3 5h14M3 10h14M3 15h14" ]
        , Html.nav
            [ Attr.id headerMenuId
            , Attr.attribute "aria-label" "File"
            , Attr.classList [ ( "max-md:hidden", not model.menuOpen ) ]
            , Attr.class "flex gap-2 font-sans text-[15px] print:hidden max-md:absolute max-md:top-full max-md:right-4 max-md:mt-1 max-md:min-w-44 max-md:flex-col max-md:gap-0 max-md:overflow-hidden max-md:rounded-lg max-md:border max-md:border-rule max-md:bg-card max-md:shadow-lg"
            ]
            [ menuButton "M10 3v9M6 8l4 4 4-4M4 14v3h12v-3" "Import…" [ Events.onClick Import ]
            , menuButton "M10 12V3M6 7l4-4 4 4M4 14v3h12v-3" "Export" [ Events.onClick Export, Attr.disabled (model.file == Nothing) ]
            ]
        ]


icon : String -> Html msg
icon path =
    Svg.svg [ SvgAttr.viewBox "0 0 20 20", SvgAttr.width "20", SvgAttr.height "20", SvgAttr.class "shrink-0", Attr.attribute "aria-hidden" "true" ]
        [ Svg.path [ SvgAttr.d path, SvgAttr.fill "none", SvgAttr.stroke "currentColor", SvgAttr.strokeWidth "1.75", SvgAttr.strokeLinecap "round", SvgAttr.strokeLinejoin "round" ] [] ]


menuButton : String -> String -> List (Html.Attribute Msg) -> Html Msg
menuButton iconPath label attributes =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "flex min-h-11 cursor-pointer items-center gap-2 px-4 font-medium disabled:cursor-default disabled:opacity-50 md:rounded-lg md:border md:border-rule md:bg-card"
            :: attributes
        )
        [ icon iconPath, Html.text label ]


headerMenuId : String
headerMenuId =
    "header-menu"


importErrorAlert : Maybe String -> Html Msg
importErrorAlert importError =
    case importError of
        Just error ->
            Html.p [ Attr.class "mt-2 font-sans text-[15px] text-unknown", Attr.attribute "role" "alert" ] [ Html.text error ]

        Nothing ->
            Html.text ""


unopenedSessionAlert : Maybe UnopenedSession -> Html Msg
unopenedSessionAlert unopenedSession =
    case unopenedSession of
        Just unopened ->
            unopenedSessionNotice unopened

        Nothing ->
            Html.text ""


unopenedSessionNotice : UnopenedSession -> Html Msg
unopenedSessionNotice unopened =
    Html.div [ Attr.class "mt-2 max-w-prose font-sans text-[15px]", Attr.attribute "role" "alert" ]
        [ Html.p [ Attr.class "text-unknown" ]
            [ Html.text
                (case unopened.problem of
                    Session.SavedByNewerVersion ->
                        "The tree this tab had open was kept by a newer version of Ancestry. Reload the page to get it, or download the tree to keep it."

                    Session.Damaged ->
                        "The tree this tab had open could not be opened. Download it to keep it."
                )
            ]
        , Html.p [ Attr.class "mt-1 text-ink-soft" ] [ Html.text "The next tree you open or start replaces it." ]
        , Html.div [ Attr.class "mt-2 flex gap-2" ]
            [ fileButton [ Events.onClick DownloadUnopenedSession ] "Download"
            , fileButton [ Events.onClick DismissUnopenedSession ] "Dismiss"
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
viewTree { tree, media, photoProblem, history, layout, focus, selected, editing, draft, linkForm, camera, settledZoom, moving, sheetPull } =
    Html.main_ [ Attr.class "flex min-h-0 flex-1 flex-wrap" ]
        [ Html.div [ Attr.class "relative flex max-h-full min-h-0 min-w-0 flex-[999_1_560px]" ]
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
                    , media = media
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
                    [ placeholderCard AddPerson "Add the first person" ]

              else
                Html.text ""
            , viewToolbar { coveredOnPhone = selected /= Nothing } history camera.zoom
            , focus
                |> Maybe.andThen (\{ on, lineage } -> Tree.person on tree |> Maybe.map (viewFocus lineage))
                |> Maybe.withDefault (Html.text "")
            ]
        , selected
            |> Maybe.andThen (\id -> Tree.person id tree)
            |> Maybe.map
                (if editing then
                    viewEditor tree media photoProblem draft linkForm

                 else
                    viewPanel tree media focus
                )
            |> Maybe.map (panel editing sheetPull)
            |> Maybe.withDefault (Html.text "")
        ]


viewToolbar : { coveredOnPhone : Bool } -> History -> Float -> Html Msg
viewToolbar { coveredOnPhone } history zoom =
    Html.div
        [ Attr.id "chart-toolbar"
        , Attr.classList
            [ ( "absolute bottom-4 left-4 flex items-center divide-x divide-rule rounded-lg border border-rule bg-card font-sans text-[15px] shadow-sm print:hidden", True )
            , ( "max-md:hidden", coveredOnPhone )
            ]
        ]
        [ iconButton [ Events.onClick AddPerson, Attr.attribute "aria-label" "Add person" ] [ icon "M10 4v12M4 10h12" ]
        , Html.div [ Attr.class "flex", Attr.attribute "role" "group", Attr.attribute "aria-label" "Edit" ]
            [ iconButton [ Events.onClick Undo, Attr.disabled (List.isEmpty history.past), Attr.attribute "aria-label" "Undo", Attr.attribute "aria-keyshortcuts" "Control+Z Meta+Z" ]
                [ icon "M8 4 4 8l4 4M4 8h8a4 4 0 0 1 0 8H9" ]
            , iconButton [ Events.onClick Redo, Attr.disabled (List.isEmpty history.future), Attr.attribute "aria-label" "Redo", Attr.attribute "aria-keyshortcuts" "Control+Shift+Z Meta+Shift+Z Control+Y" ]
                [ icon "M12 4l4 4-4 4M16 8H8a4 4 0 0 0 0 8h3" ]
            ]
        , Html.div [ Attr.class "flex items-center", Attr.attribute "role" "group", Attr.attribute "aria-label" "Zoom" ]
            [ iconButton [ Events.onClick (ZoomBy (1 / 1.5)), Attr.disabled (zoom <= Camera.minZoom), Attr.attribute "aria-label" "Zoom out" ] [ Html.text "−" ]
            , Html.output [ Attr.class "w-14 text-center tabular-nums", Attr.attribute "aria-live" "polite" ]
                [ Html.text (String.fromInt (round (zoom * 100)) ++ "%") ]
            , iconButton [ Events.onClick (ZoomBy 1.5), Attr.disabled (zoom >= Camera.maxZoom), Attr.attribute "aria-label" "Zoom in" ] [ Html.text "+" ]
            , iconButton [ Events.onClick Fit, Attr.class "border-l border-rule px-3 font-medium" ] [ Html.text "Fit" ]
            ]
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


iconButton : List (Html.Attribute Msg) -> List (Html Msg) -> Html Msg
iconButton attributes content =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "flex min-h-11 min-w-11 cursor-pointer items-center justify-center text-lg disabled:cursor-default disabled:opacity-40"
            :: attributes
        )
        content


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


viewPanel : Tree -> Media -> Maybe Focus -> Person -> List (Html Msg)
viewPanel tree media focus p =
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
                , Attr.attribute "aria-pressed" (boolAttribute pressed)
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
                [ Html.img [ Attr.class "photo photo--large", Attr.src (Media.resolve media url), Attr.alt "" ] [] ]

            Nothing ->
                []
         )
            ++ [ Html.div [ Attr.class "text-ink-soft" ]
                    [ Html.h2 [ Attr.class "mb-1 font-serif text-[28px]/tight font-bold text-ink" ] [ Html.text (fullName p) ]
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
    , checkboxRow "Feature on the chart" p.featured (SetFeatured p.id)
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


{-| Beside the chart on a wide screen; on a phone, a sheet over the chart,
filling the screen while editing to leave room above the keyboard.
-}
panel : Bool -> Maybe SheetPull -> List (Html Msg) -> Html Msg
panel editing pull content =
    let
        held : Bool
        held =
            Maybe.map .held pull |> Maybe.withDefault False
    in
    Html.aside
        [ Attr.classList
            [ ( "sheet fixed inset-x-0 bottom-0 z-10 flex flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] shadow-[0_-4px_24px_rgb(0_0_0/0.15)] md:static md:z-auto md:max-h-full md:max-w-[420px] md:flex-[1_1_340px] md:rounded-none md:border-t-0 md:border-l md:shadow-none print:hidden", True )
            , ( "max-md:max-h-[80dvh]", not editing )
            , ( "max-md:top-0 max-md:rounded-none max-md:border-t-0", editing )
            , ( "transition-transform", not held )
            ]
        , Attr.style "transform"
            (if held then
                "translateY(" ++ String.fromFloat (sheetPulledBy pull) ++ "px)"

             else
                ""
            )
        , Attr.attribute "aria-label" "Selected person"
        ]
        [ sheetHandle
        , Html.div [ Attr.class "flex min-h-0 flex-1 flex-col gap-3.5 overflow-y-auto overscroll-contain px-7 pb-7 md:pt-7" ] content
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


{-| Each field changes the tree when it is left, so that one field is one
step to undo.
-}
viewEditor : Tree -> Media -> Maybe String -> Maybe Draft -> LinkForm -> Person -> List (Html Msg)
viewEditor tree media photoProblem draft linkForm p =
    let
        field : Detail -> Html Msg
        field detail =
            let
                attributes : List (Html.Attribute Msg)
                attributes =
                    draftable draft (fieldId detail) (PersonDetail.shown detail p)
                        ++ [ Attr.id (fieldId detail)
                           , inputClass
                           , Attr.class "py-2"
                           , Events.on "change" (Decode.map (SetDetail p.id detail) Events.targetValue)
                           ]

                input : Html Msg
                input =
                    case detail of
                        Story ->
                            Html.textarea (Attr.rows 4 :: attributes) []

                        _ ->
                            -- Not type=number: browsers report a half-typed number as empty, which would forget the year.
                            Html.input (Attr.type_ "text" :: numericKeyboardIf (List.member detail [ Born, DeathYear, Sources ]) ++ attributes) []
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
    , twoColumns [ field Given, field Surname, field BirthSurname, field Born ]
    , field BirthPlace
    , checkboxRow "Living" living (SetLiving p.id)
    , if living then
        Html.text ""

      else
        twoColumns [ field DeathYear, field DeathPlace ]
    , twoColumns [ field Occupation, field Sources ]
    , viewPhotoEditor media photoProblem p
    , field Story
    , Html.h3 [ sectionHeadingClass ] [ Html.text "Family" ]
    , case birthFamily of
        Just family ->
            relativeRow
                { label = "Parents"
                , people = peopleIn tree family.partners
                , remove = Unlink family.id p.id
                , removeLabel = "Remove " ++ fullName p ++ " from their parents"
                }

        Nothing ->
            Html.text ""
    , Html.div [ Attr.class "flex flex-col gap-3" ] (List.map (viewFamily tree draft p) families)
    , Html.div [ Attr.class "flex flex-wrap items-center gap-2", Attr.attribute "role" "group", Attr.attribute "aria-label" "Add a relative" ]
        (Html.span [ Attr.class "text-ink-soft" ] [ Html.text "Add" ]
            :: fileButton [ Events.onClick (AddRelative p.id Parent), Attr.disabled (not canAddParent) ] "Parent"
            :: addRelativeButtons p (parentOfOnlyThem tree p)
            ++ fileButton [ Events.onClick (AddRelative p.id Spouse) ] "Spouse"
            :: fileButton [ Events.onClick (AddRelative p.id Sibling), Attr.disabled (birthFamily == Nothing) ] "Sibling"
            :: addRelativeButtons p (halfSiblingRelatives tree p ++ childWithNobodyElseKnown tree p)
        )

    -- Lazy: sorting everyone for the list is slow in a big tree, and typing redraws.
    , Html.Lazy.lazy3 viewLinkForm tree linkForm p
    , Html.button
        [ Attr.type_ "button"
        , Attr.class "mt-2 min-h-11 cursor-pointer rounded-lg border border-unknown px-4 font-medium text-unknown"
        , Events.onClick (DeletePerson p.id)
        ]
        [ Html.text ("Delete " ++ fullName p) ]
    ]


viewPhotoEditor : Media -> Maybe String -> Person -> Html Msg
viewPhotoEditor media photoProblem p =
    Html.div [ Attr.class "flex flex-col gap-1 text-ink-soft", Attr.attribute "role" "group", Attr.attribute "aria-label" "Photo" ]
        [ Html.text "Photo"
        , Html.div [ Attr.class "flex flex-wrap items-center gap-3" ]
            (case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo", Attr.src (Media.resolve media url), Attr.alt ("Photo of " ++ fullName p) ] []
                    , fileButton [ Events.onClick (ChoosePhoto p.id) ] "Replace…"
                    , fileButton [ Events.onClick (RemovePhoto p.id) ] "Remove"
                    ]

                Nothing ->
                    [ fileButton [ Events.onClick (ChoosePhoto p.id) ] "Choose photo…" ]
            )
        , case photoProblem of
            Just problem ->
                Html.p [ Attr.class "text-unknown", Attr.attribute "role" "alert" ] [ Html.text problem ]

            Nothing ->
                Html.text ""
        ]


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


viewLinkForm : Tree -> LinkForm -> Person -> Html Msg
viewLinkForm tree linkForm p =
    let
        relatives : List ( String, String, Relative )
        relatives =
            ( "parent", "Parent", Parent )
                :: parentOfOnlyThem tree p
                ++ ( "spouse", "Spouse", Spouse )
                :: ( "sibling", "Sibling", Sibling )
                :: halfSiblingRelatives tree p
                ++ List.map
                    (\family ->
                        ( "child-" ++ family.id
                        , "Child" ++ withPartners (otherPartners tree p family)
                        , Child (Just family.id)
                        )
                    )
                    (Tree.familiesOf p.id tree)
                ++ childWithNobodyElseKnown tree p
    in
    Html.fieldset [ boxClass ]
        [ Html.legend [ Attr.class "px-1 text-ink-soft" ] [ Html.text "Link someone already in the tree" ]
        , Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "As their"
            , Html.select
                [ inputClass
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
        , viewLinkPerson tree linkForm p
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


{-| Follows the ARIA combobox pattern.
-}
viewLinkPerson : Tree -> LinkForm -> Person -> Html Msg
viewLinkPerson tree linkForm p =
    let
        suggestions : List Person
        suggestions =
            if linkForm.other == Nothing then
                Dict.values tree.people
                    |> List.filter (\other -> other.id /= p.id)
                    |> NameSearch.matching linkForm.typedName
                    |> List.take 8

            else
                []

        highlighted : Maybe Person
        highlighted =
            List.drop linkForm.highlightedSuggestion suggestions |> List.head

        suggestionId : Person -> String
        suggestionId other =
            "link-suggestion-" ++ other.id

        keys : String -> Maybe Msg
        keys key =
            case key of
                "ArrowDown" ->
                    Just (HighlightLinkSuggestion (min (List.length suggestions - 1) (linkForm.highlightedSuggestion + 1)))

                "ArrowUp" ->
                    Just (HighlightLinkSuggestion (max 0 (linkForm.highlightedSuggestion - 1)))

                "Enter" ->
                    Maybe.map (.id >> ChooseLinkPerson) highlighted

                _ ->
                    Nothing
    in
    Html.div [ Attr.class "flex flex-col gap-1" ]
        [ Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "Person"
            , Html.input
                [ inputClass
                , Attr.type_ "text"
                , Attr.placeholder "Type a name…"
                , Attr.autocomplete False
                , Attr.attribute "role" "combobox"
                , Attr.attribute "aria-autocomplete" "list"
                , Attr.attribute "aria-controls" "link-suggestions"
                , Attr.attribute "aria-expanded" (boolAttribute (not (List.isEmpty suggestions)))
                , Attr.attribute "aria-activedescendant" (highlighted |> Maybe.map suggestionId |> Maybe.withDefault "")
                , Attr.value linkForm.typedName
                , Events.onInput TypeLinkName
                , Events.preventDefaultOn "keydown"
                    (Decode.field "key" Decode.string
                        |> Decode.andThen
                            (\key ->
                                case keys key of
                                    Just msg ->
                                        Decode.succeed ( msg, True )

                                    Nothing ->
                                        Decode.fail "not a key the suggestions use"
                            )
                    )
                ]
                []
            ]
        , Html.ul
            [ Attr.id "link-suggestions"
            , Attr.attribute "role" "listbox"
            , Attr.attribute "aria-label" "People with that name"
            , Attr.class "flex flex-col overflow-hidden rounded-lg border border-rule bg-card empty:hidden"
            ]
            (List.indexedMap
                (\index other ->
                    Html.li
                        [ Attr.id (suggestionId other)
                        , Attr.attribute "role" "option"
                        , Attr.attribute "aria-selected" (boolAttribute (index == linkForm.highlightedSuggestion))
                        , Attr.class "flex min-h-11 cursor-pointer items-center px-3 text-ink aria-selected:bg-band"
                        , Events.onMouseEnter (HighlightLinkSuggestion index)
                        , Events.onClick (ChooseLinkPerson other.id)
                        ]
                        [ Html.text (fullName other ++ " (" ++ Chart.lifespan other ++ ")") ]
                )
                suggestions
            )
        , if linkForm.other == Nothing && not (String.isEmpty (String.trim linkForm.typedName)) && List.isEmpty suggestions then
            Html.p [ Attr.class "text-ink-soft", Attr.attribute "role" "status" ] [ Html.text "Nobody in the tree has that name." ]

          else
            Html.text ""
        ]


boolAttribute : Bool -> String
boolAttribute bool =
    if bool then
        "true"

    else
        "false"


{-| Siblings sharing their one known parent need not share the other.
-}
parentOfOnlyThem : Tree -> Person -> List ( String, String, Relative )
parentOfOnlyThem tree p =
    case Tree.birthFamily p.id tree |> Maybe.map (\family -> ( family.partners, family.children )) of
        Just ( [ _ ], _ :: _ :: _ ) ->
            [ ( "parent-of-only-them", "Parent of " ++ fullName p ++ " only", ParentOfOnlyThem ) ]

        _ ->
            []


{-| With one parent known, any sibling may be a half sibling already, so
half siblings are told apart only once both parents are known.
-}
halfSiblingRelatives : Tree -> Person -> List ( String, String, Relative )
halfSiblingRelatives tree p =
    case peopleIn tree (Tree.parentsOf p.id tree) of
        (_ :: _ :: _) as parents ->
            List.map (\parent -> ( "half-sibling-" ++ parent.id, "Half sibling through " ++ fullName parent, HalfSibling parent.id )) parents

        _ ->
            []


childWithNobodyElseKnown : Tree -> Person -> List ( String, String, Relative )
childWithNobodyElseKnown tree p =
    case Tree.familiesOf p.id tree of
        [] ->
            [ ( "child", "Child", Child Nothing ) ]

        families ->
            let
                headsAFamilyAlone : Bool
                headsAFamilyAlone =
                    List.any (\family -> family.partners == [ p.id ]) families
            in
            if headsAFamilyAlone then
                []

            else
                [ ( "child", "Child with someone unknown", Child Nothing ) ]


addRelativeButtons : Person -> List ( String, String, Relative ) -> List (Html Msg)
addRelativeButtons p =
    List.map (\( _, label, relative ) -> fileButton [ Events.onClick (AddRelative p.id relative) ] label)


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

        NotTheirParent ->
            "That is not one of their parents."

        TanglesTheLine ->
            "That would make someone their own ancestor, or marry them into their own line."


sectionHeadingClass : Html.Attribute msg
sectionHeadingClass =
    Attr.class "mt-2 text-xs font-semibold tracking-[0.14em] text-ink-soft uppercase"


viewFamily : Tree -> Maybe Draft -> Person -> Family -> Html Msg
viewFamily tree draft p family =
    let
        partners : List Person
        partners =
            otherPartners tree p family

        marriedField : List (Html Msg)
        marriedField =
            if List.isEmpty partners then
                []

            else
                [ Html.label [ Attr.class "flex items-center justify-between gap-3 text-ink-soft" ]
                    [ Html.text "Marriage year"
                    , Html.input
                        (draftable draft ("married-" ++ family.id) (Maybe.map String.fromInt family.married |> Maybe.withDefault "")
                            ++ numericKeyboardIf True
                            ++ [ Attr.type_ "text"
                               , inputClass
                               , Attr.class "w-28"
                               , Events.on "change" (Decode.map (SetMarried family.id) Events.targetValue)
                               ]
                        )
                        []
                    ]
                ]
    in
    Html.div [ boxClass ]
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
                (peopleIn tree family.children)
            ++ [ Html.div []
                    [ fileButton
                        [ Events.onClick (AddRelative p.id (Child (Just family.id))) ]
                        ("Add child" ++ withPartners partners)
                    ]
               ]
        )


peopleIn : Tree -> List PersonId -> List Person
peopleIn tree =
    List.filterMap (\id -> Tree.person id tree)


otherPartners : Tree -> Person -> Family -> List Person
otherPartners tree p family =
    peopleIn tree (List.filter ((/=) p.id) family.partners)


withPartners : List Person -> String
withPartners partners =
    if List.isEmpty partners then
        ""

    else
        " with " ++ String.join " and " (List.map fullName partners)


checkboxRow : String -> Bool -> (Bool -> Msg) -> Html Msg
checkboxRow label checked onCheck =
    Html.label [ Attr.class "flex min-h-11 cursor-pointer items-center gap-3 rounded-lg border border-rule bg-card px-3.5 font-medium" ]
        [ Html.input [ Attr.type_ "checkbox", Attr.class "size-5 accent-gold", Attr.checked checked, Events.onCheck onCheck ] []
        , Html.text label
        ]


twoColumns : List (Html Msg) -> Html Msg
twoColumns =
    Html.div [ Attr.class "grid grid-cols-2 gap-3" ]


numericKeyboardIf : Bool -> List (Html.Attribute msg)
numericKeyboardIf numeric =
    if numeric then
        [ Attr.attribute "inputmode" "numeric" ]

    else
        []


inputClass : Html.Attribute msg
inputClass =
    Attr.class "min-h-11 min-w-0 rounded-lg border border-rule bg-card px-3 text-ink"


boxClass : Html.Attribute msg
boxClass =
    Attr.class "flex flex-col gap-2 rounded-lg border border-rule p-3"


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
