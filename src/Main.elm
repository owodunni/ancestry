port module Main exposing (Dialog(..), Draft, Flags, Focus, LinkForm, Model, Msg(..), OpenFile, OpenMenu(..), Panel, Pointer, ResizedPhoto, UnopenedSession, exportName, init, main, selectedPerson, sessionOf, start, update, view)

import Branch exposing (Branch(..))
import Browser
import Browser.Dom as Dom
import Browser.Events
import Bytes exposing (Bytes)
import Camera exposing (Camera, Point)
import Chart
import Dict exposing (Dict)
import Document exposing (Document, LinkProblem(..), Relative(..))
import Drive
import File exposing (File)
import File.Download
import File.Select
import Format.Archive as Archive
import Format.Gedcom as Gedcom
import History exposing (History)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Json.Decode as Decode
import Json.Encode as Encode
import Knowledge
import Layout exposing (Layout)
import MarriageDetail
import Media exposing (Media)
import Menu
import NameSearch
import PersonDetail exposing (Detail(..))
import Process
import Random
import Room
import Session exposing (Session)
import Sheet
import Task
import Time
import Tree exposing (About, Death(..), Divorce(..), Family, FamilyId, Lineage(..), Marriage, Person, PersonId, Sex(..), Tree)
import TreeDetail
import Ui exposing (boolAttribute, icon, iconButton, problemAlert, textButton, viewMaybe)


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
    , openMenu : Maybe OpenMenu
    , openDialog : Maybe Dialog
    , sheetPull : Maybe Sheet.Pull
    , unopenedSession : Maybe UnopenedSession
    , seed : Random.Seed

    -- The link to the shared tree this tab is editing with others.
    , room : Maybe String
    , driveStatus : Drive.Status
    }


type Dialog
    = FileMenu
    | ImportFrom
    | ExportTo
    | ShareLink
    | ConfirmNewTree
    | ConfirmImport String ( Document, Media )


type OpenMenu
    = MainMenu
    | ImportSubmenu
    | ExportSubmenu


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as a `.gdz` file with its photos.
-}
type alias OpenFile =
    { name : String
    , document : Document
    , media : Media
    , history : History

    -- Cached: slow to compute for a big tree.
    , tree : Tree
    , treeWithPhotos : Tree
    , layout : Layout
    , generationCount : Int
    , focus : Maybe Focus
    , hiddenBranches : List Branch
    , branchToggles : List Branch.Toggle
    , openPanel : Maybe Panel
    , editing : Bool

    -- What is typed in a field until it is left, so that a redraw meanwhile keeps it.
    , draft : Maybe Draft
    , linkForm : LinkForm
    , photoProblem : Maybe String

    -- As last imported or exported, to tell whether there are changes to lose.
    , savedTree : Tree
    , unsaved : Bool
    , treeOnItsWayToDrive : Maybe Tree
    , camera : Camera
    , settledZoom : Float
    , cameraMoves : Int
    , moving : Bool
    , pressedPointers : Dict Int Point
    , dragDistance : Float
    , sheetRaised : Bool
    }


type Panel
    = PersonPanel PersonId
    | TreePanel


selectedPerson : OpenFile -> Maybe PersonId
selectedPerson file =
    case file.openPanel of
        Just (PersonPanel id) ->
            Just id

        Just TreePanel ->
            Nothing

        Nothing ->
            Nothing


{-| Stays stored, to download, until the next tree opened replaces it.
-}
type alias UnopenedSession =
    { text : String
    , problem : Session.Unreadable
    }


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
    , openMenu = Nothing
    , openDialog = Nothing
    , sheetPull = Nothing
    , unopenedSession = Nothing
    , seed = Random.initialSeed 0
    , room = Nothing
    , driveStatus = Drive.NotSetUp
    }


type alias Flags =
    { randomSeed : Int
    , storedSession : Maybe String
    , room : Maybe String
    , driveAvailable : Bool
    }


start : Flags -> ( Model, Cmd Msg )
start flags =
    let
        seeded : Model
        seeded =
            { init
                | seed = Random.initialSeed flags.randomSeed
                , room = flags.room
                , driveStatus =
                    if flags.driveAvailable then
                        Drive.Idle

                    else
                        Drive.NotSetUp
            }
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
                            openFile session.name ( session.document, Media.empty ) |> markSaved session.savedTree
                    in
                    ( { seeded | file = Just file }
                    , Cmd.batch [ zoomToFit, warnBeforeLeaving file.unsaved, loadMedia (Media.pathsIn file.tree) ]
                    )

                Err problem ->
                    ( { seeded | unopenedSession = Just { text = text, problem = problem } }, Cmd.none )


sessionOf : Model -> Maybe Session
sessionOf =
    .file >> Maybe.map (\file -> { name = file.name, document = file.document, savedTree = file.savedTree })



-- UPDATE


type Msg
    = ShowMenu OpenMenu String
    | CloseMenu
    | NewTree
    | OpenDialog Dialog
    | CloseDialog
    | ImportFromDevice
    | ImportFromDrive
    | FileFromDrive File
    | DriveStopped Drive.Status
    | DismissDriveStatus
    | Imported File
    | OpenImported String ( Document, Media )
    | Read String String
    | ReadArchive String Bytes
    | ExportToDevice
    | ExportToDrive
    | SignedInToDrive
    | SendToDrive String Bytes
    | ExportedToDrive Drive.SavedFile
    | DownloadArchive String Bytes
    | DownloadUnopenedSession
    | DismissUnopenedSession
    | Select PersonId
    | SetFeatured PersonId Bool
    | Edit Bool
    | SheetMsg Sheet.Msg
    | TypeInto String String
    | SetPersonDetail PersonId Detail String
    | SetLiving PersonId Bool
    | ChoosePhoto PersonId
    | PhotoChosen PersonId File
    | ResizePhoto PersonId String
    | PhotoResized ResizedPhoto
    | RemovePhoto PersonId
    | MediaLoaded Decode.Value
    | SetSex PersonId (Maybe Sex)
    | SetMarriageDetail FamilyId MarriageDetail.Detail String
    | SetDivorced FamilyId Bool
    | ToggleTreePanel
    | ShowTreePanel
    | RenameTree String
    | SetTreeDetail TreeDetail.Detail String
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
    | CopyLink String
    | StopSharing
    | JoinedRoom String
    | ReceivedFromRoom String
    | FocusOn PersonId Lineage
    | ShowWholeTree
    | ToggleBranch Branch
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


type alias ResizedPhoto =
    { person : PersonId, photo : Maybe { path : Media.Path, dataUrl : Media.DataUrl } }


port resizePhoto : { person : PersonId, dataUrl : String } -> Cmd msg


port photoResized : (ResizedPhoto -> msg) -> Sub msg


{-| So that reloading the page still shows them.
-}
port storeMedia : Encode.Value -> Cmd msg


port loadMedia : List String -> Cmd msg


port mediaLoaded : (Decode.Value -> msg) -> Sub msg


port shareTree : () -> Cmd msg


port copyToClipboard : String -> Cmd msg


port stopSharing : () -> Cmd msg


{-| All at once, because Elm runs a batch of commands in no set order and a
photo must not arrive before the tree that shows it.
-}
port sendToRoom : List String -> Cmd msg


port joinedRoom : (String -> msg) -> Sub msg


port receivedFromRoom : (String -> msg) -> Sub msg


port showDialog : Bool -> Cmd msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( next, cmd ) =
            updateModel msg model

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
        , if next.openDialog /= model.openDialog then
            showDialog (next.openDialog /= Nothing)

          else
            Cmd.none
        , if model.openMenu /= Nothing && next.openMenu == Nothing then
            focusOn fileMenuButtonId

          else
            Cmd.none
        , if hasUnsavedChanges next /= hasUnsavedChanges model then
            warnBeforeLeaving (hasUnsavedChanges next)

          else
            Cmd.none
        , case ( sessionChanged, sessionOf next ) of
            ( True, Just session ) ->
                storeSession (Session.encode session)

            _ ->
                Cmd.none
        , case ( next.room, next.file, msg ) of
            -- What came from the room is there already.
            ( _, _, ReceivedFromRoom _ ) ->
                Cmd.none

            ( Just _, Just file, _ ) ->
                let
                    before : { document : Maybe Document, media : Media }
                    before =
                        { document = Maybe.map .document model.file
                        , media = Maybe.map .media model.file |> Maybe.withDefault Media.empty
                        }
                in
                (if before.document /= Just file.document then
                    [ Room.Copy file.document ]

                 else
                    []
                )
                    ++ Room.photos (Dict.diff file.media before.media)
                    |> sendAllToRoom

            _ ->
                Cmd.none
        ]
    )


updateModel : Msg -> Model -> ( Model, Cmd Msg )
updateModel msg model =
    case msg of
        ShowMenu menu focusedItem ->
            ( { model | openMenu = Just menu }
            , Cmd.batch
                [ focusOn focusedItem
                , if menu /= MainMenu && model.openMenu /= Just menu then
                    Drive.loadDriveScripts ()

                  else
                    Cmd.none
                ]
            )

        CloseMenu ->
            ( { model | openMenu = Nothing }, Cmd.none )

        NewTree ->
            if hasUnsavedChanges model then
                updateModel (OpenDialog ConfirmNewTree) model

            else
                updateModel StartNewTree model

        OpenDialog dialog ->
            ( { model | openMenu = Nothing, openDialog = Just dialog, sheetPull = Nothing }
            , case dialog of
                ImportFrom ->
                    Drive.loadDriveScripts ()

                ExportTo ->
                    Drive.loadDriveScripts ()

                ShareLink ->
                    if model.room == Nothing then
                        shareTree ()

                    else
                        Cmd.none

                _ ->
                    Cmd.none
            )

        CloseDialog ->
            ( closeMenuAndDialog model, Cmd.none )

        ImportFromDevice ->
            ( closeMenuAndDialog model, File.Select.file [ ".ged", ".gdz", ".gedzip" ] Imported )

        ImportFromDrive ->
            ( closeMenuAndDialog { model | driveStatus = Drive.Opening }, Drive.openFromDrive () )

        FileFromDrive file ->
            updateModel (Imported file) { model | driveStatus = Drive.Idle }

        DriveStopped status ->
            ( mapFile (\file -> { file | treeOnItsWayToDrive = Nothing }) { model | driveStatus = status }, Cmd.none )

        DismissDriveStatus ->
            ( { model | driveStatus = Drive.Idle }, Cmd.none )

        Imported file ->
            ( model
            , if Archive.isArchive (File.name file) then
                Task.perform (ReadArchive (File.name file)) (File.toBytes file)

              else
                Task.perform (Read (File.name file)) (Task.map Gedcom.textOfFile (File.toBytes file))
            )

        OpenImported name imported ->
            openImported name imported model

        ReadArchive name bytes ->
            opened name (Archive.decode bytes) model

        Read name text ->
            Gedcom.parse text
                |> Result.map (\tree -> ( Document.fromTree tree, Media.empty ))
                |> (\read -> opened name read model)

        ExportToDevice ->
            ( mapFile (\file -> markSaved file.tree file) (closeMenuAndDialog model)
            , model.file
                |> Maybe.map (export DownloadArchive)
                |> Maybe.withDefault Cmd.none
            )

        DownloadArchive name bytes ->
            ( model, File.Download.bytes name Archive.contentType bytes )

        ExportToDrive ->
            ( closeMenuAndDialog { model | driveStatus = Drive.Saving }, Drive.signInToDrive () )

        SignedInToDrive ->
            ( mapFile (\file -> { file | treeOnItsWayToDrive = Just file.tree }) model
            , model.file
                |> Maybe.map (export SendToDrive)
                |> Maybe.withDefault Cmd.none
            )

        SendToDrive name bytes ->
            ( model, Drive.export name bytes )

        ExportedToDrive saved ->
            ( mapFile
                (\file ->
                    file.treeOnItsWayToDrive
                        |> Maybe.map (\tree -> markSaved tree { file | treeOnItsWayToDrive = Nothing })
                        |> Maybe.withDefault file
                )
                { model | driveStatus = Drive.Saved saved }
            , Cmd.none
            )

        DownloadUnopenedSession ->
            ( model
            , model.unopenedSession
                |> Maybe.map (.text >> File.Download.string "unopened-tree.json" "application/json")
                |> Maybe.withDefault Cmd.none
            )

        DismissUnopenedSession ->
            ( { model | unopenedSession = Nothing }, Cmd.none )

        Select id ->
            let
                selected : Model
                selected =
                    mapFile
                        (\file ->
                            if file.dragDistance > Ui.maxClickWobble then
                                file

                            else if selectedPerson file == Just id then
                                closePanel file

                            else
                                file
                                    |> reveal id
                                    |> showPanel (Just (PersonPanel id)) (file.editing && selectedPerson file /= Nothing)
                        )
                        model
            in
            ( selected, zoomToFitIfFocusChanged model selected )

        SetFeatured id featured ->
            ( editPerson id (\p -> { p | featured = featured }) model
            , relayoutAfterRepaint
            )

        Edit editing ->
            ( mapFile (\file -> { file | editing = editing, draft = Nothing, sheetRaised = True }) model
            , case ( editing, model.file |> Maybe.andThen .openPanel ) of
                ( True, Just TreePanel ) ->
                    focusField treeNameLabel

                ( True, _ ) ->
                    focusField (PersonDetail.field Given).label

                ( False, _ ) ->
                    Cmd.none
            )

        SheetMsg sheetMsg ->
            let
                ( direction, pull ) =
                    Sheet.update (heightOfTopSheet model) sheetMsg model.sheetPull

                pulled : Model
                pulled =
                    { model | sheetPull = pull }
            in
            ( case direction of
                Just Sheet.Up ->
                    mapFile (\file -> { file | sheetRaised = True }) pulled

                Just Sheet.Down ->
                    lowerTopSheet pulled

                Nothing ->
                    pulled
            , if sheetMsg == Sheet.LetGo then
                afterTheClickEndingADrag (SheetMsg Sheet.ForgetPull)

              else
                Cmd.none
            )

        TypeInto field text ->
            ( mapFile (\file -> { file | draft = Just (Draft field text) }) model, Cmd.none )

        SetPersonDetail id detail typed ->
            ( editPerson id ((PersonDetail.field detail).set typed) model |> forgetDraft
            , relayoutAfterRepaint
            )

        SetLiving id living ->
            ( editPerson id (PersonDetail.setLiving living) model, relayoutAfterRepaint )

        ChoosePhoto id ->
            ( model, File.Select.file [ "image/*" ] (PhotoChosen id) )

        PhotoChosen id photo ->
            ( model, Task.perform (ResizePhoto id) (File.toUrl photo) )

        ResizePhoto id dataUrl ->
            ( model, resizePhoto { person = id, dataUrl = dataUrl } )

        PhotoResized { person, photo } ->
            case photo of
                Just { path, dataUrl } ->
                    model
                        |> mapFile (\file -> { file | photoProblem = Nothing })
                        |> editPerson person (\p -> { p | photoUrl = Just path })
                        |> addPhoto path dataUrl

                Nothing ->
                    ( mapFile (\file -> { file | photoProblem = Just "That file is not a photo this browser can open." }) model, Cmd.none )

        RemovePhoto id ->
            ( editPerson id (\p -> { p | photoUrl = Nothing }) model, relayoutAfterRepaint )

        MediaLoaded files ->
            let
                loaded : Media
                loaded =
                    Decode.decodeValue (Decode.dict Decode.string) files |> Result.withDefault Media.empty
            in
            ( mapFile (\file -> withMedia (Dict.union loaded file.media) file) model, Cmd.none )

        SetSex id sex ->
            ( editPerson id (\p -> { p | sex = sex }) model, Cmd.none )

        SetMarriageDetail familyId detail typed ->
            ( editMarriage familyId ((MarriageDetail.field detail).set typed) model |> forgetDraft
            , relayoutAfterRepaint
            )

        SetDivorced familyId divorced ->
            ( editMarriage familyId (MarriageDetail.setDivorced divorced) model, Cmd.none )

        ToggleTreePanel ->
            ( mapFile
                (\file ->
                    if file.openPanel == Just TreePanel then
                        closePanel file

                    else
                        showPanel (Just TreePanel) False file
                )
                model
            , Cmd.none
            )

        ShowTreePanel ->
            ( mapFile (showPanel (Just TreePanel) False) { model | openMenu = Nothing }, Cmd.none )

        RenameTree typed ->
            ( editAndRecord (\tieBreaker -> Document.rename tieBreaker typed) model |> forgetDraft
            , Cmd.none
            )

        SetTreeDetail detail typed ->
            ( editAndRecord (\tieBreaker -> Document.updateAbout tieBreaker ((TreeDetail.field detail).set typed)) model
                |> forgetDraft
            , Cmd.none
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
            ( added, Cmd.batch [ focusField (PersonDetail.field Given).label, zoomToFitIfFocusChanged model added ] )

        AddPerson ->
            ( addPerson model, Cmd.batch [ focusField (PersonDetail.field Given).label, zoomToFit ] )

        StartNewTree ->
            leaveRoom (addPerson { model | file = Just (openFile "family-tree.gdz" ( Document.empty "Our family", Media.empty )), importError = Nothing })
                |> Tuple.mapSecond (\leaving -> Cmd.batch [ leaving, focusField (PersonDetail.field Given).label, zoomToFit ])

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

        CopyLink link ->
            ( model, copyToClipboard link )

        StopSharing ->
            leaveRoom model

        JoinedRoom link ->
            ( { model | room = Just link }
            , Room.Greeting (Maybe.map .document model.file)
                :: (Maybe.map (.media >> Room.photos) model.file |> Maybe.withDefault [])
                |> sendAllToRoom
            )

        ReceivedFromRoom text ->
            case Room.decode text of
                Just (Room.Greeting theirs) ->
                    let
                        ( reconciled, showChanges ) =
                            theirs |> Maybe.map (\document -> reconcileWith document model) |> Maybe.withDefault ( model, Cmd.none )
                    in
                    ( reconciled
                    , Cmd.batch
                        [ model.file
                            |> Maybe.map (\file -> sendAllToRoom (Room.Copy file.document :: Room.photos file.media))
                            |> Maybe.withDefault Cmd.none
                        , showChanges
                        ]
                    )

                Just (Room.Photo path dataUrl) ->
                    addPhoto path dataUrl model

                Just (Room.Copy theirs) ->
                    reconcileWith theirs model

                Nothing ->
                    ( model, Cmd.none )

        FocusOn id lineage ->
            refocus (Just (Focus id lineage)) model

        ShowWholeTree ->
            refocus Nothing (mapFile (\file -> { file | hiddenBranches = [] }) model)

        ToggleBranch branch ->
            ( mapFile
                (\file ->
                    if file.dragDistance > Ui.maxClickWobble then
                        file

                    else
                        toggleBranch branch file
                )
                model
            , Cmd.none
            )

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
                        , afterTheClickEndingADrag ForgetDrag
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


opened : String -> Result String ( Document, Media ) -> Model -> ( Model, Cmd Msg )
opened name read model =
    case read of
        Ok imported ->
            if hasUnsavedChanges model then
                updateModel (OpenDialog (ConfirmImport name imported)) { model | importError = Nothing }

            else
                openImported name imported model

        Err error ->
            ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )


openImported : String -> ( Document, Media ) -> Model -> ( Model, Cmd Msg )
openImported name ( document, media ) model =
    leaveRoom { model | file = Just (openFile name ( document, media )), importError = Nothing }
        |> Tuple.mapSecond (\leaving -> Cmd.batch [ leaving, zoomToFit, storeMedia (encodeMedia media) ])


markSaved : Tree -> OpenFile -> OpenFile
markSaved tree file =
    { file | savedTree = tree, unsaved = file.tree /= tree }


hasUnsavedChanges : Model -> Bool
hasUnsavedChanges =
    .file >> Maybe.map .unsaved >> Maybe.withDefault False


addPhoto : Media.Path -> Media.DataUrl -> Model -> ( Model, Cmd Msg )
addPhoto path dataUrl model =
    ( mapFile (\file -> withMedia (Media.add path dataUrl file.media) file) model
    , Cmd.batch [ storeMedia (Encode.object [ ( path, Encode.string dataUrl ) ]), relayoutAfterRepaint ]
    )


withMedia : Media -> OpenFile -> OpenFile
withMedia media file =
    { file | media = media, treeWithPhotos = Media.withPhotos media file.tree }


openFile : String -> ( Document, Media ) -> OpenFile
openFile name ( document, media ) =
    let
        tree : Tree
        tree =
            Document.toTree document

        layout : Layout
        layout =
            layoutOf tree tree
    in
    { name = name
    , document = document
    , media = media
    , history = History.empty
    , tree = tree
    , treeWithPhotos = Media.withPhotos media tree
    , layout = layout
    , generationCount = Layout.generationCount tree
    , focus = Nothing
    , hiddenBranches = []
    , branchToggles = Branch.toggles { whole = tree, hidden = [], layout = layout }
    , openPanel = Nothing
    , editing = False
    , draft = Nothing
    , linkForm = emptyLinkForm
    , photoProblem = Nothing
    , savedTree = tree
    , unsaved = False
    , treeOnItsWayToDrive = Nothing
    , camera = Camera.initial
    , settledZoom = Camera.initial.zoom
    , cameraMoves = 0
    , moving = False
    , pressedPointers = Dict.empty
    , dragDistance = 0
    , sheetRaised = False
    }


addPerson : Model -> Model
addPerson model =
    let
        ( ids, seed ) =
            Random.step Document.randomIds model.seed
    in
    { model | seed = seed }
        |> editAndRecord (\tieBreaker -> Document.addPerson tieBreaker ids.person)
        |> mapFile (selectForEditing ids.person)


selectForEditing : PersonId -> OpenFile -> OpenFile
selectForEditing id file =
    if Dict.member id file.tree.people then
        relayout (reveal id (showPanel (Just (PersonPanel id)) True file))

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
afterTheClickEndingADrag : Msg -> Cmd Msg
afterTheClickEndingADrag msg =
    Process.sleep 0 |> Task.perform (\_ -> msg)


forgetDraft : Model -> Model
forgetDraft =
    mapFile (\file -> { file | draft = Nothing })


mapLinkForm : (LinkForm -> LinkForm) -> Model -> Model
mapLinkForm change =
    mapFile (\file -> { file | linkForm = change file.linkForm })


closeMenuAndDialog : Model -> Model
closeMenuAndDialog model =
    { model | openMenu = Nothing, openDialog = Nothing, sheetPull = Nothing }


heightOfTopSheet : Model -> Sheet.Height
heightOfTopSheet model =
    if model.openDialog == Nothing then
        model.file |> Maybe.map panelHeight |> Maybe.withDefault Sheet.Raised

    else
        Sheet.Raised


{-| On a phone someone's panel first shows only their name, leaving the chart
in view. Beside the chart on a wide screen it is always whole.
-}
panelHeight : OpenFile -> Sheet.Height
panelHeight file =
    if file.editing then
        Sheet.FillingTheScreen

    else if selectedPerson file /= Nothing && not file.sheetRaised then
        Sheet.Peeking

    else
        Sheet.Raised


lowerTopSheet : Model -> Model
lowerTopSheet model =
    if model.openDialog == Nothing then
        mapFile lowerPanel model

    else
        closeMenuAndDialog model


lowerPanel : OpenFile -> OpenFile
lowerPanel file =
    if selectedPerson file == Nothing || panelHeight file == Sheet.Peeking then
        closePanel file

    else
        { file | sheetRaised = False, editing = False, draft = Nothing }


closePanel : OpenFile -> OpenFile
closePanel file =
    showPanel Nothing False { file | sheetRaised = False }


showPanel : Maybe Panel -> Bool -> OpenFile -> OpenFile
showPanel shown editing file =
    { file | openPanel = shown, editing = editing, draft = Nothing, linkForm = emptyLinkForm, photoProblem = Nothing }


relayout : OpenFile -> OpenFile
relayout file =
    let
        focused : Tree
        focused =
            focusedTree file

        layout : Layout
        layout =
            layoutOf file.tree (Branch.hideAll file.hiddenBranches focused)
    in
    { file
        | layout = layout
        , generationCount = Layout.generationCount file.tree
        , branchToggles = Branch.toggles { whole = focused, hidden = file.hiddenBranches, layout = layout }
    }


focusedTree : OpenFile -> Tree
focusedTree { focus, tree } =
    case focus of
        Just { on, lineage } ->
            Tree.focus lineage on tree

        Nothing ->
            tree


{-| Keeps the card the toggle belongs to where it is on the screen.
-}
toggleBranch : Branch -> OpenFile -> OpenFile
toggleBranch branch file =
    let
        toggled : OpenFile
        toggled =
            relayout
                { file
                    | hiddenBranches =
                        if List.member branch file.hiddenBranches then
                            List.filter ((/=) branch) file.hiddenBranches

                        else
                            file.hiddenBranches ++ [ branch ]
                }

        partners : List PersonId
        partners =
            case branch of
                AncestorsOf id ->
                    [ id ]

                DescendantsOf familyId ->
                    file.tree.families |> List.filter (\family -> family.id == familyId) |> List.concatMap .partners

        cardMoved : Maybe ( Float, Float )
        cardMoved =
            partners
                |> List.filterMap
                    (\id ->
                        Maybe.map2 (\before after -> ( after.x - before.x, after.y - before.y ))
                            (Dict.get id file.layout.boxes)
                            (Dict.get id toggled.layout.boxes)
                    )
                |> List.head

        ( dx, dy ) =
            Maybe.withDefault ( 0, 0 ) cardMoved

        selectedIsHidden : Bool
        selectedIsHidden =
            Maybe.map (\id -> Dict.member id file.layout.boxes && not (Dict.member id toggled.layout.boxes)) (selectedPerson file)
                |> Maybe.withDefault False
    in
    { toggled | camera = Camera.panBy (-dx * file.camera.zoom) (-dy * file.camera.zoom) file.camera }
        |> (if selectedIsHidden then
                closePanel

            else
                identity
           )


reveal : PersonId -> OpenFile -> OpenFile
reveal id file =
    let
        focusShowingThem : Maybe Focus
        focusShowingThem =
            if Dict.member id (focusedTree file).people then
                file.focus

            else
                Nothing

        stillHidden : List Branch
        stillHidden =
            Branch.withoutThoseHiding id (focusedTree { file | focus = focusShowingThem }) file.hiddenBranches
    in
    if focusShowingThem == file.focus && stillHidden == file.hiddenBranches then
        file

    else
        relayout { file | focus = focusShowingThem, hiddenBranches = stillHidden }


zoomToFitIfFocusChanged : Model -> Model -> Cmd Msg
zoomToFitIfFocusChanged before after =
    if Maybe.map .focus before.file == Maybe.map .focus after.file then
        Cmd.none

    else
        zoomToFit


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
whether or not the people they mention are hidden.
-}
layoutOf : Tree -> Tree -> Layout
layoutOf wholeTree =
    Layout.layout (Chart.sizeOf wholeTree)


refocus : Maybe Focus -> Model -> ( Model, Cmd Msg )
refocus focus model =
    ( mapFile (\file -> relayout { file | focus = focus }) model, zoomToFit )


export : (String -> Bytes -> Msg) -> OpenFile -> Cmd Msg
export send file =
    Task.map2 (\zone now -> Archive.encode ( zone, now ) file.media file.document) Time.here Time.now
        |> Task.perform (send (exportName file.name))


{-| "trad.ged" is exported as "trad.gdz".
-}
exportName : String -> String
exportName name =
    (case List.reverse (String.indexes "." name) of
        lastDot :: _ ->
            String.left lastDot name

        [] ->
            name
    )
        ++ Archive.extension


encodeMedia : Media -> Encode.Value
encodeMedia =
    Encode.dict identity Encode.string


focusField : String -> Cmd Msg
focusField label =
    focusOn (fieldId label)


focusOn : String -> Cmd Msg
focusOn id =
    Dom.focus id |> Task.attempt (\_ -> NoOp)


fieldId : String -> String
fieldId label =
    "detail-" ++ String.replace " " "-" (String.toLower label)


editPerson : PersonId -> (Person -> Person) -> Model -> Model
editPerson id change =
    editAndRecord (\tieBreaker -> Document.updatePerson tieBreaker id change)


editMarriage : FamilyId -> (Marriage -> Marriage) -> Model -> Model
editMarriage familyId change =
    editAndRecord (\tieBreaker -> Document.updateFamily tieBreaker familyId (\partnership -> { partnership | marriage = change partnership.marriage }))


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
                    withDocument document { file | history = history, draft = Nothing }

                Nothing ->
                    file
        )
        { model | seed = seed }


withDocument : Document -> OpenFile -> OpenFile
withDocument document file =
    let
        tree : Tree
        tree =
            Document.toTree document
    in
    forgetWhoIsGone { file | document = document, tree = tree, treeWithPhotos = Media.withPhotos file.media tree, unsaved = tree /= file.savedTree }


{-| Their changes join ours without being undoable here: undo only reverts
what was done in this tab.
-}
reconcileWith : Document -> Model -> ( Model, Cmd Msg )
reconcileWith theirs model =
    case model.file of
        Just file ->
            ( { model | file = Just (withDocument (Document.reconcile file.document theirs) file) }, relayoutAfterRepaint )

        Nothing ->
            ( { model | file = Just (openFile ((Document.toTree theirs).name ++ Archive.extension) ( theirs, Media.empty )) }, zoomToFit )


sendAllToRoom : List Room.Message -> Cmd msg
sendAllToRoom messages =
    if List.isEmpty messages then
        Cmd.none

    else
        sendToRoom (List.map Room.encode messages)


{-| Another tree opened in this tab is not the shared one, so it is not sent
to the others.
-}
leaveRoom : Model -> ( Model, Cmd Msg )
leaveRoom model =
    ( closeMenuAndDialog { model | room = Nothing }
    , if model.room == Nothing then
        Cmd.none

      else
        stopSharing ()
    )


forgetWhoIsGone : OpenFile -> OpenFile
forgetWhoIsGone file =
    let
        stillThere : PersonId -> Bool
        stillThere id =
            Dict.member id file.tree.people

        openPanel : Maybe Panel
        openPanel =
            keepIf
                (\shown ->
                    case shown of
                        PersonPanel id ->
                            stillThere id

                        TreePanel ->
                            True
                )
                file.openPanel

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
        | openPanel = openPanel
        , editing = file.editing && openPanel /= Nothing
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
    Sub.batch
        [ joinedRoom JoinedRoom
        , receivedFromRoom ReceivedFromRoom
        , Drive.subscriptions { picked = FileFromDrive, signedIn = SignedInToDrive, exported = ExportedToDrive, stopped = DriveStopped }
        , if model.file == Nothing then
            Sub.none

          else
            Sub.batch [ Browser.Events.onKeyDown undoShortcut, photoResized PhotoResized, mediaLoaded MediaLoaded ]
        ]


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
                viewTree
                    (if model.openDialog == Nothing then
                        model.sheetPull

                     else
                        Nothing
                    )
                    file

            Nothing ->
                Html.main_ [ Attr.class "flex flex-1 items-center justify-center" ]
                    [ if model.room == Nothing then
                        placeholderCard StartNewTree "Start a new tree"

                      else
                        Html.p [ Attr.class "text-lg text-ink-soft italic", Attr.attribute "role" "status" ]
                            [ Html.text "Waiting for the shared tree from someone who has it open…" ]
                    ]
        , Drive.viewNotice { dismiss = DismissDriveStatus } model.driveStatus
        , Sheet.dialog { pull = model.sheetPull, onSheet = SheetMsg, onClose = CloseDialog }
            (Maybe.map (dialogContents model) model.openDialog)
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


{-| One row, to leave the screen to the tree.
-}
viewHeader : Model -> Html Msg
viewHeader model =
    Html.header
        [ Attr.classList [ ( "z-20", model.openMenu /= Nothing ) ]
        , Attr.class "relative flex items-center gap-x-3 border-b border-rule px-4 py-2"
        ]
        [ viewFileMenu model
        , Html.div [ Attr.class "mr-auto min-w-0 flex-1" ]
            [ Html.div [ Attr.class "md:flex md:items-baseline md:gap-4" ]
                [ Html.h1 [ Attr.class "truncate text-xl/tight font-semibold md:text-2xl/tight" ]
                    [ model.file |> Maybe.map viewTitle |> Maybe.withDefault (Html.text "Ancestry") ]
                , viewMaybe (\file -> Html.p [ Attr.class "truncate text-xs text-ink-soft italic md:text-base" ] [ Html.text (generationsSurnamesAndSpan file) ]) model.file
                ]
            , viewMaybe (\error -> Html.div [ Attr.class "mt-2 font-sans text-[15px]" ] [ problemAlert error ]) model.importError
            , viewMaybe unopenedSessionNotice model.unopenedSession
            ]
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "flex min-h-11 items-center gap-2 rounded-lg bg-gold px-4 font-sans text-[15px] font-medium text-paper max-md:hidden print:hidden"
            , Events.onClick (OpenDialog ShareLink)
            , Attr.disabled (nothingToShare model)
            ]
            [ icon shareIcon, Html.text "Share" ]
        , iconButton
            [ Attr.class "rounded-lg border border-rule bg-card md:hidden print:hidden"
            , Attr.attribute "aria-label" "Menu"
            , Attr.attribute "aria-haspopup" "dialog"
            , Events.onClick (OpenDialog FileMenu)
            ]
            [ icon "M3 5h14M3 10h14M3 15h14" ]
        ]


nothingToShare : Model -> Bool
nothingToShare model =
    model.file == Nothing && model.room == Nothing


newIcon : String
newIcon =
    "M10 2.5a7.5 7.5 0 1 0 0 15 7.5 7.5 0 0 0 0-15M10 7v6M7 10h6"


importIcon : String
importIcon =
    "M10 3v9M6 8l4 4 4-4M4 14v3h12v-3"


exportIcon : String
exportIcon =
    "M10 12V3M6 7l4-4 4 4M4 14v3h12v-3"


shareIcon : String
shareIcon =
    "M7 10h6M8 6.5H6a3.5 3.5 0 0 0 0 7h2M12 6.5h2a3.5 3.5 0 0 1 0 7h-2"


viewFileMenu : Model -> Html Msg
viewFileMenu model =
    let
        noTree : Bool
        noTree =
            model.file == Nothing

        item : String -> String -> Bool -> Menu.Does OpenMenu Msg -> Menu.Item OpenMenu Msg
        item iconPath label disabled does =
            { iconPath = iconPath, label = label, note = Nothing, disabled = disabled, does = does }
    in
    Menu.view { label = "File", buttonId = fileMenuButtonId, main = MainMenu, open = model.openMenu, show = ShowMenu, close = CloseMenu }
        [ item newIcon "New tree…" False (Menu.Choose NewTree)
        , item importIcon "Import from" False (Menu.Expand ImportSubmenu (List.map placeItem (importPlaces model)))
        , item exportIcon "Export to" noTree (Menu.Expand ExportSubmenu (List.map placeItem (exportPlaces model)))
        , item "M10 2.5a7.5 7.5 0 1 0 0 15 7.5 7.5 0 0 0 0-15M10 9v5M10 6.2v.1" "About this tree" noTree (Menu.Choose ShowTreePanel)
        ]


placeItem : Place -> Menu.Item OpenMenu Msg
placeItem { iconPath, name, note, action, disabled } =
    { iconPath = iconPath
    , label = name
    , note =
        if disabled then
            Just note

        else
            Nothing
    , disabled = disabled
    , does = Menu.Choose action
    }


fileMenuButtonId : String
fileMenuButtonId =
    "file-menu-button"


viewTitle : OpenFile -> Html Msg
viewTitle file =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "block max-w-full truncate text-left decoration-rule underline-offset-4 hover:underline"
        , Attr.title "About this tree"
        , Attr.attribute "aria-expanded" (boolAttribute (file.openPanel == Just TreePanel))
        , Events.onClick ToggleTreePanel
        ]
        [ Html.text file.tree.name ]


dialogContents : Model -> Dialog -> { title : String, contents : List (Html Msg) }
dialogContents model dialog =
    case dialog of
        FileMenu ->
            { title = "File", contents = fileMenu model }

        ImportFrom ->
            { title = "Import from", contents = viewPlaces (importPlaces model) }

        ExportTo ->
            { title = "Export to", contents = viewPlaces (exportPlaces model) }

        ConfirmNewTree ->
            { title = "Start a new tree?", contents = confirmLosingChanges "Start a new tree" StartNewTree }

        ConfirmImport name imported ->
            { title = "Open " ++ name ++ "?", contents = confirmLosingChanges "Open it" (OpenImported name imported) }

        ShareLink ->
            { title = "Share", contents = shareLink model.room }


fileMenu : Model -> List (Html Msg)
fileMenu model =
    let
        tile : String -> String -> Msg -> Bool -> Html Msg
        tile iconPath label action disabled =
            Html.button
                [ Attr.type_ "button"
                , Attr.class "flex min-h-20 flex-col items-center justify-center gap-2 rounded-xl border border-rule bg-card font-medium"
                , Events.onClick action
                , Attr.disabled disabled
                ]
                [ Html.span [ Attr.class "text-gold" ] [ icon iconPath ], Html.text label ]
    in
    [ Html.div [ Attr.class "grid grid-cols-4 gap-2" ]
        [ tile newIcon "New…" NewTree False
        , tile importIcon "Import…" (OpenDialog ImportFrom) False
        , tile exportIcon "Export…" (OpenDialog ExportTo) (model.file == Nothing)
        , tile shareIcon "Share" (OpenDialog ShareLink) (nothingToShare model)
        ]
    ]


type alias Place =
    { iconPath : String, name : String, note : String, action : Msg, disabled : Bool }


importPlaces : Model -> List Place
importPlaces model =
    [ onThisDevice ImportFromDevice "A .ged or .gdz file"
    , onGoogleDrive model ImportFromDrive "A .ged or .gdz file in your Drive"
    ]


exportPlaces : Model -> List Place
exportPlaces model =
    [ onThisDevice ExportToDevice "Download a .gdz file"
    , onGoogleDrive model ExportToDrive "A new .gdz file in your Drive"
    ]


onThisDevice : Msg -> String -> Place
onThisDevice action note =
    { iconPath = "M3 4h14v9H3zM7 17h6M10 13v4", name = "This device", note = note, action = action, disabled = False }


onGoogleDrive : Model -> Msg -> String -> Place
onGoogleDrive { driveStatus } action note =
    { iconPath = "M7.5 3h5l5 9-2.5 4.5H5L2.5 12zM7.5 3l5 9M12.5 3L5 16.5M2.5 12h15"
    , name = "Google Drive"
    , note =
        if driveStatus == Drive.NotSetUp then
            "Not set up on this site"

        else
            note
    , action = action
    , disabled = not (Drive.isReady driveStatus)
    }


viewPlaces : List Place -> List (Html Msg)
viewPlaces places =
    [ Html.div [ Attr.class "divide-y divide-rule overflow-hidden rounded-xl border border-rule bg-card" ]
        (List.indexedMap
            (\index { iconPath, name, note, action, disabled } ->
                Html.button
                    [ Attr.type_ "button"
                    , Attr.class "flex min-h-16 w-full items-center gap-4 px-4 py-3 text-left hover:bg-band disabled:hover:bg-transparent"
                    , Attr.autofocus (index == 0)
                    , Events.onClick action
                    , Attr.disabled disabled
                    ]
                    [ Html.span [ Attr.class "text-gold" ] [ icon iconPath ]
                    , Html.span []
                        [ Html.span [ Attr.class "block font-medium" ] [ Html.text name ]
                        , Html.span [ Attr.class "block text-sm text-ink-soft" ] [ Html.text note ]
                        ]
                    ]
            )
            places
        )
    ]


confirmLosingChanges : String -> Msg -> List (Html Msg)
confirmLosingChanges label confirmed =
    [ Html.p [] [ Html.text "Changes to the open tree that you have not exported will be lost." ]
    , Html.div [ Attr.class "mt-4 flex justify-end gap-2" ]
        [ textButton [ Attr.autofocus True, Events.onClick CloseDialog ] "Cancel"
        , textButton [ Events.onClick confirmed ] label
        ]
    ]


shareLink : Maybe String -> List (Html Msg)
shareLink room =
    case room of
        Just link ->
            [ Html.p [] [ Html.text "Anyone with this link can see and change this tree with you, while it is open here." ]
            , Html.input [ Attr.readonly True, Attr.value link, Attr.attribute "aria-label" "Link to this tree", Attr.class "mt-2 w-full rounded border border-rule bg-paper px-2 py-1 text-ink-soft" ] []
            , Html.div [ Attr.class "mt-3 flex gap-2" ]
                [ textButton [ Events.onClick (CopyLink link) ] "Copy link"
                , textButton [ Events.onClick StopSharing ] "Stop sharing"
                ]
            ]

        Nothing ->
            [ Html.p [ Attr.attribute "role" "status" ] [ Html.text "Making a link…" ] ]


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
            [ textButton [ Events.onClick DownloadUnopenedSession ] "Download"
            , textButton [ Events.onClick DismissUnopenedSession ] "Dismiss"
            ]
        ]


{-| The first file dropped on the page; a drop with no file is ignored.
-}
droppedFile : Decode.Decoder File
droppedFile =
    Decode.at [ "dataTransfer", "files" ] (Decode.index 0 File.decoder)


viewTree : Maybe Sheet.Pull -> OpenFile -> Html Msg
viewTree sheetPull ({ treeWithPhotos, photoProblem, history, layout, focus, editing, draft, linkForm, camera, settledZoom, moving } as file) =
    let
        selected : Maybe PersonId
        selected =
            selectedPerson file

        panel : { label : String, title : String, lowerLabel : String } -> List (Html Msg) -> Html Msg
        panel { label, title, lowerLabel } =
            Sheet.panel { label = label, title = title, lowerLabel = lowerLabel, height = panelHeight file, pull = sheetPull, onSheet = SheetMsg }
    in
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
                    { tree = treeWithPhotos
                    , layout = layout
                    , selected = selected
                    , onSelect = Select
                    , branchToggles = file.branchToggles
                    , onToggleBranch = ToggleBranch
                    , camera = camera
                    , settledZoom = settledZoom
                    , moving = moving
                    }
                ]
            , if Dict.isEmpty treeWithPhotos.people then
                Html.div [ Attr.class "absolute inset-0 flex items-center justify-center" ]
                    [ placeholderCard AddPerson "Add the first person" ]

              else
                Html.text ""
            , viewToolbar (Maybe.map (\_ -> panelHeight file) file.openPanel) history camera.zoom
            , case List.filterMap identity [ Maybe.andThen (whoseLineage treeWithPhotos) focus, howManyHidden file ] of
                [] ->
                    Html.text ""

                partsShown ->
                    viewPartShown (String.join " · " partsShown)
            ]
        , case file.openPanel of
            Just TreePanel ->
                panel { label = "About this tree", title = file.tree.name, lowerLabel = "Close" }
                    (if editing then
                        viewTreeEditor draft treeWithPhotos

                     else
                        viewTreePanel file
                    )

            Just (PersonPanel id) ->
                Tree.person id treeWithPhotos
                    |> Maybe.map
                        (\p ->
                            panel { label = "Selected person", title = fullName p, lowerLabel = "Hide details" }
                                (if editing then
                                    viewPersonEditor treeWithPhotos photoProblem draft linkForm p

                                 else
                                    viewPersonPanel treeWithPhotos focus p
                                )
                        )
                    |> Maybe.withDefault (Html.text "")

            Nothing ->
                Html.text ""
        ]


viewToolbar : Maybe Sheet.Height -> History -> Float -> Html Msg
viewToolbar panelOnPhone history zoom =
    Html.div
        [ Attr.id "chart-toolbar"
        , Attr.classList
            [ ( "absolute left-4 flex items-center divide-x divide-rule rounded-lg border border-rule bg-card font-sans text-[15px] shadow-sm print:hidden", True )
            , ( "bottom-4", panelOnPhone /= Just Sheet.Peeking )
            , ( "bottom-4 max-md:bottom-24", panelOnPhone == Just Sheet.Peeking )
            , ( "max-md:hidden", List.member panelOnPhone [ Just Sheet.Raised, Just Sheet.FillingTheScreen ] )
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


whoseLineage : Tree -> Focus -> Maybe String
whoseLineage tree { on, lineage } =
    Tree.person on tree
        |> Maybe.map
            (\p ->
                fullName p
                    ++ "’s "
                    ++ (case lineage of
                            Ancestors ->
                                "ancestors"

                            Descendants ->
                                "descendants"

                            Both ->
                                "ancestors and descendants"
                       )
            )


howManyHidden : OpenFile -> Maybe String
howManyHidden file =
    if List.isEmpty file.hiddenBranches then
        Nothing

    else
        case Dict.size (Dict.diff (focusedTree file).people file.layout.boxes) of
            0 ->
                Nothing

            count ->
                Just (String.fromInt count ++ " hidden")


viewPartShown : String -> Html Msg
viewPartShown shown =
    Html.div [ Attr.class "absolute top-4 left-4 flex items-center gap-3 rounded-lg border border-rule bg-card py-1 pr-1 pl-3.5 font-sans text-[15px] shadow-sm print:hidden" ]
        [ Html.p [] [ Html.text shown ]
        , textButton [ Events.onClick ShowWholeTree ] "Show whole tree"
        ]


generationsSurnamesAndSpan : OpenFile -> String
generationsSurnamesAndSpan { tree, generationCount } =
    if Dict.isEmpty tree.people then
        ""

    else
        let
            earliest : String
            earliest =
                Dict.values tree.people |> List.filterMap Tree.birthYear |> List.minimum |> Maybe.map String.fromInt |> Maybe.withDefault "?"

            surnames : Int
            surnames =
                List.length (Tree.surnames tree)
        in
        String.fromInt generationCount ++ " generations · " ++ String.fromInt surnames ++ " surnames · " ++ earliest ++ " – today"


viewPersonPanel : Tree -> Maybe Focus -> Person -> List (Html Msg)
viewPersonPanel tree focus p =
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
                    [ ( "min-h-11 flex-1 font-medium not-first:border-l not-first:border-rule", True )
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
                [ Html.img [ Attr.class "photo photo--large", Attr.src url, Attr.alt "" ] [] ]

            Nothing ->
                []
         )
            ++ [ Html.div [ Attr.class "text-ink-soft" ]
                    [ Html.h2 [ Attr.class "mb-1 font-serif text-[28px]/tight font-bold text-ink max-md:hidden" ] [ Html.text (fullName p) ]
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
    , textButton [ Events.onClick (Edit True) ] "Edit details"
    , factList (Knowledge.factsExceptPhotoAndStory tree p ++ Knowledge.factsNotCountedAsKnowledge tree p)
    , textSection "Story" p.story
    , textSection "Source notes" p.sourceNotes
    , unreadGedcomSection
        (p.unreadGedcom :: List.map .unreadGedcom (Tree.familiesOf p.id tree))
    ]


factList : List Knowledge.Fact -> Html msg
factList facts =
    Html.dl [ Attr.class "grid grid-cols-[auto_1fr] [&>dt]:pr-4" ]
        (List.concatMap
            (\fact ->
                [ Html.dt [ Attr.class "border-b border-rule py-1.5 text-ink-soft" ] [ Html.text fact.label ]
                , Html.dd
                    [ Attr.classList
                        [ ( "min-w-0 border-b border-rule py-1.5 text-right font-medium wrap-anywhere whitespace-pre-line", True )
                        , ( "text-unknown", not fact.known )
                        ]
                    ]
                    [ Html.text fact.value ]
                ]
            )
            facts
        )


textSection : String -> Maybe String -> Html msg
textSection heading =
    viewMaybe
        (\words ->
            Html.div []
                [ Html.h3 [ sectionHeadingClass ] [ Html.text heading ]
                , Html.p [ Attr.class "mt-1 font-serif text-lg/snug whitespace-pre-line" ] [ Html.text words ]
                ]
        )


unreadGedcomSection : List (Maybe String) -> Html msg
unreadGedcomSection records =
    case List.filterMap identity records of
        [] ->
            Html.text ""

        known ->
            Html.details []
                [ Html.summary [ Attr.class "min-h-11 cursor-pointer content-center text-ink-soft" ] [ Html.text "Also in the imported file" ]
                , Html.p [ Attr.class "font-mono text-xs/relaxed whitespace-pre-line wrap-anywhere" ] [ Html.text (String.join "\n" known) ]
                ]


viewTreePanel : OpenFile -> List (Html Msg)
viewTreePanel { name, tree } =
    let
        editable : TreeDetail.Detail -> List Knowledge.Fact
        editable detail =
            Knowledge.whenKnown (TreeDetail.field detail).label (Tree.trimmedUnlessBlank ((TreeDetail.field detail).shown about))

        about : About
        about =
            tree.about
    in
    [ Html.h2 [ Attr.class "font-serif text-[28px]/tight font-bold max-md:hidden" ] [ Html.text tree.name ]
    , textButton [ Events.onClick (Edit True) ] "Edit details"
    , textSection (TreeDetail.field TreeDetail.Description).label about.description
    , factList
        (List.concat
            [ Knowledge.whenKnown "People" (Just (String.fromInt (Dict.size tree.people)))
            , Knowledge.whenKnown "Families" (Just (String.fromInt (List.length tree.families)))
            , List.concatMap editable [ TreeDetail.Author, TreeDetail.Address, TreeDetail.Phone, TreeDetail.Email ]
            , Knowledge.whenKnown "File" (Just name)
            , Knowledge.whenKnown "Made with" about.madeWith
            , Knowledge.whenKnown "Exported on" about.exportedOn
            , Knowledge.whenKnown "Original file" about.originalFile
            ]
        )
    , unreadGedcomSection [ about.unreadGedcom ]
    ]


treeNameLabel : String
treeNameLabel =
    "Name of the tree"


viewTreeEditor : Maybe Draft -> Tree -> List (Html Msg)
viewTreeEditor draft tree =
    let
        field : TreeDetail.Detail -> Html Msg
        field detail =
            editorField draft
                { label = (TreeDetail.field detail).label
                , stored = (TreeDetail.field detail).shown tree.about
                , onLeave = SetTreeDetail detail
                , kind =
                    if List.member detail [ TreeDetail.Description, TreeDetail.Address ] then
                        Paragraph

                    else
                        OneLine
                }
    in
    [ editorHeading tree.name
    , editorField draft { label = treeNameLabel, stored = tree.name, onLeave = RenameTree, kind = OneLine }
    , field TreeDetail.Description
    , field TreeDetail.Author
    , field TreeDetail.Address
    , twoColumns [ field TreeDetail.Phone, field TreeDetail.Email ]
    ]


editorHeading : String -> Html Msg
editorHeading title =
    Html.div [ Attr.class "flex items-start justify-between gap-4" ]
        [ Html.h2 [ Attr.class "min-w-0 font-serif text-[28px]/tight font-bold wrap-anywhere" ] [ Html.text title ]
        , textButton [ Events.onClick (Edit False) ] "Done"
        ]


type FieldKind
    = OneLine
    | Number
    | Paragraph


editorField : Maybe Draft -> { label : String, stored : String, onLeave : String -> Msg, kind : FieldKind } -> Html Msg
editorField draft { label, stored, onLeave, kind } =
    let
        attributes : List (Html.Attribute Msg)
        attributes =
            Attr.class "py-2" :: fieldAttributes draft { id = fieldId label, stored = stored, onLeave = onLeave }
    in
    labelled label
        (case kind of
            Paragraph ->
                Html.textarea (Attr.rows 4 :: attributes) []

            Number ->
                -- Not type=number: browsers report a half-typed number as empty, which would forget it.
                Html.input (Attr.type_ "text" :: Attr.attribute "inputmode" "numeric" :: attributes) []

            OneLine ->
                Html.input (Attr.type_ "text" :: attributes) []
        )


labelled : String -> Html Msg -> Html Msg
labelled label control =
    Html.label [ Attr.class "flex min-w-0 flex-col gap-1 text-ink-soft" ] [ Html.text label, control ]


{-| Each field changes the tree when it is left, so that one field is one
step to undo.
-}
fieldAttributes : Maybe Draft -> { id : String, stored : String, onLeave : String -> Msg } -> List (Html.Attribute Msg)
fieldAttributes draft { id, stored, onLeave } =
    let
        shown : String
        shown =
            keepIf (.field >> (==) id) draft |> Maybe.map .text |> Maybe.withDefault stored
    in
    [ Attr.id id
    , inputClass
    , Attr.value shown
    , Events.onInput (TypeInto id)
    , Events.on "change" (Decode.map onLeave Events.targetValue)
    ]


fullName : Person -> String
fullName p =
    case String.trim (p.given ++ " " ++ p.surname) of
        "" ->
            "Unnamed"

        name ->
            name


viewPersonEditor : Tree -> Maybe String -> Maybe Draft -> LinkForm -> Person -> List (Html Msg)
viewPersonEditor tree photoProblem draft linkForm p =
    let
        field : Detail -> Html Msg
        field detail =
            editorField draft
                { label = (PersonDetail.field detail).label
                , stored = (PersonDetail.field detail).shown p
                , onLeave = SetPersonDetail p.id detail
                , kind =
                    case detail of
                        Story ->
                            Paragraph

                        SourceNotes ->
                            Paragraph

                        Sources ->
                            Number

                        _ ->
                            OneLine
                }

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
    [ editorHeading (fullName p)
    , twoColumns
        [ field Given
        , field Surname
        , field CallName
        , field BirthSurname
        , viewSexField p
        , field BirthDate
        ]
    , field BirthPlace
    , twoColumns [ field ChristeningDate, field ChristeningPlace ]
    , checkboxRow "Living" living (SetLiving p.id)
    , if living then
        Html.text ""

      else
        twoColumns [ field DeathDate, field DeathPlace, field BurialDate, field BurialPlace ]
    , twoColumns [ field Occupation, field Sources ]
    , viewPhotoEditor photoProblem p
    , field Story
    , field SourceNotes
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
            :: textButton [ Events.onClick (AddRelative p.id Parent), Attr.disabled (not canAddParent) ] "Parent"
            :: addRelativeButtons p (parentOfOnlyThem tree p)
            ++ textButton [ Events.onClick (AddRelative p.id Spouse) ] "Spouse"
            :: textButton [ Events.onClick (AddRelative p.id Sibling), Attr.disabled (birthFamily == Nothing) ] "Sibling"
            :: addRelativeButtons p (halfSiblingRelatives tree p ++ childWithNobodyElseKnown tree p)
        )

    -- Lazy: sorting everyone for the list is slow in a big tree, and typing redraws.
    , Html.Lazy.lazy3 viewLinkForm tree linkForm p
    , Html.button
        [ Attr.type_ "button"
        , Attr.class "mt-2 min-h-11 rounded-lg border border-unknown px-4 font-medium text-unknown"
        , Events.onClick (DeletePerson p.id)
        ]
        [ Html.text ("Delete " ++ fullName p) ]
    ]


viewPhotoEditor : Maybe String -> Person -> Html Msg
viewPhotoEditor photoProblem p =
    Html.div [ Attr.class "flex flex-col gap-1 text-ink-soft", Attr.attribute "role" "group", Attr.attribute "aria-label" "Photo" ]
        [ Html.text "Photo"
        , Html.div [ Attr.class "flex flex-wrap items-center gap-3" ]
            (case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo", Attr.src url, Attr.alt ("Photo of " ++ fullName p) ] []
                    , textButton [ Events.onClick (ChoosePhoto p.id) ] "Replace…"
                    , textButton [ Events.onClick (RemovePhoto p.id) ] "Remove"
                    ]

                Nothing ->
                    [ textButton [ Events.onClick (ChoosePhoto p.id) ] "Choose photo…" ]
            )
        , viewMaybe problemAlert photoProblem
        ]


viewSexField : Person -> Html Msg
viewSexField p =
    let
        options : List ( String, Maybe Sex )
        options =
            ( "Unknown", Nothing ) :: List.map (\sex -> ( PersonDetail.sexLabel sex, Just sex )) [ Female, Male, OtherSex ]
    in
    labelled "Sex"
        (Html.select
            [ inputClass
            , Events.on "change"
                (Decode.map (\chosen -> SetSex p.id (Dict.fromList options |> Dict.get chosen |> Maybe.andThen identity)) Events.targetValue)
            ]
            (List.map (\( label, sex ) -> Html.option [ Attr.value label, Attr.selected (sex == p.sex) ] [ Html.text label ]) options)
        )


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
            [ textButton
                (case linkForm.other of
                    Just other ->
                        [ Events.onClick (Link p.id linkForm.relative other) ]

                    Nothing ->
                        [ Attr.disabled True ]
                )
                "Link"
            ]
        , viewMaybe (linkProblemText >> problemAlert) linkForm.problem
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
    List.map (\( _, label, relative ) -> textButton [ Events.onClick (AddRelative p.id relative) ] label)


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

        field : MarriageDetail.Detail -> Html Msg
        field detail =
            Html.label [ Attr.class "flex items-center justify-between gap-3 text-ink-soft" ]
                [ Html.text (MarriageDetail.field detail).label
                , Html.input
                    (Attr.type_ "text"
                        :: Attr.class "w-44"
                        :: fieldAttributes draft
                            { id = fieldId (MarriageDetail.field detail).label ++ "-" ++ family.id
                            , stored = (MarriageDetail.field detail).shown family.marriage
                            , onLeave = SetMarriageDetail family.id detail
                            }
                    )
                    []
                ]

        marriageFields : List (Html Msg)
        marriageFields =
            if List.isEmpty partners then
                []

            else
                [ field MarriageDetail.MarriageDate
                , field MarriageDetail.MarriagePlace
                , field MarriageDetail.MarriageNote
                , checkboxRow "Divorced" (family.marriage.divorce /= NotDivorced) (SetDivorced family.id)
                ]
                    ++ (if family.marriage.divorce == NotDivorced then
                            []

                        else
                            [ field MarriageDetail.DivorceDate ]
                       )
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
            ++ marriageFields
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
                    [ textButton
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
                        , Attr.class "min-h-11 text-left font-medium underline decoration-rule underline-offset-4"
                        , Events.onClick (Select relative.id)
                        ]
                        [ Html.text (fullName relative) ]
                )
                people
            )
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "min-h-11 min-w-11 rounded-lg text-ink-soft"
            , Attr.attribute "aria-label" removeLabel
            , Attr.title removeLabel
            , Events.onClick remove
            ]
            [ Html.text "✕" ]
        ]
