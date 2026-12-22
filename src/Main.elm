port module Main exposing (Dialog(..), Draft, DriveStatus(..), Flags, Focus, LinkForm, Model, Msg(..), OpenFile, OpenMenu(..), Panel, Pointer, ResizedPhoto, SheetPull, UnopenedSession, exportName, init, main, selectedPerson, sessionOf, start, update, view)

import Base64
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
import MarriageDetail
import Media exposing (Media)
import NameSearch
import PersonDetail exposing (Detail(..))
import Process
import Random
import Room
import Session exposing (Session)
import Svg
import Svg.Attributes as SvgAttr
import Task
import Time
import Tree exposing (About, Death(..), Divorce(..), Family, FamilyId, Lineage(..), Marriage, Person, PersonId, Sex(..), Tree)
import TreeDetail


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
    , sheetPull : Maybe SheetPull
    , unopenedSession : Maybe UnopenedSession
    , seed : Random.Seed

    -- The link to the shared tree this tab is editing with others.
    , room : Maybe String

    -- Whether this site was built with keys for Google Drive.
    , driveAvailable : Bool
    , driveStatus : DriveStatus
    }


type Dialog
    = FileMenu
    | ImportFrom
    | ExportTo
    | ShareLink
    | ConfirmNewTree
    | ConfirmImport String ( Document, Media )


{-| Which of the File menu's levels is open; a submenu has the main one open
beside it.
-}
type OpenMenu
    = MainMenu
    | ImportMenu
    | ExportMenu


type DriveStatus
    = DriveIdle
    | OpeningFromDrive
    | SavingToDrive
    | SavedToDrive { name : String, link : String }
    | DriveFailed String


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as an `.ancestry` file with its photos.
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
    , focus : Maybe Focus
    , openPanel : Maybe Panel
    , editing : Bool

    -- What is typed in a field until it is left, so that a redraw meanwhile keeps it.
    , draft : Maybe Draft
    , linkForm : LinkForm
    , photoProblem : Maybe String

    -- As last imported or exported, to tell whether there are changes to lose.
    , savedTree : Tree
    , unsaved : Bool

    -- On its way to Google Drive, and saved once it arrives.
    , sentToDrive : Maybe Tree
    , camera : Camera
    , settledZoom : Float
    , cameraMoves : Int
    , moving : Bool
    , pressedPointers : Dict Int Point
    , dragDistance : Float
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
    , openMenu = Nothing
    , openDialog = Nothing
    , sheetPull = Nothing
    , unopenedSession = Nothing
    , seed = Random.initialSeed 0
    , room = Nothing
    , driveAvailable = False
    , driveStatus = DriveIdle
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
            { init | seed = Random.initialSeed flags.randomSeed, room = flags.room, driveAvailable = flags.driveAvailable }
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
                            openFile session.name ( session.document, Media.empty )

                        unsaved : Bool
                        unsaved =
                            file.tree /= session.savedTree
                    in
                    ( { seeded | file = Just { file | savedTree = session.savedTree, unsaved = unsaved } }
                    , Cmd.batch [ zoomToFit, warnBeforeLeaving unsaved, loadMedia (Media.pathsIn file.tree) ]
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
    | ChooseFromMenu Msg
    | NewTree
    | OpenDialog Dialog
    | CloseDialog
    | ImportFromDevice
    | ImportFromDrive
    | FileFromDrive Decode.Value
    | DriveStopped (Maybe String)
    | DismissDriveStatus
    | Imported File
    | OpenImported String ( Document, Media )
    | Read String String
    | ReadArchive String Bytes
    | ExportToDevice
    | ExportToDrive
    | SignedInToDrive
    | SendToDrive String Bytes
    | ExportedToDrive { name : String, link : String }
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


{-| Loads Google's scripts, so that signing in can follow at once on a click.
-}
port prepareDrive : () -> Cmd msg


port openFromDrive : () -> Cmd msg


port signInToDrive : () -> Cmd msg


port exportToDrive : { name : String, dataUrl : String } -> Cmd msg


port fileFromDrive : (Decode.Value -> msg) -> Sub msg


port signedInToDrive : (() -> msg) -> Sub msg


port exportedToDrive : ({ name : String, link : String } -> msg) -> Sub msg


{-| With what went wrong, or nothing if the person changed their mind.
-}
port driveStopped : (Maybe String -> msg) -> Sub msg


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
                    prepareDrive ()

                  else
                    Cmd.none
                ]
            )

        CloseMenu ->
            ( { model | openMenu = Nothing }, focusOn fileMenuButtonId )

        ChooseFromMenu choice ->
            updateModel choice { model | openMenu = Nothing }

        NewTree ->
            if hasUnsavedChanges model then
                updateModel (OpenDialog ConfirmNewTree) model

            else
                updateModel StartNewTree model

        OpenDialog dialog ->
            ( { model | openDialog = Just dialog, sheetPull = Nothing }
            , case dialog of
                FileMenu ->
                    Cmd.none

                ImportFrom ->
                    prepareDrive ()

                ExportTo ->
                    prepareDrive ()

                ConfirmNewTree ->
                    Cmd.none

                ConfirmImport _ _ ->
                    Cmd.none

                ShareLink ->
                    if model.room == Nothing then
                        shareTree ()

                    else
                        Cmd.none
            )

        CloseDialog ->
            ( closeDialog model, Cmd.none )

        ImportFromDevice ->
            ( closeDialog model, File.Select.file [ ".ged", Archive.extension ] Imported )

        ImportFromDrive ->
            ( closeDialog { model | driveStatus = OpeningFromDrive }, openFromDrive () )

        FileFromDrive value ->
            case Decode.decodeValue File.decoder value of
                Ok file ->
                    updateModel (Imported file) { model | driveStatus = DriveIdle }

                Err _ ->
                    ( { model | driveStatus = DriveIdle }, Cmd.none )

        DriveStopped problem ->
            ( mapFile (\file -> { file | sentToDrive = Nothing })
                { model | driveStatus = Maybe.map DriveFailed problem |> Maybe.withDefault DriveIdle }
            , Cmd.none
            )

        DismissDriveStatus ->
            ( { model | driveStatus = DriveIdle }, Cmd.none )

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

        OpenImported name imported ->
            openImported name imported model

        ReadArchive name bytes ->
            opened name (Archive.decode bytes) model

        Read name text ->
            (if isGedcom name then
                Gedcom.parse text |> Result.map Document.fromTree

             else
                Json.decode text
            )
                |> Result.map (\document -> ( document, Media.empty ))
                |> (\read -> opened name read model)

        ExportToDevice ->
            ( mapFile (\file -> { file | savedTree = file.tree, unsaved = False }) (closeDialog model)
            , model.file
                |> Maybe.map (export DownloadArchive)
                |> Maybe.withDefault Cmd.none
            )

        DownloadArchive name bytes ->
            ( model, File.Download.bytes name "application/zip" bytes )

        ExportToDrive ->
            ( closeDialog { model | driveStatus = SavingToDrive }, signInToDrive () )

        SignedInToDrive ->
            ( mapFile (\file -> { file | sentToDrive = Just file.tree }) model
            , model.file
                |> Maybe.map (export SendToDrive)
                |> Maybe.withDefault Cmd.none
            )

        SendToDrive name bytes ->
            ( model
            , exportToDrive
                { name = name
                , dataUrl = "data:application/zip;base64," ++ Maybe.withDefault "" (Base64.fromBytes bytes)
                }
            )

        ExportedToDrive saved ->
            ( mapFile
                (\file ->
                    case file.sentToDrive of
                        Just tree ->
                            { file | savedTree = tree, unsaved = file.tree /= tree, sentToDrive = Nothing }

                        Nothing ->
                            file
                )
                { model | driveStatus = SavedToDrive saved }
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
            ( mapFile
                (\file ->
                    if file.dragDistance > maxClickWobble then
                        file

                    else if selectedPerson file == Just id then
                        closePanel file

                    else
                        showPanel (Just (PersonPanel id)) (file.editing && selectedPerson file /= Nothing) file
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
            , case ( editing, model.file |> Maybe.andThen .openPanel ) of
                ( True, Just TreePanel ) ->
                    focusField treeNameLabel

                ( True, _ ) ->
                    focusField (PersonDetail.label Given)

                ( False, _ ) ->
                    Cmd.none
            )

        GrabSheet y ->
            ( { model | sheetPull = Just { from = y, to = y, held = True } }, Cmd.none )

        PullSheet y ->
            ( { model
                | sheetPull =
                    Maybe.map
                        (\pull ->
                            if pull.held then
                                { pull | to = y }

                            else
                                pull
                        )
                        model.sheetPull
              }
            , Cmd.none
            )

        LetGoOfSheet ->
            ( if sheetPulledBy model.sheetPull >= pullToClose then
                closeTopSheet model

              else
                { model | sheetPull = Maybe.map (\pull -> { pull | held = False }) model.sheetPull }
            , Cmd.none
            )

        TapSheetHandle ->
            ( if sheetPulledBy model.sheetPull > maxClickWobble then
                { model | sheetPull = Nothing }

              else
                closeTopSheet model
            , Cmd.none
            )

        TypeInto field text ->
            ( mapFile (\file -> { file | draft = Just (Draft field text) }) model, Cmd.none )

        SetPersonDetail id detail typed ->
            ( editPerson id (PersonDetail.set detail typed) model |> forgetDraft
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
            ( editMarriage familyId (MarriageDetail.set detail typed) model |> forgetDraft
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
            ( mapFile (showPanel (Just TreePanel) False) model, Cmd.none )

        RenameTree typed ->
            ( editAndRecord (\tieBreaker -> Document.rename tieBreaker typed) model |> forgetDraft
            , Cmd.none
            )

        SetTreeDetail detail typed ->
            ( editAndRecord (\tieBreaker -> Document.updateAbout tieBreaker (TreeDetail.set detail typed)) model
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
            ( added, focusField (PersonDetail.label Given) )

        AddPerson ->
            ( addPerson model, Cmd.batch [ focusField (PersonDetail.label Given), zoomToFit ] )

        StartNewTree ->
            leaveRoom (addPerson { model | file = Just (openFile "family-tree.json" ( Document.empty "Our family", Media.empty )), importError = Nothing })
                |> Tuple.mapSecond (\leaving -> Cmd.batch [ leaving, focusField (PersonDetail.label Given), zoomToFit ])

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
                    ( Maybe.map (\document -> reconcileWith document model) theirs |> Maybe.withDefault model
                    , model.file
                        |> Maybe.map (\file -> sendAllToRoom (Room.Copy file.document :: Room.photos file.media))
                        |> Maybe.withDefault Cmd.none
                    )

                Just (Room.Photo path dataUrl) ->
                    addPhoto path dataUrl model

                Just (Room.Copy theirs) ->
                    ( reconcileWith theirs model
                    , if model.file == Nothing then
                        zoomToFit

                      else
                        relayoutAfterRepaint
                    )

                Nothing ->
                    ( model, Cmd.none )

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
    in
    { name = name
    , document = document
    , media = media
    , history = History.empty
    , tree = tree
    , treeWithPhotos = Media.withPhotos media tree
    , layout = layoutOf tree Nothing
    , focus = Nothing
    , openPanel = Nothing
    , editing = False
    , draft = Nothing
    , linkForm = emptyLinkForm
    , photoProblem = Nothing
    , savedTree = tree
    , unsaved = False
    , sentToDrive = Nothing
    , camera = Camera.initial
    , settledZoom = Camera.initial.zoom
    , cameraMoves = 0
    , moving = False
    , pressedPointers = Dict.empty
    , dragDistance = 0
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
        relayout (showPanel (Just (PersonPanel id)) True file)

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


forgetDraft : Model -> Model
forgetDraft =
    mapFile (\file -> { file | draft = Nothing })


mapLinkForm : (LinkForm -> LinkForm) -> Model -> Model
mapLinkForm change =
    mapFile (\file -> { file | linkForm = change file.linkForm })


closeDialog : Model -> Model
closeDialog model =
    { model | openDialog = Nothing, sheetPull = Nothing }


{-| A dialog opens over the panel of the tree or a person.
-}
closeTopSheet : Model -> Model
closeTopSheet model =
    if model.openDialog == Nothing then
        mapFile closePanel { model | sheetPull = Nothing }

    else
        closeDialog model


closePanel : OpenFile -> OpenFile
closePanel =
    showPanel Nothing False


showPanel : Maybe Panel -> Bool -> OpenFile -> OpenFile
showPanel shown editing file =
    { file | openPanel = shown, editing = editing, draft = Nothing, linkForm = emptyLinkForm }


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


export : (String -> Bytes -> Msg) -> OpenFile -> Cmd Msg
export send file =
    Task.map2 (\zone now -> Archive.encode ( zone, now ) file.media file.document) Time.here Time.now
        |> Task.perform (send (exportName file.name))


{-| "trad.ged" is exported as "trad.ancestry".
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
reconcileWith : Document -> Model -> Model
reconcileWith theirs model =
    case model.file of
        Just file ->
            { model | file = Just (withDocument (Document.reconcile file.document theirs) file) }

        Nothing ->
            { model | file = Just (openFile ((Document.toTree theirs).name ++ ".ancestry") ( theirs, Media.empty )) }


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
    ( closeDialog { model | room = Nothing }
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
        , fileFromDrive FileFromDrive
        , signedInToDrive (\() -> SignedInToDrive)
        , exportedToDrive ExportedToDrive
        , driveStopped DriveStopped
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
                viewTree model.sheetPull file

            Nothing ->
                Html.main_ [ Attr.class "flex flex-1 items-center justify-center" ]
                    [ if model.room == Nothing then
                        placeholderCard StartNewTree "Start a new tree"

                      else
                        Html.p [ Attr.class "text-lg text-ink-soft italic", Attr.attribute "role" "status" ]
                            [ Html.text "Waiting for the shared tree from someone who has it open…" ]
                    ]
        , driveNotice model.driveStatus
        , viewDialog model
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


{-| One row, to leave the screen to the tree. A wide screen has a File menu
that drops down; a phone has a menu button that opens a sheet.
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
                , model.file
                    |> Maybe.map (\file -> Html.p [ Attr.class "truncate text-xs text-ink-soft italic md:text-base" ] [ Html.text (generationsSurnamesAndSpan file) ])
                    |> Maybe.withDefault (Html.text "")
                ]
            , importErrorAlert model.importError
            , unopenedSessionAlert model.unopenedSession
            ]
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "flex min-h-11 cursor-pointer items-center gap-2 rounded-lg bg-gold px-4 font-sans text-[15px] font-medium text-paper disabled:cursor-default disabled:opacity-50 max-md:hidden print:hidden"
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


type alias MenuItem =
    { iconPath : String
    , label : String
    , note : Maybe String
    , disabled : Bool
    , does : MenuItemDoes
    }


type MenuItemDoes
    = Choose Msg
    | Expand OpenMenu (List MenuItem)


viewFileMenu : Model -> Html Msg
viewFileMenu model =
    let
        opens : OpenMenu -> List Place -> MenuItemDoes
        opens menu places =
            Expand menu (List.map placeItem places)
    in
    Html.nav [ Attr.attribute "aria-label" "File", Attr.class "font-sans text-[15px] max-md:hidden print:hidden" ]
        [ if model.openMenu == Nothing then
            Html.text ""

          else
            Html.div [ Attr.class "fixed inset-0", Attr.attribute "aria-hidden" "true", Events.onClick CloseMenu ] []
        , Html.div [ Attr.class "relative" ]
            [ Html.button
                [ Attr.type_ "button"
                , Attr.id fileMenuButtonId
                , Attr.class "min-h-11 cursor-pointer rounded-lg px-4 font-medium hover:bg-ink/10 aria-expanded:bg-ink/10"
                , Attr.attribute "aria-haspopup" "menu"
                , Attr.attribute "aria-expanded" (boolAttribute (model.openMenu /= Nothing))
                , Events.onClick
                    (if model.openMenu == Nothing then
                        ShowMenu MainMenu (menuItemId "New tree…")

                     else
                        CloseMenu
                    )
                ]
                [ Html.text "File" ]
            , case model.openMenu of
                Just open ->
                    let
                        noTree : Bool
                        noTree =
                            model.file == Nothing
                    in
                    viewMenu { label = "File", position = "top-full left-0 mt-1", open = open, level = MainMenu, back = CloseMenu }
                        [ { iconPath = newIcon, label = "New tree…", note = Nothing, disabled = False, does = Choose NewTree }
                        , { iconPath = importIcon, label = "Import from", note = Nothing, disabled = False, does = opens ImportMenu (importPlaces model) }
                        , { iconPath = exportIcon, label = "Export to", note = Nothing, disabled = noTree, does = opens ExportMenu (exportPlaces model) }
                        , { iconPath = "M10 2.5a7.5 7.5 0 1 0 0 15 7.5 7.5 0 0 0 0-15M10 9v5M10 6.2v.1", label = "About this tree", note = Nothing, disabled = noTree, does = Choose ShowTreePanel }
                        ]

                Nothing ->
                    Html.text ""
            ]
        ]


placeItem : Place -> MenuItem
placeItem { iconPath, name, note, action, disabled } =
    { iconPath = iconPath
    , label = name
    , note =
        if disabled then
            Just note

        else
            Nothing
    , disabled = disabled
    , does = Choose action
    }


{-| Focus moves with the arrow keys and the pointer alike, so that only one
item is ever marked.
-}
viewMenu : { label : String, position : String, open : OpenMenu, level : OpenMenu, back : Msg } -> List MenuItem -> Html Msg
viewMenu { label, position, open, level, back } items =
    let
        itemIds : List String
        itemIds =
            List.filter (not << .disabled) items |> List.map (.label >> menuItemId)

        viewItem : MenuItem -> Html Msg
        viewItem item =
            let
                id : String
                id =
                    menuItemId item.label

                button : { onClick : Msg, onHover : Msg, forward : Maybe Msg } -> List (Html.Attribute Msg) -> List (Html Msg) -> Html Msg
                button { onClick, onHover, forward } attributes trailing =
                    Html.button
                        ([ Attr.type_ "button"
                         , Attr.id id
                         , Attr.class "flex min-h-11 w-full cursor-pointer items-center gap-3 rounded-lg px-3 text-left whitespace-nowrap -outline-offset-2 focus:bg-ink/10 aria-expanded:bg-ink/10 disabled:cursor-default disabled:opacity-50"
                         , Attr.attribute "role" "menuitem"
                         , Attr.tabindex -1
                         , Attr.disabled item.disabled
                         , Events.onClick onClick
                         , Events.on "mouseenter" (Decode.succeed onHover)
                         , onMenuKey { itemIds = itemIds, focused = id, level = level, forward = forward, back = back }
                         ]
                            ++ attributes
                        )
                        (Html.span [ Attr.class "text-ink-soft" ] [ icon item.iconPath ]
                            :: Html.span [ Attr.class "flex-1" ]
                                [ Html.text item.label
                                , item.note
                                    |> Maybe.map (\note -> Html.span [ Attr.class "block text-xs text-ink-soft" ] [ Html.text note ])
                                    |> Maybe.withDefault (Html.text "")
                                ]
                            :: trailing
                        )
            in
            case item.does of
                Choose choice ->
                    button { onClick = ChooseFromMenu choice, onHover = ShowMenu level id, forward = Nothing } [] []

                Expand submenu children ->
                    let
                        expand : Msg
                        expand =
                            List.head children
                                |> Maybe.map (.label >> menuItemId >> ShowMenu submenu)
                                |> Maybe.withDefault NoOp
                    in
                    Html.div [ Attr.class "relative", Attr.attribute "role" "none" ]
                        [ button { onClick = expand, onHover = ShowMenu submenu id, forward = Just expand }
                            [ Attr.attribute "aria-haspopup" "menu", Attr.attribute "aria-expanded" (boolAttribute (open == submenu)) ]
                            [ icon "M8 5l5 5-5 5" ]
                        , if open == submenu then
                            viewMenu { label = item.label, position = "-top-1.5 left-full ml-2.5", open = open, level = submenu, back = ShowMenu level id } children

                          else
                            Html.text ""
                        ]
    in
    Html.div
        [ Attr.class ("absolute w-max min-w-56 rounded-xl border border-rule bg-card p-1.5 shadow-lg " ++ position)
        , Attr.attribute "role" "menu"
        , Attr.attribute "aria-label" label
        ]
        (List.map viewItem items)


onMenuKey : { itemIds : List String, focused : String, level : OpenMenu, forward : Maybe Msg, back : Msg } -> Html.Attribute Msg
onMenuKey { itemIds, focused, level, forward, back } =
    let
        focus : Maybe String -> Decode.Decoder ( Msg, Bool )
        focus =
            Maybe.map (\id -> handled (ShowMenu level id)) >> Maybe.withDefault (Decode.fail "nothing to focus")

        handled : Msg -> Decode.Decoder ( Msg, Bool )
        handled msg =
            Decode.succeed ( msg, True )

        after : List String -> Maybe String
        after ids =
            case ids of
                id :: next :: rest ->
                    if id == focused then
                        Just next

                    else
                        after (next :: rest)

                _ ->
                    Nothing

        orElse : Maybe a -> Maybe a -> Maybe a
        orElse fallback found =
            if found == Nothing then
                fallback

            else
                found
    in
    Events.preventDefaultOn "keydown"
        (Decode.field "key" Decode.string
            |> Decode.andThen
                (\key ->
                    case key of
                        "ArrowDown" ->
                            focus (after itemIds |> orElse (List.head itemIds))

                        "ArrowUp" ->
                            focus (after (List.reverse itemIds) |> orElse (List.head (List.reverse itemIds)))

                        "Home" ->
                            focus (List.head itemIds)

                        "End" ->
                            focus (List.head (List.reverse itemIds))

                        "ArrowRight" ->
                            forward |> Maybe.map handled |> Maybe.withDefault (Decode.fail "no submenu")

                        "ArrowLeft" ->
                            if level == MainMenu then
                                Decode.fail "not in a submenu"

                            else
                                handled back

                        "Escape" ->
                            handled back

                        "Tab" ->
                            handled CloseMenu

                        _ ->
                            Decode.fail "not a menu key"
                )
        )


fileMenuButtonId : String
fileMenuButtonId =
    "file-menu-button"


menuItemId : String -> String
menuItemId label =
    "menu-item-" ++ String.replace " " "-" (String.toLower label)


viewTitle : OpenFile -> Html Msg
viewTitle file =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "block max-w-full cursor-pointer truncate text-left decoration-rule underline-offset-4 hover:underline"
        , Attr.title "About this tree"
        , Attr.attribute "aria-expanded" (boolAttribute (file.openPanel == Just TreePanel))
        , Events.onClick ToggleTreePanel
        ]
        [ Html.text file.tree.name ]


{-| A sheet from the bottom of the screen on a phone, a box in the middle of
a wider one. Always on the page, because taking an open dialog off it would
not give the focus back to the button that opened it.
-}
viewDialog : Model -> Html Msg
viewDialog model =
    Html.node "dialog"
        [ Attr.id dialogId
        , Attr.attribute "aria-labelledby" dialogTitleId
        , Attr.classList
            [ ( "sheet-dialog mx-auto mt-auto mb-0 max-h-[80dvh] w-full max-w-none flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] text-ink shadow-lg backdrop:bg-black/40 open:flex md:m-auto md:max-w-md md:rounded-2xl md:border print:hidden", True )
            , ( "transition-transform", not (isHeld model.sheetPull) )
            ]
        , followingThePull model.sheetPull
        , Events.on "close" (Decode.succeed CloseDialog)
        , closeOnBackdropClick
        ]
        (case model.openDialog of
            Just FileMenu ->
                dialogContents "File" (fileMenu model)

            Just ImportFrom ->
                dialogContents "Import from" (viewPlaces (importPlaces model))

            Just ExportTo ->
                dialogContents "Export to" (viewPlaces (exportPlaces model))

            Just ConfirmNewTree ->
                dialogContents "Start a new tree?" (confirmLosingChanges "Start a new tree" StartNewTree)

            Just (ConfirmImport name imported) ->
                dialogContents ("Open " ++ name ++ "?") (confirmLosingChanges "Open it" (OpenImported name imported))

            Just ShareLink ->
                dialogContents "Share" (shareLink model.room)

            Nothing ->
                []
        )


dialogContents : String -> List (Html Msg) -> List (Html Msg)
dialogContents title content =
    [ sheetHandle
    , Html.div [ Attr.class "min-h-0 overflow-y-auto overscroll-contain px-5 pb-7 md:p-6" ]
        (Html.div [ Attr.class "mb-3 flex min-h-11 items-center justify-between" ]
            [ Html.h2 [ Attr.id dialogTitleId, Attr.class "min-w-0 font-serif text-2xl/tight font-bold wrap-anywhere" ] [ Html.text title ]
            , iconButton [ Attr.class "text-ink-soft max-md:hidden", Attr.attribute "aria-label" "Close", Events.onClick CloseDialog ]
                [ icon "M5 5l10 10M15 5L5 15" ]
            ]
            :: content
        )
    ]


dialogId : String
dialogId =
    "dialog"


dialogTitleId : String
dialogTitleId =
    "dialog-title"


{-| The contents cover the whole dialog, so only a click on the backdrop has
the dialog itself as its target.
-}
closeOnBackdropClick : Html.Attribute Msg
closeOnBackdropClick =
    Events.on "click"
        (Decode.at [ "target", "id" ] Decode.string
            |> Decode.andThen
                (\id ->
                    if id == dialogId then
                        Decode.succeed CloseDialog

                    else
                        Decode.fail "a click inside the dialog"
                )
        )


fileMenu : Model -> List (Html Msg)
fileMenu model =
    let
        tile : String -> String -> Msg -> Bool -> Html Msg
        tile iconPath label action disabled =
            Html.button
                [ Attr.type_ "button"
                , Attr.class "flex min-h-20 cursor-pointer flex-col items-center justify-center gap-2 rounded-xl border border-rule bg-card font-medium disabled:cursor-default disabled:opacity-50"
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
    [ onThisDevice ImportFromDevice "A .ged or .ancestry file"
    , onGoogleDrive model ImportFromDrive "A .ged or .ancestry file in your Drive"
    ]


exportPlaces : Model -> List Place
exportPlaces model =
    [ onThisDevice ExportToDevice "Download an .ancestry file"
    , onGoogleDrive model ExportToDrive "A new .ancestry file in your Drive"
    ]


onThisDevice : Msg -> String -> Place
onThisDevice action note =
    { iconPath = "M3 4h14v9H3zM7 17h6M10 13v4", name = "This device", note = note, action = action, disabled = False }


onGoogleDrive : Model -> Msg -> String -> Place
onGoogleDrive { driveAvailable, driveStatus } action note =
    { iconPath = "M7.5 3h5l5 9-2.5 4.5H5L2.5 12zM7.5 3l5 9M12.5 3L5 16.5M2.5 12h15"
    , name = "Google Drive"
    , note =
        if driveAvailable then
            note

        else
            "Not set up on this site"
    , action = action
    , disabled = not driveAvailable || isBusy driveStatus
    }


viewPlaces : List Place -> List (Html Msg)
viewPlaces places =
    [ Html.div [ Attr.class "divide-y divide-rule overflow-hidden rounded-xl border border-rule bg-card" ]
        (List.indexedMap
            (\index { iconPath, name, note, action, disabled } ->
                Html.button
                    [ Attr.type_ "button"
                    , Attr.class "flex min-h-16 w-full cursor-pointer items-center gap-4 px-4 py-3 text-left hover:bg-band disabled:cursor-default disabled:opacity-50 disabled:hover:bg-transparent"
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
        [ fileButton [ Attr.autofocus True, Events.onClick CloseDialog ] "Cancel"
        , fileButton [ Events.onClick confirmed ] label
        ]
    ]


isBusy : DriveStatus -> Bool
isBusy status =
    List.member status [ OpeningFromDrive, SavingToDrive ]


driveNotice : DriveStatus -> Html Msg
driveNotice status =
    let
        notice : String -> List (Html Msg) -> Html Msg
        notice role =
            Html.div
                [ Attr.class "fixed inset-x-4 bottom-20 z-20 mx-auto flex min-h-11 w-fit max-w-prose items-center gap-3 rounded-lg border border-rule bg-card px-4 py-1 font-sans text-[15px] shadow-lg print:hidden"
                , Attr.attribute "role" role
                ]

        dismiss : Html Msg
        dismiss =
            iconButton [ Attr.class "-mr-3 shrink-0 text-ink-soft", Attr.attribute "aria-label" "Dismiss", Events.onClick DismissDriveStatus ]
                [ icon "M5 5l10 10M15 5L5 15" ]
    in
    case status of
        DriveIdle ->
            Html.text ""

        OpeningFromDrive ->
            notice "status" [ Html.text "Opening from Google Drive…" ]

        SavingToDrive ->
            notice "status" [ Html.text "Saving to Google Drive…" ]

        SavedToDrive { name, link } ->
            notice "status"
                [ Html.p [ Attr.class "min-w-0 wrap-anywhere" ]
                    [ Html.text "Saved "
                    , Html.a [ Attr.href link, Attr.target "_blank", Attr.rel "noopener", Attr.class "font-medium underline underline-offset-4" ] [ Html.text name ]
                    , Html.text " to Google Drive."
                    ]
                , dismiss
                ]

        DriveFailed problem ->
            notice "alert" [ Html.p [ Attr.class "text-unknown" ] [ Html.text problem ], dismiss ]


shareLink : Maybe String -> List (Html Msg)
shareLink room =
    case room of
        Just link ->
            [ Html.p [] [ Html.text "Anyone with this link can see and change this tree with you, while it is open here." ]
            , Html.input [ Attr.readonly True, Attr.value link, Attr.attribute "aria-label" "Link to this tree", Attr.class "mt-2 w-full rounded border border-rule bg-paper px-2 py-1 text-ink-soft" ] []
            , Html.div [ Attr.class "mt-3 flex gap-2" ]
                [ fileButton [ Events.onClick (CopyLink link) ] "Copy link"
                , fileButton [ Events.onClick StopSharing ] "Stop sharing"
                ]
            ]

        Nothing ->
            [ Html.p [ Attr.attribute "role" "status" ] [ Html.text "Making a link…" ] ]


icon : String -> Html msg
icon path =
    Svg.svg [ SvgAttr.viewBox "0 0 20 20", SvgAttr.width "20", SvgAttr.height "20", SvgAttr.class "shrink-0", Attr.attribute "aria-hidden" "true" ]
        [ Svg.path [ SvgAttr.d path, SvgAttr.fill "none", SvgAttr.stroke "currentColor", SvgAttr.strokeWidth "1.75", SvgAttr.strokeLinecap "round", SvgAttr.strokeLinejoin "round" ] [] ]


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


viewTree : Maybe SheetPull -> OpenFile -> Html Msg
viewTree sheetPull ({ treeWithPhotos, photoProblem, history, layout, focus, editing, draft, linkForm, camera, settledZoom, moving } as file) =
    let
        selected : Maybe PersonId
        selected =
            selectedPerson file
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
            , viewToolbar { coveredOnPhone = file.openPanel /= Nothing } history camera.zoom
            , focus
                |> Maybe.andThen (\{ on, lineage } -> Tree.person on treeWithPhotos |> Maybe.map (viewFocus lineage))
                |> Maybe.withDefault (Html.text "")
            ]
        , case file.openPanel of
            Just TreePanel ->
                panel "About this tree"
                    editing
                    sheetPull
                    (if editing then
                        viewTreeEditor draft treeWithPhotos

                     else
                        viewTreePanel file
                    )

            Just (PersonPanel id) ->
                Tree.person id treeWithPhotos
                    |> Maybe.map
                        (if editing then
                            viewPersonEditor treeWithPhotos photoProblem draft linkForm

                         else
                            viewPersonPanel treeWithPhotos focus
                        )
                    |> Maybe.map (panel "Selected person" editing sheetPull)
                    |> Maybe.withDefault (Html.text "")

            Nothing ->
                Html.text ""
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
                Dict.values tree.people |> List.filterMap Tree.birthYear |> List.minimum |> Maybe.map String.fromInt |> Maybe.withDefault "?"

            surnames : Int
            surnames =
                List.length (Tree.surnames tree)
        in
        String.fromInt generations ++ " generations · " ++ String.fromInt surnames ++ " surnames · " ++ earliest ++ " – today"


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
                [ Html.img [ Attr.class "photo photo--large", Attr.src url, Attr.alt "" ] [] ]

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
textSection heading content =
    case content of
        Just words ->
            Html.div []
                [ Html.h3 [ sectionHeadingClass ] [ Html.text heading ]
                , Html.p [ Attr.class "mt-1 font-serif text-lg/snug whitespace-pre-line" ] [ Html.text words ]
                ]

        Nothing ->
            Html.text ""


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
            Knowledge.whenKnown (TreeDetail.label detail) (Tree.trimmedUnlessBlank (TreeDetail.shown detail about))

        about : About
        about =
            tree.about
    in
    [ Html.h2 [ Attr.class "font-serif text-[28px]/tight font-bold" ] [ Html.text tree.name ]
    , fileButton [ Events.onClick (Edit True) ] "Edit details"
    , textSection (TreeDetail.label TreeDetail.Description) about.description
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
                { label = TreeDetail.label detail
                , stored = TreeDetail.shown detail tree.about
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
        , fileButton [ Events.onClick (Edit False) ] "Done"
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


{-| Beside the chart on a wide screen; on a phone, a sheet over the chart,
filling the screen while editing to leave room above the keyboard.
-}
panel : String -> Bool -> Maybe SheetPull -> List (Html Msg) -> Html Msg
panel label editing pull content =
    Html.aside
        [ Attr.classList
            [ ( "sheet fixed inset-x-0 bottom-0 z-10 flex flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] shadow-[0_-4px_24px_rgb(0_0_0/0.15)] md:static md:z-auto md:max-h-full md:max-w-[420px] md:flex-[1_1_340px] md:rounded-none md:border-t-0 md:border-l md:shadow-none print:hidden", True )
            , ( "max-md:max-h-[80dvh]", not editing )
            , ( "max-md:top-0 max-md:rounded-none max-md:border-t-0", editing )
            , ( "transition-transform", not (isHeld pull) )
            ]
        , followingThePull pull
        , Attr.attribute "aria-label" label
        ]
        [ sheetHandle
        , Html.div [ Attr.class "flex min-h-0 flex-1 flex-col gap-3.5 overflow-y-auto overscroll-contain px-7 pb-7 md:pt-7" ] content
        ]


isHeld : Maybe SheetPull -> Bool
isHeld =
    Maybe.map .held >> Maybe.withDefault False


followingThePull : Maybe SheetPull -> Html.Attribute msg
followingThePull pull =
    Attr.style "transform"
        (if isHeld pull then
            "translateY(" ++ String.fromFloat (sheetPulledBy pull) ++ "px)"

         else
            ""
        )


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


viewPersonEditor : Tree -> Maybe String -> Maybe Draft -> LinkForm -> Person -> List (Html Msg)
viewPersonEditor tree photoProblem draft linkForm p =
    let
        field : Detail -> Html Msg
        field detail =
            editorField draft
                { label = PersonDetail.label detail
                , stored = PersonDetail.shown detail p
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


viewPhotoEditor : Maybe String -> Person -> Html Msg
viewPhotoEditor photoProblem p =
    Html.div [ Attr.class "flex flex-col gap-1 text-ink-soft", Attr.attribute "role" "group", Attr.attribute "aria-label" "Photo" ]
        [ Html.text "Photo"
        , Html.div [ Attr.class "flex flex-wrap items-center gap-3" ]
            (case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo", Attr.src url, Attr.alt ("Photo of " ++ fullName p) ] []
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

        field : MarriageDetail.Detail -> Html Msg
        field detail =
            Html.label [ Attr.class "flex items-center justify-between gap-3 text-ink-soft" ]
                [ Html.text (MarriageDetail.label detail)
                , Html.input
                    (Attr.type_ "text"
                        :: Attr.class "w-44"
                        :: fieldAttributes draft
                            { id = fieldId (MarriageDetail.label detail) ++ "-" ++ family.id
                            , stored = MarriageDetail.shown detail family.marriage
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
