port module Main exposing (Flags, main, start, update, view)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Bytes exposing (Bytes)
import Camera exposing (Point)
import Dict
import Document exposing (Document)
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
import Json.Decode as Decode
import Json.Encode as Encode
import Layout.Block exposing (ChipAction(..))
import MarriageDetail
import Media exposing (Media)
import Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..), ResizedPhoto, init)
import NameSearch
import OpenFile exposing (Draft, Focus, LinkForm, OpenFile, OpenPanel, Panel(..))
import PanZoom exposing (PanZoom)
import Paper
import PersonDetail exposing (Detail(..))
import Picture
import Process
import Random
import Room
import Session
import Sheet
import Task
import Time
import Tree exposing (FamilyId, Marriage, Person, PersonId)
import TreeDetail
import Ui exposing (viewMaybe)
import View.ChartArea
import View.Controls as Controls
import View.Dialog
import View.Header
import View.Panel
import View.TreePanel


main : Program Flags Model Msg
main =
    Browser.element
        { init = start
        , update = update
        , view = view
        , subscriptions = subscriptions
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
                , roomLink = flags.room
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
                            OpenFile.open session.name ( session.document, Media.empty ) |> OpenFile.markSaved session.savedTree
                    in
                    ( { seeded | file = Just file }
                    , Cmd.batch [ zoomToFit, warnBeforeLeaving file.unsaved, loadMedia (Media.pathsIn file.tree) ]
                    )

                Err problem ->
                    ( { seeded | unopenedSession = Just { text = text, problem = problem } }, Cmd.none )


port warnBeforeLeaving : Bool -> Cmd msg


port storeSession : String -> Cmd msg


port resizePhoto : { person : PersonId, dataUrl : String } -> Cmd msg


port photoResized : (ResizedPhoto -> msg) -> Sub msg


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


port savePictureAsSvg : String -> Cmd msg


port printPicture : { name : String, pages : Paper.Arrangement } -> Cmd msg


port showDialog : Bool -> Cmd msg


port dialogClosed : (() -> msg) -> Sub msg


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        ( next, cmd ) =
            updateModel msg model

        -- Unchanged parts are the same objects, so comparing them is cheap.
        sessionChanged : Bool
        sessionChanged =
            Model.sessionOf next /= Model.sessionOf model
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
            focusOn View.Header.fileMenuButtonId

          else
            Cmd.none
        , if Model.hasUnsavedChanges next /= Model.hasUnsavedChanges model then
            warnBeforeLeaving (Model.hasUnsavedChanges next)

          else
            Cmd.none
        , case ( sessionChanged, Model.sessionOf next ) of
            ( True, Just session ) ->
                storeSession (Session.encode session)

            _ ->
                Cmd.none
        , case ( next.roomLink, next.file, cameFromTheRoom msg ) of
            ( Just _, Just file, False ) ->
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


cameFromTheRoom : Msg -> Bool
cameFromTheRoom msg =
    case msg of
        ReceivedFromRoom _ ->
            True

        _ ->
            False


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
            if Model.hasUnsavedChanges model then
                updateModel (OpenDialog ConfirmNewTree) model

            else
                updateModel StartNewTree model

        OpenDialog dialog ->
            ( { model | openMenu = Nothing, openDialog = Just dialog, sheetPull = Nothing }
                |> mapFile (\file -> { file | filterSearch = Nothing })
            , case dialog of
                ImportFrom ->
                    Drive.loadDriveScripts ()

                ExportTo ->
                    Drive.loadDriveScripts ()

                ShareLink ->
                    if model.roomLink == Nothing then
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
            ( mapFile (\file -> OpenFile.markSaved file.tree file) (closeMenuAndDialog model)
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
                        |> Maybe.map (\tree -> OpenFile.markSaved tree { file | treeOnItsWayToDrive = Nothing })
                        |> Maybe.withDefault file
                )
                { model | driveStatus = Drive.Saved saved }
            , Cmd.none
            )

        ChoosePictureOption choice ->
            ( { model | pictureOptions = Picture.choose choice model.pictureOptions }, Cmd.none )

        PrintPicture pages ->
            ( model, sendPicture (\name -> printPicture { name = name, pages = pages }) model )

        SavePictureAsSvg ->
            ( model, sendPicture savePictureAsSvg model )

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
                    mapFile (OpenFile.unlessDragged (OpenFile.select id)) model
            in
            ( selected, zoomToFitIfFocusChanged model selected )

        SetFeatured id featured ->
            ( editPerson id (\p -> { p | featured = featured }) model
            , relayoutAfterRepaint
            )

        Edit editing ->
            ( mapPanel
                (\panel ->
                    { panel
                        | draft = Nothing
                        , height =
                            if editing then
                                Sheet.FillingTheScreen

                            else
                                Sheet.Raised
                    }
                )
                model
            , case ( editing, model.file |> Maybe.andThen .openPanel |> Maybe.map .about ) of
                ( True, Just TreePanel ) ->
                    focusField View.TreePanel.nameLabel

                ( True, _ ) ->
                    focusGivenNames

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
                    mapPanel (\panel -> { panel | height = Sheet.Raised }) pulled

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
            changePanel (\panel -> { panel | draft = Just (Draft field text) }) model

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
                        |> mapPanel (\panel -> { panel | photoProblem = Nothing })
                        |> editPerson person (\p -> { p | photoUrl = Just path })
                        |> addPhoto path dataUrl

                Nothing ->
                    changePanel (\panel -> { panel | photoProblem = Just "That file is not a photo this browser can open." }) model

        RemovePhoto id ->
            ( editPerson id (\p -> { p | photoUrl = Nothing }) model, relayoutAfterRepaint )

        MediaLoaded files ->
            let
                loaded : Media
                loaded =
                    Decode.decodeValue (Decode.dict Decode.string) files |> Result.withDefault Media.empty
            in
            changeFile (\file -> OpenFile.withMedia (Dict.union loaded file.media) file) model

        SetSex id sex ->
            ( editPerson id (\p -> { p | sex = sex }) model, Cmd.none )

        SetMarriageDetail familyId detail typed ->
            ( editMarriage familyId ((MarriageDetail.field detail).set typed) model |> forgetDraft
            , relayoutAfterRepaint
            )

        SetDivorced familyId divorced ->
            ( editMarriage familyId (MarriageDetail.setDivorced divorced) model, Cmd.none )

        ToggleTreePanel ->
            changeFile
                (\file ->
                    if Maybe.map .about file.openPanel == Just TreePanel then
                        OpenFile.closePanel file

                    else
                        OpenFile.showPanel TreePanel Sheet.Raised file
                )
                model

        ShowTreePanel ->
            changeFile (OpenFile.showPanel TreePanel Sheet.Raised) { model | openMenu = Nothing }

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
                        |> recordChange (\tieBreaker -> Document.addRelative ids tieBreaker relative id >> Result.toMaybe)
                        |> mapFile (OpenFile.selectForEditing ids.person)
            in
            ( added, Cmd.batch [ focusGivenNames, zoomToFitIfFocusChanged model added ] )

        AddPerson ->
            ( addPerson model, Cmd.batch [ focusGivenNames, zoomToFit ] )

        StartNewTree ->
            leaveRoom (addPerson { model | file = Just (OpenFile.open "family-tree.gdz" ( Document.empty "Our family", Media.empty )), importError = Nothing })
                |> (\( started, leaving ) ->
                        if model.openDialog == Nothing then
                            ( started, Cmd.batch [ leaving, focusGivenNames, zoomToFit ] )

                        else
                            ( { started | focusOnceDialogCloses = Just givenNamesId }, Cmd.batch [ leaving, zoomToFit ] )
                   )

        DialogClosed ->
            ( { model | focusOnceDialogCloses = Nothing }
            , model.focusOnceDialogCloses |> Maybe.map focusOn |> Maybe.withDefault Cmd.none
            )

        ChooseLinkRelative relative ->
            changeLinkForm (\form -> { form | relative = relative, problem = Nothing }) model

        TypeLinkName typedName ->
            changeLinkForm (\form -> { form | search = NameSearch.startingWith typedName, other = Nothing, problem = Nothing }) model

        HighlightLinkSuggestion index ->
            changeLinkForm
                (\({ search } as form) -> { form | search = { search | highlightedSuggestion = index } })
                model

        ChooseLinkPerson other ->
            let
                otherName : Maybe String
                otherName =
                    model.file |> Maybe.andThen (.tree >> Tree.person other) |> Maybe.map Tree.fullName
            in
            changeLinkForm (\form -> { form | other = Just other, search = Maybe.map NameSearch.startingWith otherName |> Maybe.withDefault form.search, problem = Nothing }) model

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
                        |> recordChange (\_ _ -> Just after)
                        |> mapPanel (\panel -> { panel | linkForm = OpenFile.emptyLinkForm })
                        |> mapFile OpenFile.relayout
                    , Cmd.none
                    )

                Just (Err problem) ->
                    changeLinkForm (\form -> { form | relative = relative, other = Just other, problem = Just problem }) model

                Nothing ->
                    ( model, Cmd.none )

        DeletePerson id ->
            ( editAndRecord (\tieBreaker -> Document.deletePerson tieBreaker id) model
                |> mapFile OpenFile.relayout
            , Cmd.none
            )

        Unlink family id ->
            ( editAndRecord (\tieBreaker -> Document.unlink tieBreaker family id) model
                |> mapFile OpenFile.relayout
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
            ( { model | roomLink = Just link }
            , Room.Joined (Maybe.map .document model.file)
                :: (Maybe.map (.media >> Room.photos) model.file |> Maybe.withDefault [])
                |> sendAllToRoom
            )

        ReceivedFromRoom text ->
            case Room.decode text of
                Just (Room.Joined theirs) ->
                    let
                        ( reconciled, showChanges ) =
                            theirs |> Maybe.map (\document -> reconcileOutsideHistory document model) |> Maybe.withDefault ( model, Cmd.none )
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
                    reconcileOutsideHistory theirs model

                Nothing ->
                    ( model, Cmd.none )

        FocusOn id lineage ->
            refocus (Just { on = id, lineage = lineage, generationsAway = Nothing }) model

        ChooseFilter choice ->
            ( mapFile (OpenFile.chooseFilter choice) model, zoomToFit )

        TypeFilterName typedName ->
            changeFile (\file -> { file | filterSearch = Just (NameSearch.startingWith typedName) }) model

        HighlightFilterSuggestion index ->
            changeFile
                (\file -> { file | filterSearch = Maybe.map (\search -> { search | highlightedSuggestion = index }) file.filterSearch })
                model

        LeaveFilterName ->
            changeFile
                (\file ->
                    if Maybe.map (.typedName >> String.trim) file.filterSearch == Just "" then
                        { file | filterSearch = Nothing }

                    else
                        file
                )
                model

        ShowWholeTree ->
            refocus Nothing (mapFile (\file -> { file | hiddenBranches = [] }) model)

        ToggleBranch branch ->
            changeFile (OpenFile.unlessDragged (OpenFile.toggleBranchKeepingCardInPlace branch)) model

        UseLayout style ->
            ( mapFile (OpenFile.useLayout style) model, zoomToFit )

        ChipClicked (GoTo id) ->
            ( mapFile (OpenFile.unlessDragged (OpenFile.select id)) model
            , Dom.getViewportOf View.ChartArea.chartId |> Task.attempt (Result.map (PanToCard id) >> Result.withDefault NoOp)
            )

        ChipClicked (Unfold family _) ->
            changeFile (OpenFile.unlessDragged (OpenFile.unfold family)) model

        PanToCard id { viewport } ->
            changeFile (\file -> Dict.get id file.layout.boxes |> Maybe.map (\box -> OpenFile.mapPanZoom (PanZoom.jump (Camera.centreOn viewport box)) file) |> Maybe.withDefault file) model

        CentreLayoutOn id ->
            ( mapFile (OpenFile.centreLayoutOn id) model, zoomToFit )

        FoldSideBranches ->
            changeFile OpenFile.foldSideBranches model

        Relayout ->
            changeFile OpenFile.relayout model

        ZoomBy factor ->
            ( model
            , Dom.getViewportOf View.ChartArea.chartId
                |> Task.attempt
                    (Result.map (\{ viewport } -> StepZoomAround factor (Point (viewport.width / 2) (viewport.height / 2)))
                        >> Result.withDefault NoOp
                    )
            )

        ZoomAround factor at ->
            moveThenSettle (PanZoom.move (Camera.zoomAround factor at)) model

        StepZoomAround factor at ->
            changeFile (OpenFile.mapPanZoom (PanZoom.jump (Camera.zoomAround factor at))) model

        PanBy dx dy ->
            moveThenSettle (PanZoom.move (Camera.panBy dx dy)) model

        PointerDown pointer ->
            changeFile (OpenFile.mapPanZoom (PanZoom.pointerDown pointer)) model

        PointerMove pointer ->
            moveThenSettle (PanZoom.pointerMove pointer) model

        PointerUp id ->
            ( mapFile (OpenFile.mapPanZoom (PanZoom.pointerUp id)) model
            , Cmd.batch
                [ model.file |> Maybe.map (.panZoom >> settleAfterPause) |> Maybe.withDefault Cmd.none
                , afterTheClickEndingADrag ForgetDrag
                ]
            )

        ForgetDrag ->
            changeFile (OpenFile.mapPanZoom PanZoom.forgetDrag) model

        Settle cameraMoves ->
            changeFile (OpenFile.mapPanZoom (PanZoom.settle cameraMoves)) model

        ScrolledBy dx dy ->
            ( mapFile (OpenFile.mapPanZoom (\panZoom -> { panZoom | camera = Camera.panBy -dx -dy panZoom.camera })) model
            , Dom.setViewportOf View.ChartArea.chartId 0 0 |> Task.attempt (\_ -> NoOp)
            )

        Fit ->
            ( model, zoomToFit )

        Fitted { viewport } ->
            changeFile
                (\file ->
                    OpenFile.mapPanZoom
                        (PanZoom.jump
                            (\_ ->
                                Camera.fit { width = viewport.width, height = viewport.height }
                                    { width = file.layout.width, height = file.layout.height }
                            )
                        )
                        file
                )
                model

        NoOp ->
            ( model, Cmd.none )


opened : String -> Result String ( Document, Media ) -> Model -> ( Model, Cmd Msg )
opened name read model =
    case read of
        Ok imported ->
            if Model.hasUnsavedChanges model then
                updateModel (OpenDialog (ConfirmImport name imported)) { model | importError = Nothing }

            else
                openImported name imported model

        Err error ->
            ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )


openImported : String -> ( Document, Media ) -> Model -> ( Model, Cmd Msg )
openImported name ( document, media ) model =
    leaveRoom { model | file = Just (OpenFile.open name ( document, media )), importError = Nothing }
        |> Tuple.mapSecond (\leaving -> Cmd.batch [ leaving, zoomToFit, storeMedia (encodeMedia media) ])


addPhoto : Media.Path -> Media.DataUrl -> Model -> ( Model, Cmd Msg )
addPhoto path dataUrl model =
    ( mapFile (\file -> OpenFile.withMedia (Media.add path dataUrl file.media) file) model
    , Cmd.batch [ storeMedia (Encode.object [ ( path, Encode.string dataUrl ) ]), relayoutAfterRepaint ]
    )


addPerson : Model -> Model
addPerson model =
    let
        ( ids, seed ) =
            Random.step Document.randomIds model.seed
    in
    { model | seed = seed }
        |> editAndRecord (\tieBreaker -> Document.addPerson tieBreaker ids.person)
        |> mapFile (OpenFile.selectForEditing ids.person)


focusGivenNames : Cmd Msg
focusGivenNames =
    focusOn givenNamesId


givenNamesId : String
givenNamesId =
    Controls.fieldId (PersonDetail.field Given).label


moveThenSettle : (PanZoom -> PanZoom) -> Model -> ( Model, Cmd Msg )
moveThenSettle change model =
    case model.file of
        Just file ->
            let
                panZoom : PanZoom
                panZoom =
                    change file.panZoom
            in
            ( { model | file = Just { file | panZoom = panZoom } }
            , if panZoom.cameraMoves == file.panZoom.cameraMoves then
                Cmd.none

              else
                settleAfterPause panZoom
            )

        Nothing ->
            ( model, Cmd.none )


settleAfterPause : PanZoom -> Cmd Msg
settleAfterPause { cameraMoves } =
    Process.sleep 150 |> Task.perform (\_ -> Settle cameraMoves)


{-| A timeout runs after the click event that follows the pointerup, if any.
-}
afterTheClickEndingADrag : Msg -> Cmd Msg
afterTheClickEndingADrag msg =
    Process.sleep 0 |> Task.perform (\_ -> msg)


forgetDraft : Model -> Model
forgetDraft =
    mapPanel (\panel -> { panel | draft = Nothing })


changeLinkForm : (LinkForm -> LinkForm) -> Model -> ( Model, Cmd Msg )
changeLinkForm change =
    changePanel (\panel -> { panel | linkForm = change panel.linkForm })


closeMenuAndDialog : Model -> Model
closeMenuAndDialog model =
    { model | openMenu = Nothing, openDialog = Nothing, sheetPull = Nothing }


heightOfTopSheet : Model -> Sheet.Height
heightOfTopSheet model =
    if model.openDialog == Nothing then
        model.file |> Maybe.andThen .openPanel |> Maybe.map .height |> Maybe.withDefault Sheet.Raised

    else
        Sheet.Raised


lowerTopSheet : Model -> Model
lowerTopSheet model =
    if model.openDialog == Nothing then
        mapFile OpenFile.lowerPanel model

    else
        closeMenuAndDialog model


zoomToFitIfFocusChanged : Model -> Model -> Cmd Msg
zoomToFitIfFocusChanged before after =
    if Maybe.map .focus before.file == Maybe.map .focus after.file then
        Cmd.none

    else
        zoomToFit


zoomToFit : Cmd Msg
zoomToFit =
    Dom.getViewportOf View.ChartArea.chartId |> Task.attempt (Result.map Fitted >> Result.withDefault NoOp)


refocus : Maybe Focus -> Model -> ( Model, Cmd Msg )
refocus focus model =
    ( mapFile (OpenFile.refocus focus) model, zoomToFit )


export : (String -> Bytes -> Msg) -> OpenFile -> Cmd Msg
export send file =
    Task.map2 (\zone now -> Archive.encode ( zone, now ) file.media file.document) Time.here Time.now
        |> Task.perform (send (OpenFile.exportName file.name))


encodeMedia : Media -> Encode.Value
encodeMedia =
    Encode.dict identity Encode.string


focusField : String -> Cmd Msg
focusField label =
    focusOn (Controls.fieldId label)


focusOn : String -> Cmd Msg
focusOn id =
    Dom.focus id |> Task.attempt (\_ -> NoOp)


sendPicture : (String -> Cmd Msg) -> Model -> Cmd Msg
sendPicture send model =
    model.file
        |> Maybe.map (.name >> OpenFile.nameWithoutExtension >> send)
        |> Maybe.withDefault Cmd.none


editPerson : PersonId -> (Person -> Person) -> Model -> Model
editPerson id change =
    editAndRecord (\tieBreaker -> Document.updatePerson tieBreaker id change)


editMarriage : FamilyId -> (Marriage -> Marriage) -> Model -> Model
editMarriage familyId change =
    editAndRecord (\tieBreaker -> Document.updateFamily tieBreaker familyId (\partnership -> { partnership | marriage = change partnership.marriage }))


editAndRecord : (Document.TieBreaker -> Document -> Document) -> Model -> Model
editAndRecord change =
    recordChange
        (\tieBreaker before ->
            let
                after : Document
                after =
                    change tieBreaker before
            in
            if Document.toTree after == Document.toTree before then
                Nothing

            else
                Just after
        )


recordChange : (Document.TieBreaker -> Document -> Maybe Document) -> Model -> Model
recordChange change =
    updateDocumentAndHistory
        (\tieBreaker before history ->
            change tieBreaker before
                |> Maybe.map (\after -> ( after, History.record { before = before, after = after } history ))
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
                    OpenFile.withDocument document { file | history = history, openPanel = Maybe.map (\panel -> { panel | draft = Nothing }) file.openPanel }

                Nothing ->
                    file
        )
        { model | seed = seed }


reconcileOutsideHistory : Document -> Model -> ( Model, Cmd Msg )
reconcileOutsideHistory theirs model =
    case model.file of
        Just file ->
            ( { model | file = Just (OpenFile.withDocument (Document.reconcile file.document theirs) file) }, relayoutAfterRepaint )

        Nothing ->
            ( { model | file = Just (OpenFile.open ((Document.toTree theirs).name ++ Archive.extension) ( theirs, Media.empty )) }, zoomToFit )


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
    ( closeMenuAndDialog { model | roomLink = Nothing }
    , if model.roomLink == Nothing then
        Cmd.none

      else
        stopSharing ()
    )


relayoutAfterRepaint : Cmd Msg
relayoutAfterRepaint =
    Process.sleep 30 |> Task.perform (\_ -> Relayout)


mapFile : (OpenFile -> OpenFile) -> Model -> Model
mapFile f model =
    { model | file = Maybe.map f model.file }


changeFile : (OpenFile -> OpenFile) -> Model -> ( Model, Cmd Msg )
changeFile f model =
    ( mapFile f model, Cmd.none )


mapPanel : (OpenPanel -> OpenPanel) -> Model -> Model
mapPanel f =
    mapFile (\file -> { file | openPanel = Maybe.map f file.openPanel })


changePanel : (OpenPanel -> OpenPanel) -> Model -> ( Model, Cmd Msg )
changePanel f model =
    ( mapPanel f model, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ joinedRoom JoinedRoom
        , dialogClosed (\() -> DialogClosed)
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


view : Model -> Html Msg
view model =
    Html.div
        [ Attr.class "flex h-dvh flex-col print:h-auto"
        , Events.preventDefaultOn "dragover" (Decode.succeed ( NoOp, True ))
        , Events.preventDefaultOn "drop" (Decode.map (\file -> ( Imported file, True )) firstDroppedFile)
        ]
        [ View.Header.view model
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
                    [ if model.roomLink == Nothing then
                        Controls.placeholderCard StartNewTree "Start a new tree"

                      else
                        Html.p [ Attr.class "text-lg text-ink-soft italic", Attr.attribute "role" "status" ]
                            [ Html.text "Waiting for the shared tree from someone who has it open…" ]
                    ]
        , Drive.viewNotice { dismiss = DismissDriveStatus } model.driveStatus
        , Sheet.dialog { pull = model.sheetPull, onSheet = SheetMsg, onClose = CloseDialog }
            (Maybe.map (View.Dialog.contents model) model.openDialog)
        ]


firstDroppedFile : Decode.Decoder File
firstDroppedFile =
    Decode.at [ "dataTransfer", "files" ] (Decode.index 0 File.decoder)


viewTree : Maybe Sheet.Pull -> OpenFile -> Html Msg
viewTree sheetPull file =
    Html.main_ [ Attr.class "flex min-h-0 flex-1 flex-wrap" ]
        [ View.ChartArea.view file
        , viewMaybe (View.Panel.view sheetPull file) file.openPanel
        ]
