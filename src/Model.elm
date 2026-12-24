module Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..), ResizedPhoto, UnopenedSession, hasUnsavedChanges, init, sessionOf)

import Branch exposing (Branch)
import Browser.Dom as Dom
import Bytes exposing (Bytes)
import Camera exposing (Point)
import Document exposing (Document, Relative)
import Drive
import File exposing (File)
import Json.Decode as Decode
import Layout.Block exposing (ChipAction)
import MarriageDetail
import Media exposing (Media)
import OpenFile exposing (FilterChoice, LayoutStyle, OpenFile)
import PanZoom
import Paper
import PersonDetail exposing (Detail)
import Picture
import Random
import Session exposing (Session)
import Sheet
import Tree exposing (FamilyId, Lineage, PersonId, Sex)
import TreeDetail


type alias Model =
    { file : Maybe OpenFile
    , importError : Maybe String
    , openMenu : Maybe OpenMenu
    , openDialog : Maybe Dialog

    -- Nothing behind an open dialog can take the focus, and the dialog
    -- closes only once its port message gets through.
    , focusOnceDialogCloses : Maybe String
    , sheetPull : Maybe Sheet.Pull
    , unopenedSession : Maybe UnopenedSession
    , seed : Random.Seed
    , roomLink : Maybe String
    , driveStatus : Drive.Status
    , pictureOptions : Picture.Options
    }


type Msg
    = ShowMenu OpenMenu String
    | CloseMenu
    | NewTree
    | OpenDialog Dialog
    | CloseDialog
    | DialogClosed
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
    | ChoosePictureOption Picture.Choice
    | PrintPicture Paper.Arrangement
    | SavePictureAsSvg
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
    | ChooseFilter FilterChoice
    | TypeFilterName String
    | HighlightFilterSuggestion Int
    | LeaveFilterName
    | ShowWholeTree
    | ToggleBranch Branch
    | UseLayout LayoutStyle
    | ChipClicked ChipAction
    | PanToCard PersonId Dom.Viewport
    | CentreLayoutOn PersonId
    | FoldSideBranches
    | Relayout
    | ZoomBy Float
    | ZoomAround Float Point
    | StepZoomAround Float Point
    | PanBy Float Float
    | PointerDown PanZoom.Pointer
    | PointerMove PanZoom.Pointer
    | PointerUp Int
    | ForgetDrag
    | Settle Int
    | ScrolledBy Float Float
    | Fit
    | Fitted Dom.Viewport
    | NoOp


type Dialog
    = FileMenu
    | ImportFrom
    | ExportTo
    | PictureOptions Picture.Format
    | Filter
    | ShareLink
    | ConfirmNewTree
    | ConfirmImport String ( Document, Media )


type OpenMenu
    = MainMenu
    | ImportSubmenu
    | ExportSubmenu


type alias UnopenedSession =
    { text : String
    , problem : Session.Unreadable
    }


type alias ResizedPhoto =
    { person : PersonId, photo : Maybe { path : Media.Path, dataUrl : Media.DataUrl } }


init : Model
init =
    { file = Nothing
    , importError = Nothing
    , openMenu = Nothing
    , openDialog = Nothing
    , focusOnceDialogCloses = Nothing
    , sheetPull = Nothing
    , unopenedSession = Nothing
    , seed = Random.initialSeed 0
    , roomLink = Nothing
    , driveStatus = Drive.NotSetUp
    , pictureOptions = Picture.initialOptions
    }


sessionOf : Model -> Maybe Session
sessionOf =
    .file >> Maybe.map (\file -> { name = file.name, document = file.document, savedTree = file.savedTree })


hasUnsavedChanges : Model -> Bool
hasUnsavedChanges =
    .file >> Maybe.map .unsaved >> Maybe.withDefault False
