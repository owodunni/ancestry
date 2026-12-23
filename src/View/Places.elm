module View.Places exposing (Place, exportIcon, importIcon, newIcon, nothingToDraw, nothingToShare, pdfIcon, shareIcon, svgIcon, toExportTo, toImportFrom)

import Dict
import Drive
import Model exposing (Model, Msg(..))


type alias Place =
    { iconPath : String, name : String, note : String, action : Msg, disabled : Bool }


toImportFrom : Model -> List Place
toImportFrom model =
    [ onThisDevice ImportFromDevice "A .ged or .gdz file"
    , onGoogleDrive model ImportFromDrive "A .ged or .gdz file in your Drive"
    ]


toExportTo : Model -> List Place
toExportTo model =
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


nothingToShare : Model -> Bool
nothingToShare model =
    model.file == Nothing && model.roomLink == Nothing


nothingToDraw : Model -> Bool
nothingToDraw =
    .file >> Maybe.map (.layout >> .boxes >> Dict.isEmpty) >> Maybe.withDefault True


newIcon : String
newIcon =
    "M10 2.5a7.5 7.5 0 1 0 0 15 7.5 7.5 0 0 0 0-15M10 7v6M7 10h6"


importIcon : String
importIcon =
    "M10 3v9M6 8l4 4 4-4M4 14v3h12v-3"


exportIcon : String
exportIcon =
    "M10 12V3M6 7l4-4 4 4M4 14v3h12v-3"


pdfIcon : String
pdfIcon =
    "M5 2.5h6.5L15 6v11.5H5zM11.5 2.5V6H15M8 10h4M8 13h4"


svgIcon : String
svgIcon =
    "M3 4h14v12H3zM3 13.5l4-4 4 4 2.5-2.5 3.5 3.5M13 7.5v.1"


shareIcon : String
shareIcon =
    "M7 10h6M8 6.5H6a3.5 3.5 0 0 0 0 7h2M12 6.5h2a3.5 3.5 0 0 1 0 7h-2"
