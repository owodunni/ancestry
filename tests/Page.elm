module Page exposing (addRelativeGroup, alert, attribute, button, cameraOf, card, cardIds, cardPhotoIs, changeTo, changed, copyOf, dialog, editingJohan, editingRose, emptyBytes, hartleyGedcom, isEditing, labelledButton, linkPersonField, menuItem, onePixelGif, opened, origin, page, pullSheet, reload, resized, roomLink, sheetState, sidePanel, startWith, step, zoomOf)

import Bytes exposing (Bytes)
import Bytes.Encode
import Camera exposing (Camera)
import Dict
import Document exposing (Relative(..))
import Expect exposing (Expectation)
import Format.GedcomWriter as GedcomWriter
import Html.Attributes as Attr
import Json.Encode as Encode
import Main
import Model exposing (Model, Msg(..), OpenMenu, ResizedPhoto)
import OpenFile exposing (OpenFile)
import Room
import Sample
import Session
import Sheet
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector exposing (Selector)
import Time
import Tree exposing (PersonId)


page : Model -> Query.Single Msg
page =
    Main.view >> Query.fromHtml


editingRose : Model
editingRose =
    opened |> step (Select "rose") |> step (Edit True)


editingJohan : Model
editingJohan =
    opened |> step (Select "johan") |> step (Edit True)


onePixelGif : String
onePixelGif =
    "data:image/gif;base64,R0lGODlhAQABAAAAACw="


resized : PersonId -> ResizedPhoto
resized id =
    { person = id, photo = Just { path = "media/" ++ id ++ ".gif", dataUrl = onePixelGif } }


cardPhotoIs : String -> Model -> Expectation
cardPhotoIs src =
    page >> card "Johan" >> Query.find [ Selector.tag "img" ] >> Query.has [ Selector.attribute (Attr.src src) ]


menuItem : OpenMenu -> String -> Model -> Query.Single Msg
menuItem menu label =
    step (ShowMenu menu "") >> page >> Query.find [ attribute "role" "menuitem", Selector.containing [ Selector.text label ] ]


emptyBytes : Bytes
emptyBytes =
    Bytes.Encode.encode (Bytes.Encode.sequence [])


origin : Camera.Point
origin =
    { x = 0, y = 0 }


sidePanel : Model -> Query.Single Msg
sidePanel =
    page >> Query.find [ Selector.tag "aside" ]


pullSheet : Float -> Model -> Model
pullSheet pulledBy =
    step (SheetMsg (Sheet.Grab 500)) >> step (SheetMsg (Sheet.PullTo (500 + pulledBy))) >> step (SheetMsg Sheet.LetGo)


{-| Whose sheet is open, and whether it is raised.
-}
sheetState : Model -> Maybe ( PersonId, Bool )
sheetState =
    .file >> Maybe.andThen (\file -> Maybe.map2 Tuple.pair (OpenFile.selectedPerson file) (Maybe.map (\panel -> panel.height /= Sheet.Peeking) file.openPanel))


isEditing : OpenFile -> Bool
isEditing =
    .openPanel >> Maybe.map .height >> (==) (Just Sheet.FillingTheScreen)


cardIds : Model -> List PersonId
cardIds =
    .file >> Maybe.map (.layout >> .boxes >> Dict.keys) >> Maybe.withDefault []


zoomOf : Model -> Maybe Float
zoomOf =
    cameraOf >> Maybe.map .zoom


cameraOf : Model -> Maybe Camera
cameraOf =
    .file >> Maybe.map (.panZoom >> .camera)


{-| The sample tree, as if opened from a file.
-}
opened : Model
opened =
    startWith (Just (Session.encode { name = "hartley.ged", document = Sample.document, savedTree = Sample.tree }))


hartleyGedcom : String
hartleyGedcom =
    GedcomWriter.encode (Time.millisToPosix 0) Sample.tree


changed : Model
changed =
    opened |> step (AddRelative "margaret" Spouse)


reload : Model -> Model
reload =
    Model.sessionOf >> Maybe.map Session.encode >> startWith


startWith : Maybe String -> Model
startWith storedSession =
    Main.start { randomSeed = 0, storedSession = storedSession, room = Nothing, driveAvailable = False } |> Tuple.first


roomLink : String
roomLink =
    "https://ancestry.example/#room=abc,def"


copyOf : Model -> String
copyOf =
    .file >> Maybe.map (.document >> Room.Copy >> Room.encode) >> Maybe.withDefault ""


dialog : Model -> Query.Single Msg
dialog =
    page >> Query.find [ Selector.tag "dialog" ]


alert : Model -> Query.Single Msg
alert =
    page >> Query.find [ attribute "role" "alert" ]


step : Msg -> Model -> Model
step msg model =
    Tuple.first (Main.update msg model)


button : String -> Query.Single msg -> Query.Single msg
button label =
    Query.find [ Selector.tag "button", Selector.containing [ Selector.text label ] ]


labelledButton : String -> Query.Single msg -> Query.Single msg
labelledButton label =
    Query.find [ Selector.tag "button", attribute "aria-label" label ]


linkPersonField : Query.Single msg -> Query.Single msg
linkPersonField =
    Query.find [ attribute "role" "combobox" ]


attribute : String -> String -> Selector
attribute name value =
    Selector.attribute (Attr.attribute name value)


card : String -> Query.Single msg -> Query.Single msg
card given =
    Query.find [ Selector.class "card", Selector.containing [ Selector.text (given ++ " ") ] ]


changeTo : String -> ( String, Encode.Value )
changeTo value =
    Event.custom "change" (Encode.object [ ( "target", Encode.object [ ( "value", Encode.string value ) ] ) ])


addRelativeGroup : Model -> Query.Single Msg
addRelativeGroup =
    page >> Query.find [ attribute "aria-label" "Add a relative" ]
