module EditorTest exposing (suite)

import Document exposing (Relative(..))
import Expect
import Format.Archive as Archive
import Html.Attributes as Attr
import Json.Encode as Encode
import MarriageDetail exposing (Detail(..))
import Media
import Model exposing (Model, Msg(..))
import OpenFile
import Page exposing (addRelativeGroup, alert, attribute, button, card, cardPhotoIs, changeTo, changed, copyOf, editingJohan, editingRose, emptyBytes, isEditing, linkPersonField, onePixelGif, opened, page, reload, resized, roomLink, step)
import PersonDetail exposing (Detail(..))
import Room
import Sample
import Test exposing (Test)
import Test.Html.Event as Event exposing (Event)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time
import Tree exposing (Lineage(..), Sex(..))
import TreeDetail exposing (Detail(..))


suite : Test
suite =
    Test.describe "editing"
        [ Test.test "a person without a photo can be given one" <|
            \() ->
                page editingRose
                    |> button "Choose photo…"
                    |> Event.simulate Event.click
                    |> Event.expect (ChoosePhoto "rose")
        , Test.test "a resized photo shows on the card and in the editor, unsaved, and is one step to undo" <|
            \() ->
                let
                    withPhoto : Model
                    withPhoto =
                        editingJohan |> step (PhotoResized (resized "johan"))
                in
                Expect.all
                    [ cardPhotoIs onePixelGif
                    , page >> Query.find [ attribute "alt" "Photo of Johan Lindqvist" ] >> Query.has [ Selector.attribute (Attr.src onePixelGif) ]
                    , .file >> Maybe.map .unsaved >> Expect.equal (Just True)
                    , step Undo >> cardPhotoIs "photos/silhouette.svg"
                    ]
                    withPhoto
        , Test.test "a photo can be removed" <|
            \() ->
                editingJohan
                    |> step (RemovePhoto "johan")
                    |> page
                    |> card "Johan"
                    |> Query.findAll [ Selector.tag "img" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a file that is not a photo says so in the editor" <|
            \() ->
                editingJohan
                    |> step (PhotoResized { person = "johan", photo = Nothing })
                    |> alert
                    |> Query.has [ Selector.text "That file is not a photo this browser can open." ]
        , Test.test "after a reload, photos show again once they are loaded back" <|
            \() ->
                editingJohan
                    |> step (PhotoResized (resized "johan"))
                    |> reload
                    |> step (MediaLoaded (Encode.object [ ( "media/johan.gif", Encode.string onePixelGif ) ]))
                    |> cardPhotoIs onePixelGif
        , Test.test "a photo that failed is not held against the next person" <|
            \() ->
                editingJohan
                    |> step (PhotoResized { person = "johan", photo = Nothing })
                    |> step (Select "albert")
                    |> page
                    |> Query.hasNot [ Selector.text "That file is not a photo this browser can open." ]
        , Test.test "after a reload that lost the photos, choosing the same photo again shows it" <|
            \() ->
                editingJohan
                    |> step (PhotoResized (resized "johan"))
                    |> reload
                    |> step (PhotoResized (resized "johan"))
                    |> cardPhotoIs onePixelGif
        , Test.test "a photo from the room shows on the card it belongs to" <|
            \() ->
                opened
                    |> step (JoinedRoom roomLink)
                    |> step (ReceivedFromRoom (copyOf (editingJohan |> step (PhotoResized (resized "johan")))))
                    |> step (ReceivedFromRoom (Room.encode (Room.Photo "media/johan.gif" onePixelGif)))
                    |> cardPhotoIs onePixelGif
        , Test.test "a .gdz file opens with its photos" <|
            \() ->
                Model.init
                    |> step (ReadArchive "hartley.gdz" (Archive.encode ( Time.utc, Time.millisToPosix 0 ) (Media.add "media/johan.gif" onePixelGif Media.empty) (Sample.setPhoto "johan" "media/johan.gif" Sample.document)))
                    |> cardPhotoIs onePixelGif
        , Test.test "a .gdz file that cannot be read says why" <|
            \() ->
                Model.init
                    |> step (ReadArchive "hartley.gdz" emptyBytes)
                    |> alert
                    |> Query.has [ Selector.text "hartley.gdz: This is not a zip file, or it is damaged." ]
        , Test.test "a tree is exported as .gdz, named after the file it came from" <|
            \() ->
                List.map OpenFile.exportName [ "Hartley.GDZ", "trad.ged", "hartley.zip", "notes" ]
                    |> Expect.equal [ "Hartley.gdz", "trad.gdz", "hartley.gdz", "notes.gdz" ]
        , Test.test "the panel opens the selected person for editing" <|
            \() ->
                page (step (Select "rose") opened)
                    |> button "Edit details"
                    |> Event.simulate Event.click
                    |> Event.expect (Edit True)
        , Test.test "each detail is a field that changes the person when it is left" <|
            \() ->
                page editingRose
                    |> Query.find [ Selector.id "detail-given-names" ]
                    |> Expect.all
                        [ Query.has [ Selector.attribute (Attr.value "Rose") ]
                        , Event.simulate (changeTo "Rosie")
                            >> Event.expect (SetPersonDetail "rose" Given "Rosie")
                        ]
        , Test.test "what is typed in a field survives a redraw until the field is left" <|
            \() ->
                let
                    givenField : Model -> Query.Single Msg
                    givenField =
                        page >> Query.find [ Selector.id "detail-given-names" ]

                    typing : Model
                    typing =
                        editingRose
                            |> step (TypeInto "detail-given-names" "Ros")
                            |> step (Settle 0)
                in
                Expect.all
                    [ givenField >> Query.has [ Selector.attribute (Attr.value "Ros") ]
                    , step (SetPersonDetail "rose" Given "Rosa") >> givenField >> Query.has [ Selector.attribute (Attr.value "Rosa") ]
                    , step (Select "albert") >> givenField >> Query.has [ Selector.attribute (Attr.value "Albert") ]
                    ]
                    typing
        , Test.test "a changed detail shows on the card, and is one step to undo" <|
            \() ->
                let
                    renamed : Model
                    renamed =
                        step (SetPersonDetail "rose" Given "Rosie") editingRose
                in
                Expect.all
                    [ \_ -> page renamed |> card "Rosie" |> Query.has [ Selector.text "Hartley" ]
                    , \_ -> page (step Undo renamed) |> Query.findAll [ Selector.class "card", Selector.containing [ Selector.text "Rosie " ] ] |> Query.count (Expect.equal 0)
                    ]
                    ()
        , Test.test "leaving a field unchanged records nothing to undo" <|
            \() ->
                editingRose
                    |> step (SetPersonDetail "rose" Given "Rose")
                    |> .file
                    |> Maybe.map (.history >> .past >> List.length)
                    |> Expect.equal (Just 0)
        , Test.test "the living have no death fields" <|
            \() ->
                editingRose
                    |> step (SetLiving "rose" True)
                    |> page
                    |> Query.findAll [ Selector.id "detail-death-date" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a marriage date is edited on the marriage" <|
            \() ->
                page (step (Edit True) (step (Select "albert") opened))
                    |> Query.find [ Selector.tag "input", Selector.attribute (Attr.value "1922") ]
                    |> Event.simulate (changeTo "1923")
                    |> Event.expect (SetMarriageDetail "albert-ingrid" MarriageDate "1923")
        , Test.test "the panel adds relatives" <|
            \() ->
                addRelativeGroup editingRose
                    |> Expect.all
                        [ button "Spouse" >> Event.simulate Event.click >> Event.expect (AddRelative "rose" Spouse)
                        , button "Child" >> Event.simulate Event.click >> Event.expect (AddRelative "rose" ChildOfThemAlone)
                        , button "Parent" >> Query.has [ Selector.disabled True ]
                        , button "Half sibling through Thomas Hartley" >> Event.simulate Event.click >> Event.expect (AddRelative "rose" (HalfSiblingThrough "thomas"))
                        , button "Half sibling through Ellen Hartley" >> Event.simulate Event.click >> Event.expect (AddRelative "rose" (HalfSiblingThrough "ellen"))
                        ]
        , Test.test "with one parent known and siblings, the panel adds a parent of them only" <|
            \() ->
                editingRose
                    |> step (Unlink "thomas-ellen" "ellen")
                    |> addRelativeGroup
                    |> button "Parent of Rose Hartley only"
                    |> Event.simulate Event.click
                    |> Event.expect (AddRelative "rose" ParentOfOnlyThem)
        , Test.test "someone married can still have a child with someone unknown" <|
            \() ->
                opened
                    |> step (Select "thomas")
                    |> step (Edit True)
                    |> addRelativeGroup
                    |> button "Child with someone unknown"
                    |> Event.simulate Event.click
                    |> Event.expect (AddRelative "thomas" ChildOfThemAlone)
        , Test.test "an added relative gets a card at once and opens for editing" <|
            \() ->
                let
                    added : Model
                    added =
                        step (AddRelative "rose" Spouse) editingRose
                in
                Expect.all
                    [ \_ -> page added |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 16)
                    , \_ -> added.file |> Maybe.map (\file -> ( isEditing file, OpenFile.selectedPerson file /= Just "rose" && OpenFile.selectedPerson file /= Nothing )) |> Expect.equal (Just ( True, True ))
                    ]
                    ()
        , Test.test "deleting someone takes their card away and closes the panel" <|
            \() ->
                editingRose
                    |> step (DeletePerson "rose")
                    |> page
                    |> Expect.all
                        [ Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 14)
                        , Query.hasNot [ Selector.tag "aside" ]
                        ]
        , Test.test "the panel deletes the person and unlinks their relatives" <|
            \() ->
                page editingRose
                    |> Expect.all
                        [ button "Delete Rose Hartley" >> Event.simulate Event.click >> Event.expect (DeletePerson "rose")
                        , Query.find [ attribute "aria-label" "Remove Rose Hartley from their parents" ]
                            >> Event.simulate Event.click
                            >> Event.expect (Unlink "thomas-ellen" "rose")
                        ]
        , Test.test "unlinking redraws the lines at once" <|
            \() ->
                editingRose
                    |> step (Unlink "thomas-ellen" "rose")
                    |> page
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Query.findAll [ Selector.tag "path" ]
                    |> Query.count (Expect.equal 8)
        , Test.test "typing a name in the editor suggests people with it, but not the person being edited" <|
            \() ->
                editingRose
                    |> step (TypeLinkName "har")
                    |> page
                    |> Expect.all
                        [ linkPersonField
                            >> Query.has [ attribute "aria-expanded" "true", attribute "aria-activedescendant" "link-suggestion-albert" ]
                        , Query.findAll [ attribute "role" "option" ]
                            >> Expect.all
                                [ Query.count (Expect.equal 7)
                                , Query.first >> Query.has [ Selector.text "Albert Hartley (1894 – 1968)" ]
                                ]
                        , Query.hasNot [ Selector.text "Rose Hartley (1897 – ?)" ]
                        ]
        , Test.test "a suggestion is chosen by clicking it, or by the arrow keys and Enter" <|
            \() ->
                let
                    typed : Model
                    typed =
                        step (TypeLinkName "lindqvist") editingRose

                    keyDown : String -> Query.Single Msg -> Event Msg
                    keyDown key =
                        Event.simulate (Event.custom "keydown" (Encode.object [ ( "key", Encode.string key ) ]))
                in
                Expect.all
                    [ \() ->
                        page typed
                            |> Query.find [ Selector.id "link-suggestion-johan" ]
                            |> Event.simulate Event.click
                            |> Event.expect (ChooseLinkPerson "johan")
                    , \() ->
                        page typed
                            |> linkPersonField
                            |> keyDown "ArrowDown"
                            |> Event.expect (HighlightLinkSuggestion 1)
                    , \() ->
                        page (step (HighlightLinkSuggestion 1) typed)
                            |> linkPersonField
                            |> keyDown "Enter"
                            |> Event.expect (ChooseLinkPerson "johan")
                    ]
                    ()
        , Test.test "choosing a suggestion fills in their name and readies the link" <|
            \() ->
                editingRose
                    |> step (TypeLinkName "joh")
                    |> step (ChooseLinkPerson "johan")
                    |> page
                    |> Query.find [ Selector.tag "fieldset" ]
                    |> Expect.all
                        [ linkPersonField
                            >> Query.has [ Selector.attribute (Attr.value "Johan Lindqvist"), attribute "aria-expanded" "false" ]
                        , Query.findAll [ attribute "role" "option" ] >> Query.count (Expect.equal 0)
                        , button "Link" >> Event.simulate Event.click >> Event.expect (Link "rose" Spouse "johan")
                        ]
        , Test.test "typing again after choosing someone starts over" <|
            \() ->
                editingRose
                    |> step (ChooseLinkPerson "johan")
                    |> step (TypeLinkName "Johan Lindq")
                    |> .file
                    |> Maybe.andThen .openPanel
                    |> Maybe.map (.linkForm >> .other)
                    |> Expect.equal (Just Nothing)
        , Test.test "a name nobody has says so" <|
            \() ->
                editingRose
                    |> step (TypeLinkName "Zebedee")
                    |> page
                    |> Query.find [ attribute "role" "status" ]
                    |> Query.has [ Selector.text "Nobody in the tree has that name." ]
        , Test.test "Link is off until someone is chosen" <|
            \() ->
                page editingRose
                    |> Query.find [ Selector.tag "fieldset" ]
                    |> button "Link"
                    |> Query.has [ Selector.disabled True ]
        , Test.test "a link draws a line at once, and is one step to undo" <|
            \() ->
                let
                    linesAfter : Model -> Int
                    linesAfter model =
                        model.file |> Maybe.map (.layout >> .connectors >> List.length) |> Maybe.withDefault 0

                    unlinked : Model
                    unlinked =
                        step (Unlink "thomas-ellen" "rose") editingRose

                    linked : Model
                    linked =
                        step (Link "rose" Sibling "albert") unlinked
                in
                [ linesAfter opened, linesAfter unlinked, linesAfter linked, linesAfter (step Undo linked |> step Relayout) ]
                    |> Expect.equal [ linesAfter opened, linesAfter opened - 1, linesAfter opened, linesAfter opened - 1 ]
        , Test.test "undoing an added relative closes their panel, and the next click opens the details, not the editor" <|
            \() ->
                editingRose
                    |> step (AddRelative "rose" Spouse)
                    |> step Undo
                    |> .file
                    |> Maybe.map (\file -> ( OpenFile.selectedPerson file, isEditing file ))
                    |> Expect.equal (Just ( Nothing, False ))
        , Test.test "undoing past a focused person's arrival shows the whole tree again" <|
            \() ->
                let
                    added : Model
                    added =
                        step (AddRelative "rose" Spouse) editingRose
                in
                added.file
                    |> Maybe.andThen OpenFile.selectedPerson
                    |> Maybe.map (\newcomer -> added |> step (FocusOn newcomer Both) |> step Undo |> .file |> Maybe.andThen .focus)
                    |> Expect.equal (Just Nothing)
        , Test.test "a number field takes any text, so a half-typed number is not read as empty" <|
            \() ->
                page editingRose
                    |> Query.find [ Selector.id "detail-sources" ]
                    |> Query.has [ Selector.attribute (Attr.type_ "text"), attribute "inputmode" "numeric" ]
        , Test.test "the sex is chosen from a list" <|
            \() ->
                page editingRose
                    |> Query.find [ Selector.tag "select", Selector.containing [ Selector.text "Female" ] ]
                    |> Event.simulate (changeTo "1")
                    |> Event.expect (SetSex "rose" (Just Female))
        , Test.test "only the divorced have a divorce date" <|
            \() ->
                let
                    divorceDates : Model -> Query.Multiple Msg
                    divorceDates =
                        page >> Query.findAll [ Selector.tag "label", Selector.containing [ Selector.text "Divorce date" ] ]

                    editingAlbert : Model
                    editingAlbert =
                        opened |> step (Select "albert") |> step (Edit True)
                in
                Expect.all
                    [ divorceDates >> Query.count (Expect.equal 0)
                    , step (SetDivorced "albert-ingrid" True) >> divorceDates >> Query.count (Expect.equal 1)
                    ]
                    editingAlbert
        , Test.test "a link that cannot be made says why" <|
            \() ->
                editingRose
                    |> step (Link "rose" Parent "albert")
                    |> page
                    |> Query.find [ attribute "role" "alert" ]
                    |> Query.has [ Selector.text "Both parents are already known." ]
        , Test.test "changes are unsaved until exported, or undone" <|
            \() ->
                let
                    unsaved : Model -> Maybe Bool
                    unsaved =
                        .file >> Maybe.map .unsaved
                in
                [ opened, changed, step ExportToDevice changed, step Undo changed ]
                    |> List.map unsaved
                    |> Expect.equal [ Just False, Just True, Just False, Just False ]
        ]
