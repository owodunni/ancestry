module GoogleDriveTest exposing (suite)

import Drive
import Expect
import Html.Attributes as Attr
import Model exposing (Dialog(..), Model, Msg(..))
import Page exposing (alert, button, changed, dialog, opened, page, step)
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    let
        withDrive : Model -> Model
        withDrive model =
            { model | driveStatus = Drive.Idle }

        sending : Model
        sending =
            withDrive changed |> step ExportToDrive |> step SignedInToDrive

        saved : { name : String, link : String }
        saved =
            { name = "hartley.gdz", link = "https://drive.example/hartley" }

        unsaved : Model -> Maybe Bool
        unsaved =
            .file >> Maybe.map .unsaved

        driveButton : Dialog -> Model -> Query.Single Msg
        driveButton place =
            step (OpenDialog place) >> dialog >> button "Google Drive"
    in
    Test.describe "Google Drive"
        [ Test.test "is a place to import from and to export to" <|
            \() ->
                [ ImportFrom, ExportTo ]
                    |> List.map (\place -> driveButton place (withDrive opened) |> Event.simulate Event.click |> Event.toResult)
                    |> Expect.equal [ Ok ImportFromDrive, Ok ExportToDrive ]
        , Test.test "is off, and says why, on a site without keys for it" <|
            \() ->
                driveButton ImportFrom opened
                    |> Query.has [ Selector.disabled True, Selector.text "Not set up on this site" ]
        , Test.test "does one thing at a time" <|
            \() ->
                [ step ImportFromDrive (withDrive opened), sending ]
                    |> List.map (driveButton ExportTo >> Query.has [ Selector.disabled True ])
                    |> List.map (\expectation () -> expectation)
                    |> (\expectations -> Expect.all expectations ())
        , Test.test "has the changes saved only once they have arrived" <|
            \() ->
                [ changed, sending, step (ExportedToDrive saved) sending ]
                    |> List.map unsaved
                    |> Expect.equal [ Just True, Just True, Just False ]
        , Test.test "leaves changes made on the way there unsaved" <|
            \() ->
                sending
                    |> step (SetFeatured "rose" True)
                    |> step (ExportedToDrive saved)
                    |> unsaved
                    |> Expect.equal (Just True)
        , Test.test "does not mark another tree, opened meanwhile, as saved" <|
            \() ->
                sending
                    |> step StartNewTree
                    |> step (ExportedToDrive saved)
                    |> unsaved
                    |> Expect.equal (Just True)
        , Test.test "says where the file went, until dismissed" <|
            \() ->
                let
                    arrived : Model
                    arrived =
                        step (ExportedToDrive saved) sending
                in
                Expect.all
                    [ \() -> page arrived |> Query.find [ Selector.tag "a" ] |> Query.has [ Selector.text saved.name, Selector.attribute (Attr.href saved.link) ]
                    , \() -> step DismissDriveStatus arrived |> .driveStatus |> Expect.equal Drive.Idle
                    ]
                    ()
        , Test.test "says what went wrong and keeps the changes unsaved" <|
            \() ->
                let
                    failed : Model
                    failed =
                        step (DriveStopped (Drive.Failed "Google Drive could not be reached.")) sending
                in
                Expect.all
                    [ \() -> alert failed |> Query.has [ Selector.text "Google Drive could not be reached." ]
                    , \() -> unsaved failed |> Expect.equal (Just True)
                    ]
                    ()
        , Test.test "says nothing when the person changed their mind" <|
            \() ->
                step ImportFromDrive (withDrive opened)
                    |> step (DriveStopped Drive.Idle)
                    |> .driveStatus
                    |> Expect.equal Drive.Idle
        ]
