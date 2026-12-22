module FileMenuTest exposing (suite)

import Expect
import Json.Encode as Encode
import Model exposing (Dialog(..), Msg(..), OpenMenu(..))
import Page exposing (attribute, button, changed, dialog, menuItem, opened, page, step)
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    let
        press : String -> ( String, Encode.Value )
        press key =
            Event.custom "keydown" (Encode.object [ ( "key", Encode.string key ) ])
    in
    Test.describe "The File menu"
        [ Test.test "opens and closes from its button" <|
            \() ->
                [ opened, step (ShowMenu MainMenu "") opened ]
                    |> List.map (page >> Query.find [ Selector.id "file-menu-button" ] >> Event.simulate Event.click >> Event.toResult)
                    |> Expect.equal [ Ok (ShowMenu MainMenu "menu-item-new-tree…"), Ok CloseMenu ]
        , Test.test "imports with or without a tree open, and exports an open one" <|
            \() ->
                [ menuItem ImportSubmenu "This device" Model.init
                , menuItem ImportSubmenu "This device" opened
                , menuItem ExportSubmenu "This device" opened
                ]
                    |> List.map (Event.simulate Event.click >> Event.toResult)
                    |> Expect.equal (List.map Ok [ ImportFromDevice, ImportFromDevice, ExportToDevice ])
        , Test.test "closes on a choice, and does what was chosen" <|
            \() ->
                opened
                    |> step (ShowMenu MainMenu "")
                    |> step ShowTreePanel
                    |> Expect.all
                        [ .openMenu >> Expect.equal Nothing
                        , page >> Query.has [ attribute "aria-label" "About this tree" ]
                        ]
        , Test.test "is worked with the keyboard, going around at the ends" <|
            \() ->
                [ ( MainMenu, "New tree…", "ArrowDown" )
                , ( MainMenu, "New tree…", "ArrowUp" )
                , ( MainMenu, "About this tree", "ArrowDown" )
                , ( MainMenu, "New tree…", "End" )
                , ( MainMenu, "Import from", "ArrowRight" )
                , ( ImportSubmenu, "This device", "ArrowLeft" )
                , ( ImportSubmenu, "This device", "Escape" )
                , ( MainMenu, "Import from", "Escape" )
                ]
                    |> List.map (\( menu, label, key ) -> menuItem menu label opened |> Event.simulate (press key) |> Event.toResult)
                    |> Expect.equal
                        (List.map Ok
                            [ ShowMenu MainMenu "menu-item-import-from"
                            , ShowMenu MainMenu "menu-item-about-this-tree"
                            , ShowMenu MainMenu "menu-item-new-tree…"
                            , ShowMenu MainMenu "menu-item-about-this-tree"
                            , ShowMenu ImportSubmenu "menu-item-this-device"
                            , ShowMenu MainMenu "menu-item-import-from"
                            , ShowMenu MainMenu "menu-item-import-from"
                            , CloseMenu
                            ]
                        )
        , Test.test "does not open what is off when the pointer passes over it" <|
            \() ->
                menuItem MainMenu "Export to" Model.init
                    |> Event.simulate (Event.custom "mouseenter" (Encode.object []))
                    |> Event.toResult
                    |> Expect.err
        , Test.test "the arrow keys pass over what is off" <|
            \() ->
                menuItem MainMenu "Import from" Model.init
                    |> Event.simulate (press "ArrowDown")
                    |> Event.expect (ShowMenu MainMenu "menu-item-new-tree…")
        , Test.test "asks before a new tree replaces unsaved changes, and only then" <|
            \() ->
                Expect.all
                    [ \() -> step NewTree changed |> .openDialog |> Expect.equal (Just ConfirmNewTree)
                    , \() -> step NewTree changed |> Model.sessionOf |> Expect.equal (Model.sessionOf changed)
                    , \() -> step NewTree changed |> dialog |> button "Start a new tree" |> Event.simulate Event.click |> Event.expect StartNewTree
                    , \() -> step NewTree changed |> step StartNewTree |> .openDialog |> Expect.equal Nothing
                    , \() -> step NewTree opened |> page |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 1)
                    ]
                    ()
        ]
