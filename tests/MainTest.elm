module MainTest exposing (suite)

import Branch exposing (Branch(..))
import Camera
import Check
import Dict
import Document exposing (Relative(..))
import Expect exposing (Expectation)
import Format.GedcomWriter as GedcomWriter
import Fuzz
import Html.Attributes as Attr
import Json.Encode as Encode
import Main
import Media
import Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..))
import OpenFile exposing (Focus, LayoutStyle(..))
import Page exposing (alert, attribute, button, cameraOf, card, cardIds, changed, copyOf, dialog, hartleyGedcom, isEditing, labelledButton, menuItem, opened, origin, page, pullSheet, reload, roomLink, sheetState, sidePanel, startWith, step, zoomOf)
import Sample
import Sheet
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import Time
import Tree exposing (Lineage(..))
import TreeLayout exposing (Shape(..), StubAction(..))


suite : Test
suite =
    Test.describe "Main"
        [ Test.test "nothing is open at first: an outlined card in place of a tree, and nothing to export" <|
            \() ->
                page Model.init
                    |> Expect.all
                        [ Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "Ancestry" ]
                        , Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 0)
                        , Query.find [ Selector.class "card-placeholder" ] >> Query.has [ Selector.text "John Doe", Selector.text "+ Start a new tree" ]
                        , (\_ -> menuItem MainMenu "Export to" Model.init) >> Query.has [ Selector.disabled True ]
                        ]
        , Test.test "choosing the outlined card starts a new tree" <|
            \() ->
                page Model.init
                    |> Query.find [ Selector.class "card-placeholder" ]
                    |> Event.simulate Event.click
                    |> Event.expect StartNewTree
        , Test.test "a new tree starts with one person, open for editing, and unsaved" <|
            \() ->
                let
                    started : Model
                    started =
                        step StartNewTree Model.init
                in
                Expect.all
                    [ page >> Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 1)
                    , page >> Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "Our family" ]
                    , .file >> Maybe.map (\file -> ( isEditing file, OpenFile.selectedPerson file /= Nothing, file.unsaved )) >> Expect.equal (Just ( True, True, True ))
                    ]
                    started
        , Test.test "after a reload, the tree carries on as it was left, unsaved changes and all" <|
            \() ->
                let
                    reloaded : Model
                    reloaded =
                        reload changed
                in
                Expect.all
                    [ \_ -> Model.sessionOf reloaded |> Expect.equal (Model.sessionOf changed)
                    , \_ -> reloaded.file |> Maybe.map .unsaved |> Expect.equal (Just True)
                    , \_ -> reload opened |> .file |> Maybe.map .unsaved |> Expect.equal (Just False)
                    , \_ -> startWith Nothing |> .file |> Expect.equal Nothing
                    , \_ -> page reloaded |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 16)
                    ]
                    ()
        , Test.test "a stored tree that cannot be opened is offered to download, until the next tree opened replaces it" <|
            \() ->
                let
                    unopened : Model
                    unopened =
                        startWith (Just "not a session")
                in
                Expect.all
                    [ \_ -> unopened.file |> Expect.equal Nothing
                    , \_ -> alert unopened |> Query.has [ Selector.text "could not be opened", Selector.text "replaces it" ]
                    , \_ -> alert unopened |> button "Download" |> Event.simulate Event.click |> Event.expect DownloadUnopenedSession
                    , \_ -> alert unopened |> button "Dismiss" |> Event.simulate Event.click |> Event.expect DismissUnopenedSession
                    , \_ -> step DismissUnopenedSession unopened |> .unopenedSession |> Expect.equal Nothing
                    , \_ -> step StartNewTree unopened |> .unopenedSession |> Expect.equal Nothing
                    , \_ -> step (Read "notes.txt" "hello") unopened |> .unopenedSession |> Maybe.map .text |> Expect.equal (Just "not a session")
                    ]
                    ()
        , Test.test "a stored tree from a newer version says to reload for it" <|
            \() ->
                startWith (Just "{ \"version\": 99 }")
                    |> alert
                    |> Query.has [ Selector.text "newer version of Ancestry. Reload the page" ]
        , Test.test "undoing the first person leaves an empty tree whose outlined card adds one" <|
            \() ->
                step StartNewTree Model.init
                    |> step Undo
                    |> step Relayout
                    |> page
                    |> Query.find [ Selector.class "card-placeholder" ]
                    |> Expect.all
                        [ Query.has [ Selector.text "+ Add the first person" ]
                        , Event.simulate Event.click >> Event.expect AddPerson
                        ]
        , Test.test "the toolbar adds someone with no relatives yet, showing the whole tree to make room" <|
            \() ->
                let
                    added : Model
                    added =
                        opened |> step (FocusOn "margaret" Ancestors) |> step AddPerson
                in
                Expect.all
                    [ \_ -> page opened |> labelledButton "Add person" |> Event.simulate Event.click |> Event.expect AddPerson
                    , \_ -> page added |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 16)
                    , \_ -> added.file |> Maybe.map (\file -> ( file.focus, isEditing file )) |> Expect.equal (Just ( Nothing, True ))
                    ]
                    ()
        , Test.test "on a phone the header folds its buttons into a menu, which leads on to the places to import from" <|
            \() ->
                let
                    menuOpen : Model
                    menuOpen =
                        step (OpenDialog FileMenu) opened
                in
                Expect.all
                    [ \() -> page opened |> Query.find [ Selector.tag "nav" ] |> Query.has [ Selector.class "max-md:hidden" ]
                    , \() -> page opened |> labelledButton "Menu" |> Event.simulate Event.click |> Event.expect (OpenDialog FileMenu)
                    , \() -> dialog menuOpen |> button "New…" |> Event.simulate Event.click |> Event.expect NewTree
                    , \() -> dialog menuOpen |> button "Import…" |> Event.simulate Event.click |> Event.expect (OpenDialog ImportFrom)
                    , \() -> dialog menuOpen |> button "Export…" |> Event.simulate Event.click |> Event.expect (OpenDialog ExportTo)
                    , \() -> dialog (step (OpenDialog ImportFrom) menuOpen) |> Query.has [ Selector.text "Import from" ]
                    ]
                    ()
        , Test.test "a dialog closes by its button, the backdrop or the browser, but not by a click inside it" <|
            \() ->
                let
                    importing : Query.Single Msg
                    importing =
                        dialog (step (OpenDialog ImportFrom) opened)

                    clickOn : String -> ( String, Encode.Value )
                    clickOn id =
                        Event.custom "click" (Encode.object [ ( "target", Encode.object [ ( "id", Encode.string id ) ] ) ])
                in
                Expect.all
                    [ \() ->
                        importing
                            |> Query.find [ Selector.tag "button", attribute "aria-label" "Close", Selector.class "max-md:hidden" ]
                            |> Event.simulate Event.click
                            |> Event.expect CloseDialog
                    , \() -> importing |> Event.simulate (clickOn "dialog") |> Event.expect CloseDialog
                    , \() -> importing |> Event.simulate (Event.custom "close" (Encode.object [])) |> Event.expect CloseDialog
                    , \() -> importing |> Event.simulate (clickOn "dialog-title") |> Event.toResult |> Expect.err
                    , \() -> [ ImportFromDevice, ImportFromDrive, ExportToDevice, ExportToDrive, CloseDialog ] |> List.map (\msg -> (opened |> step (OpenDialog ImportFrom) |> step msg).openDialog) |> Expect.equal (List.repeat 5 Nothing)
                    ]
                    ()
        , Test.test "pulling a dialog down closes it and leaves the panel under it open" <|
            \() ->
                opened
                    |> step (Select "rose")
                    |> step (OpenDialog FileMenu)
                    |> step (SheetMsg (Sheet.Grab 500))
                    |> step (SheetMsg (Sheet.PullTo 600))
                    |> step (SheetMsg Sheet.LetGo)
                    |> Expect.all
                        [ .openDialog >> Expect.equal Nothing
                        , .file >> Maybe.andThen OpenFile.selectedPerson >> Expect.equal (Just "rose")
                        ]
        , Test.test "a dialog pulled down leaves the panel under it where it is" <|
            \() ->
                let
                    pulled : Query.Single Msg
                    pulled =
                        opened
                            |> step (Select "rose")
                            |> step (OpenDialog FileMenu)
                            |> step (SheetMsg (Sheet.Grab 500))
                            |> step (SheetMsg (Sheet.PullTo 540))
                            |> page
                in
                Expect.all
                    [ Query.find [ Selector.tag "dialog" ] >> Query.has [ Selector.style "transform" "translateY(40px)" ]
                    , Query.find [ Selector.tag "aside" ] >> Query.hasNot [ Selector.style "transform" "translateY(40px)" ]
                    ]
                    pulled
        , Test.test "the page accepts files dragged onto it" <|
            \() ->
                page Model.init
                    |> Event.simulate (Event.custom "dragover" (Encode.object []))
                    |> Event.expectPreventDefault
        , Test.test "a tree opens with nobody selected" <|
            \() ->
                page opened
                    |> Query.hasNot [ Selector.tag "aside" ]
        , Test.test "a file that is not a tree says why and keeps the open tree" <|
            \() ->
                opened
                    |> step (Read "notes.txt" "hello")
                    |> page
                    |> Expect.all
                        [ Query.find [ attribute "role" "alert" ]
                            >> Query.has [ Selector.text "notes.txt: This is not a GEDCOM file: it does not start with a header." ]
                        , Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "The Hartley family" ]
                        ]
        , Test.test "a new tree started from the dialog focuses its first name only once the dialog has closed" <|
            \() ->
                let
                    started : Model
                    started =
                        changed |> step NewTree |> step StartNewTree
                in
                Expect.all
                    [ \() -> started.focusOnceDialogCloses |> Expect.equal (Just "detail-given-names")
                    , \() -> started |> step DialogClosed |> .focusOnceDialogCloses |> Expect.equal Nothing
                    , \() -> step StartNewTree Model.init |> .focusOnceDialogCloses |> Expect.equal Nothing
                    ]
                    ()
        , Test.test "asks before an imported tree replaces unsaved changes, and only then" <|
            \() ->
                let
                    importOther : Model -> Model
                    importOther =
                        step (Read "other.ged" (GedcomWriter.encode (Time.millisToPosix 0) (Document.toTree (Document.empty "Another family"))))

                    treeName : Model -> Maybe String
                    treeName =
                        .file >> Maybe.map (.tree >> .name)
                in
                Expect.all
                    [ \() -> importOther opened |> treeName |> Expect.equal (Just "Another family")
                    , \() -> importOther changed |> Model.sessionOf |> Expect.equal (Model.sessionOf changed)
                    , \() -> importOther changed |> step CloseDialog |> Model.sessionOf |> Expect.equal (Model.sessionOf changed)
                    , \() ->
                        importOther changed
                            |> dialog
                            |> Expect.all
                                [ Query.has [ Selector.text "Open other.ged?" ]
                                , button "Open it" >> Event.simulate Event.click >> Event.expect (OpenImported "other.ged" ( Document.empty "Another family", Media.empty ))
                                ]
                    , \() ->
                        importOther changed
                            |> step (OpenImported "other.ged" ( Document.empty "Another family", Media.empty ))
                            |> Expect.all [ treeName >> Expect.equal (Just "Another family"), .openDialog >> Expect.equal Nothing ]
                    , \() -> changed |> step (Read "notes.txt" "hello") |> .openDialog |> Expect.equal Nothing
                    ]
                    ()
        , Test.test "our JSON is not a file to open" <|
            \() ->
                Model.init
                    |> step (Read "hartley.json" "{ \"format\": \"ancestry\" }")
                    |> .file
                    |> Expect.equal Nothing
        , Test.test "importing a good file clears the last import error" <|
            \() ->
                Model.init
                    |> step (Read "notes.txt" "hello")
                    |> step (Read "hartley.ged" hartleyGedcom)
                    |> .importError
                    |> Expect.equal Nothing
        , Test.test "a GEDCOM file opens" <|
            \() ->
                Model.init
                    |> step (Read "trad.ged" "0 HEAD\n1 FILE trad.ged\n0 @1@ INDI\n1 NAME Ann /Moss/\n0 TRLR")
                    |> page
                    |> Query.find [ Selector.tag "h1" ]
                    |> Query.has [ Selector.text "trad" ]
        , Test.test "the page is titled after the tree" <|
            \() ->
                page opened
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.each (Query.has [ Selector.text "The Hartley family" ])
                        ]
        , Test.test "everyone gets a card" <|
            \() ->
                page opened
                    |> Query.findAll [ Selector.class "card" ]
                    |> Query.count (Expect.equal 15)
        , Test.test "cards are sized by what is known" <|
            \() ->
                page opened
                    |> Expect.all
                        [ card "Johan" >> Query.has [ Selector.class "card--full" ]
                        , card "Thomas" >> Query.has [ Selector.class "card--middle" ]
                        , card "Rose" >> Query.has [ Selector.class "card--sparse" ]
                        , card "William" >> Query.has [ Selector.class "card--featured" ]
                        ]
        , Test.test "clicking a card selects that person" <|
            \() ->
                page opened
                    |> card "Rose"
                    |> Event.simulate Event.click
                    |> Event.expect (Select "rose")
        , Test.test "the panel shows the selected person" <|
            \() ->
                page (step (Select "rose") opened)
                    |> Query.findAll [ Selector.tag "h2" ]
                    |> Query.each (Query.has [ Selector.text "Rose Hartley" ])
        , Test.test "the feature checkbox features the selected person" <|
            \() ->
                page (step (Select "rose") opened)
                    |> Query.find [ Selector.tag "input" ]
                    |> Event.simulate (Event.check True)
                    |> Event.expect (SetFeatured "rose" True)
        , Test.test "undo and redo are off until there is something to undo or redo" <|
            \() ->
                page opened
                    |> Expect.all
                        [ labelledButton "Undo" >> Query.has [ Selector.disabled True ]
                        , labelledButton "Redo" >> Query.has [ Selector.disabled True ]
                        ]
        , Test.test "the toolbar over the chart adds a person, undoes, redoes, switches layout and zooms" <|
            \() ->
                page opened
                    |> Query.find [ Selector.id "chart-toolbar" ]
                    |> Query.findAll [ Selector.tag "button" ]
                    |> Expect.all
                        (List.indexedMap (\index label -> Query.index index >> Query.has [ attribute "aria-label" label ])
                            [ "Add person", "Undo", "Redo", "Rows by birth year", "Hourglass (prototype)", "Sideways hourglass (prototype)", "Packed staircase (prototype)", "Zoom out", "Zoom in" ]
                        )
        , Test.test "the toolbar undoes the last change" <|
            \() ->
                page (step (SetFeatured "rose" True) opened)
                    |> labelledButton "Undo"
                    |> Event.simulate Event.click
                    |> Event.expect Undo
        , Test.test "undo takes the change back, and redo puts it back again" <|
            \() ->
                let
                    undone : Model
                    undone =
                        opened |> step (SetFeatured "rose" True) |> step Undo
                in
                [ undone, step Redo undone ]
                    |> List.map (.file >> Maybe.map (.tree >> Sample.featured))
                    |> Expect.equal [ Just [ "lily", "william" ], Just [ "lily", "rose", "william" ] ]
        , Test.test "a featured person gets a featured card" <|
            \() ->
                page (step (SetFeatured "rose" True) opened)
                    |> card "Rose"
                    |> Query.has [ Selector.class "card--featured" ]
        , Test.test "lines are drawn as one SVG path per child, with none for couples whose cards are joined" <|
            \() ->
                page opened
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Query.findAll [ Selector.tag "path" ]
                    |> Query.count (Expect.equal 9)
        , Test.test "each family's lines share a colour, numbered in reading order" <|
            \() ->
                let
                    colourAndLines : ( String, Int ) -> Query.Single Msg -> Expectation
                    colourAndLines ( colour, lines ) =
                        Query.findAll [ Selector.tag "path", Selector.class colour ] >> Query.count (Expect.equal lines)

                    thomasAndEllen : ( String, Int )
                    thomasAndEllen =
                        ( "line-1", 3 )

                    johanAndMaria : ( String, Int )
                    johanAndMaria =
                        ( "line-2", 1 )

                    albertAndIngrid : ( String, Int )
                    albertAndIngrid =
                        ( "line-3", 2 )

                    margaretAndRaymond : ( String, Int )
                    margaretAndRaymond =
                        ( "line-4", 2 )

                    graceAndDavid : ( String, Int )
                    graceAndDavid =
                        ( "line-5", 1 )
                in
                page opened
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Expect.all (List.map colourAndLines [ thomasAndEllen, johanAndMaria, albertAndIngrid, margaretAndRaymond, graceAndDavid, ( "line-6", 0 ) ])
        , Test.test "clicking the open person again closes the panel" <|
            \() ->
                opened
                    |> step (Select "rose")
                    |> step (Select "rose")
                    |> page
                    |> Query.hasNot [ Selector.tag "aside" ]
        , Test.test "clicking someone else while the panel is open shows them instead" <|
            \() ->
                opened
                    |> step (Select "rose")
                    |> step (Select "thomas")
                    |> .file
                    |> Maybe.andThen OpenFile.selectedPerson
                    |> Expect.equal (Just "thomas")
        , Test.test "on a phone someone's sheet first peeks up with only their name" <|
            \() ->
                Expect.all
                    [ step (Select "rose") >> sidePanel >> Query.has [ Selector.class "sheet--peeking", Selector.text "Rose Hartley" ]
                    , step (Select "rose") >> sidePanel >> labelledButton "Show details" >> Query.has [ Selector.tag "button" ]
                    , step (Select "rose") >> step (SheetMsg Sheet.TapHandle) >> sidePanel >> Query.hasNot [ Selector.class "sheet--peeking" ]
                    , step (Select "rose") >> step (Edit True) >> sidePanel >> Query.hasNot [ Selector.class "sheet--peeking" ]
                    , step ToggleTreePanel >> sidePanel >> Query.hasNot [ Selector.class "sheet--peeking" ]
                    ]
                    opened
        , Test.fuzz (Fuzz.floatRange -300 300) "a peeking sheet is raised by pulling it up and closed by pulling it down, and a shorter pull springs back" <|
            \pulledBy ->
                opened
                    |> step (Select "rose")
                    |> pullSheet pulledBy
                    |> sheetState
                    |> Expect.equal
                        (if pulledBy <= -30 then
                            Just ( "rose", True )

                         else if pulledBy >= 30 then
                            Nothing

                         else
                            Just ( "rose", False )
                        )
        , Test.fuzz (Fuzz.floatRange -300 300) "a raised sheet is lowered by pulling it down, and a shorter pull springs back" <|
            \pulledBy ->
                opened
                    |> step (Select "rose")
                    |> step (SheetMsg Sheet.TapHandle)
                    |> pullSheet pulledBy
                    |> sheetState
                    |> Expect.equal (Just ( "rose", pulledBy < 80 ))
        , Test.test "tapping the sheet's handle raises and lowers it, but the click that ends a pull does not" <|
            \() ->
                [ [ SheetMsg Sheet.TapHandle ]
                , [ SheetMsg Sheet.TapHandle, SheetMsg Sheet.TapHandle ]
                , [ SheetMsg (Sheet.Grab 500), SheetMsg (Sheet.PullTo 480), SheetMsg Sheet.LetGo, SheetMsg Sheet.TapHandle ]
                , [ SheetMsg (Sheet.Grab 500), SheetMsg (Sheet.PullTo 400), SheetMsg Sheet.LetGo, SheetMsg Sheet.TapHandle ]
                , [ SheetMsg Sheet.TapHandle, SheetMsg (Sheet.Grab 500), SheetMsg (Sheet.PullTo 600), SheetMsg Sheet.LetGo, SheetMsg Sheet.TapHandle ]
                ]
                    |> List.map (List.foldl step (step (Select "rose") opened) >> sheetState)
                    |> Expect.equal [ Just ( "rose", True ), Just ( "rose", False ), Just ( "rose", False ), Just ( "rose", True ), Just ( "rose", False ) ]
        , Test.test "pulling down the editor stops editing, and pulling down the tree's details closes them" <|
            \() ->
                [ opened |> step (Select "rose") |> step (Edit True), step ToggleTreePanel opened ]
                    |> List.map (pullSheet 100 >> .file >> Maybe.map (\file -> ( file.openPanel /= Nothing, isEditing file )))
                    |> Expect.equal [ Just ( True, False ), Just ( False, False ) ]
        , Test.test "choosing someone else from raised details keeps them raised, but details once closed peek again" <|
            \() ->
                let
                    raised : Model
                    raised =
                        opened |> step (Select "rose") |> step (SheetMsg Sheet.TapHandle)
                in
                [ raised |> step (Select "thomas"), raised |> step (Select "rose") |> step (Select "rose") ]
                    |> List.map sheetState
                    |> Expect.equal [ Just ( "thomas", True ), Just ( "rose", False ) ]
        , Test.test "selecting someone fades everyone off their direct line" <|
            \() ->
                page (step (Select "margaret") opened)
                    |> Expect.all
                        [ card "Albert" >> Query.hasNot [ Selector.class "is-faded" ]
                        , card "Lily" >> Query.hasNot [ Selector.class "is-faded" ]
                        , card "Rose" >> Query.has [ Selector.class "is-faded" ]
                        , card "Raymond" >> Query.has [ Selector.class "is-faded" ]
                        ]
        , Test.test "with nobody selected nothing is faded" <|
            \() ->
                page opened
                    |> Query.findAll [ Selector.class "is-faded" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "the panel focuses the chart on the person's ancestors" <|
            \() ->
                page (step (Select "margaret") opened)
                    |> Query.find [ Selector.tag "aside" ]
                    |> button "Ancestors"
                    |> Event.simulate Event.click
                    |> Event.expect (FocusOn "margaret" Ancestors)
        , Test.test "focusing lays out only that part of the tree, until the whole tree is shown again" <|
            \() ->
                let
                    cardCount : Model -> Int
                    cardCount =
                        .file >> Maybe.map (.layout >> .boxes >> Dict.size) >> Maybe.withDefault 0

                    focused : Model
                    focused =
                        step (FocusOn "margaret" Descendants) opened
                in
                [ cardCount opened, cardCount focused, cardCount (step ShowWholeTree focused) ]
                    |> Expect.equal [ 15, 6, 15 ]
        , Test.test "a focused chart says whose it is and shows the whole tree again" <|
            \() ->
                page (step (FocusOn "margaret" Descendants) opened)
                    |> Expect.all
                        [ Query.has [ Selector.text "Margaret Okafor’s descendants" ]
                        , button "Show whole tree" >> Event.simulate Event.click >> Event.expect ShowWholeTree
                        ]
        , Test.test "a minus hides a couple's descendants and says how many, until its plus shows them again" <|
            \() ->
                let
                    pruned : Model
                    pruned =
                        step (ToggleBranch (DescendantsOf "margaret-raymond")) opened
                in
                Expect.all
                    [ \_ -> page opened |> labelledButton "Hide descendants of Margaret and Raymond" |> Event.simulate Event.click |> Event.expect (ToggleBranch (DescendantsOf "margaret-raymond"))
                    , \_ -> pruned |> cardIds |> List.filter (\id -> List.member id [ "grace", "samuel", "david", "lily", "raymond" ]) |> Expect.equal [ "raymond" ]
                    , \_ -> page pruned |> Query.has [ Selector.text "4 hidden" ]
                    , \_ -> page pruned |> labelledButton "Show descendants of Margaret and Raymond" |> Event.simulate Event.click |> Event.expect (ToggleBranch (DescendantsOf "margaret-raymond"))
                    , \_ -> pruned |> step (ToggleBranch (DescendantsOf "margaret-raymond")) |> cardIds |> Expect.equal (cardIds opened)
                    , \_ -> pruned |> step ShowWholeTree |> cardIds |> Expect.equal (cardIds opened)
                    ]
                    ()
        , Test.test "the hourglass prototypes fold side branches into chips that unfold them" <|
            \() ->
                let
                    count : Model -> Int
                    count =
                        cardIds >> List.length

                    hourglass : Model
                    hourglass =
                        step (UseLayout (Hourglass Downwards)) opened
                in
                Expect.all
                    [ \_ -> page opened |> labelledButton "Hourglass (prototype)" |> Event.simulate Event.click |> Event.expect (UseLayout (Hourglass Downwards))
                    , \_ -> [ count hourglass, count (step (StubClicked (Unfold "thomas-ellen" 2)) hourglass) ] |> Expect.equal [ 11, 13 ]
                    , \_ -> page hourglass |> labelledButton "Show 2 more" |> Event.simulate Event.click |> Event.expect (StubClicked (Unfold "thomas-ellen" 2))
                    , \_ -> hourglass |> step (UseLayout (Hourglass Sideways)) |> count |> Expect.equal 11
                    , \_ -> hourglass |> step (UseLayout Rows) |> count |> Expect.equal 15
                    , \_ -> page opened |> labelledButton "Packed staircase (prototype)" |> Event.simulate Event.click |> Event.expect (UseLayout (Hourglass PackedStaircase))
                    , \_ -> hourglass |> step (UseLayout (Hourglass PackedStaircase)) |> count |> Expect.equal 15
                    ]
                    ()
        , Test.test "in the packed staircase, the minus and plus fold branches without cutting the centre away" <|
            \() ->
                let
                    staircase : Model
                    staircase =
                        opened |> step (UseLayout (Hourglass PackedStaircase))

                    aroundSamuel : Model
                    aroundSamuel =
                        staircase |> step (CentreHourglassOn "samuel")

                    toggles : Model -> List Branch
                    toggles =
                        .file >> Maybe.map (.branchToggles >> List.map .branch) >> Maybe.withDefault []

                    pruned : Model
                    pruned =
                        aroundSamuel |> step (ToggleBranch (AncestorsOf "albert"))
                in
                Expect.all
                    [ \_ -> staircase.file |> Maybe.andThen .hourglassCentre |> Expect.equal (Just "lily")
                    , \_ ->
                        [ AncestorsOf "margaret", DescendantsOf "grace-david", AncestorsOf "grace" ]
                            |> List.map (\branch -> List.member branch (toggles aroundSamuel))
                            |> Expect.equal [ True, True, False ]
                    , \_ -> page aroundSamuel |> labelledButton "Hide ancestors of Albert" |> Event.simulate Event.click |> Event.expect (ToggleBranch (AncestorsOf "albert"))
                    , \_ -> pruned |> cardIds |> List.filter (\id -> List.member id [ "samuel", "thomas", "ellen" ]) |> Expect.equal [ "samuel" ]
                    , \_ -> page pruned |> labelledButton "Show ancestors of Albert" |> Event.simulate Event.click |> Event.expect (ToggleBranch (AncestorsOf "albert"))
                    ]
                    ()
        , Test.test "in an hourglass, the panel centres it on someone else or folds what was unfolded" <|
            \() ->
                let
                    showingThomas : Model
                    showingThomas =
                        step (UseLayout (Hourglass Downwards)) opened |> step (Select "thomas")
                in
                Expect.all
                    [ \_ -> page showingThomas |> button "Centre the hourglass here" |> Event.simulate Event.click |> Event.expect (CentreHourglassOn "thomas")
                    , \_ -> showingThomas |> step (CentreHourglassOn "thomas") |> cardIds |> List.member "william" |> Expect.equal True
                    , \_ -> showingThomas |> step (StubClicked (Unfold "thomas-ellen" 2)) |> step FoldSideBranches |> cardIds |> List.length |> Expect.equal 11
                    ]
                    ()
        , Test.test "hiding a branch keeps the couple it hangs from where it is on the screen" <|
            \() ->
                let
                    onScreen : Model -> Maybe Camera.Point
                    onScreen model =
                        Maybe.map2 Check.chartToView
                            (cameraOf model)
                            (model.file |> Maybe.andThen (.layout >> .boxes >> Dict.get "grace") |> Maybe.map (\box -> { x = box.x, y = box.y }))

                    zoomed : Model
                    zoomed =
                        step (StepZoomAround 0.5 origin) opened
                in
                step (ToggleBranch (AncestorsOf "grace")) zoomed
                    |> Expect.all
                        [ onScreen >> Expect.equal (onScreen zoomed)
                        , cardIds >> Expect.equal [ "david", "grace", "lily" ]
                        ]
        , Test.test "choosing someone hidden, or adding someone there, shows their branch again" <|
            \() ->
                let
                    pruned : Model
                    pruned =
                        opened
                            |> step (ToggleBranch (AncestorsOf "ingrid"))
                            |> step (ToggleBranch (DescendantsOf "margaret-raymond"))

                    count : Model -> Int
                    count =
                        cardIds >> List.length
                in
                [ pruned, step (Select "lily") pruned, step (AddRelative "margaret" (ChildIn "margaret-raymond")) pruned ]
                    |> List.map count
                    |> Expect.equal [ 15 - 2 - 4, 15 - 2, 15 - 2 + 1 ]
        , Test.test "choosing or adding someone outside the focus shows the whole tree but for what else is hidden" <|
            \() ->
                let
                    focused : Model
                    focused =
                        opened
                            |> step (FocusOn "margaret" Ancestors)
                            |> step (ToggleBranch (AncestorsOf "albert"))

                    withoutAlbertsAncestors : Model
                    withoutAlbertsAncestors =
                        opened |> step (ToggleBranch (AncestorsOf "albert"))

                    focusAndCards : Model -> ( Maybe Focus, Int )
                    focusAndCards model =
                        ( model.file |> Maybe.andThen .focus, List.length (cardIds model) )
                in
                Expect.all
                    [ \_ -> focused |> step (Select "samuel") |> focusAndCards |> Expect.equal (focusAndCards withoutAlbertsAncestors)
                    , \_ -> focused |> step (AddRelative "margaret" (ChildIn "margaret-raymond")) |> focusAndCards |> Expect.equal (focusAndCards withoutAlbertsAncestors |> Tuple.mapSecond ((+) 1))
                    , \_ -> focused |> step (Select "albert") |> focusAndCards |> Expect.equal (focusAndCards focused)
                    ]
                    ()
        , Test.test "the header counts the generations of the whole tree, whatever is shown of it" <|
            \() ->
                [ opened, step (FocusOn "margaret" Ancestors) opened, step (ToggleBranch (DescendantsOf "margaret-raymond")) opened ]
                    |> List.map (page >> Query.has [ Selector.text "5 generations · " ])
                    |> List.map always
                    |> (\checks -> Expect.all checks ())
        , Test.test "a focus on someone unnamed says so" <|
            \() ->
                let
                    unnamed : Model
                    unnamed =
                        opened |> step (AddRelative "margaret" Spouse)
                in
                unnamed.file
                    |> Maybe.andThen OpenFile.selectedPerson
                    |> Maybe.map (\id -> unnamed |> step (FocusOn id Ancestors) |> page |> Query.has [ Selector.text "Unnamed’s ancestors" ])
                    |> Maybe.withDefault (Expect.fail "nobody was added")
        , Test.test "hiding the branch with the selected person closes their panel" <|
            \() ->
                opened
                    |> step (Select "lily")
                    |> step (ToggleBranch (DescendantsOf "margaret-raymond"))
                    |> .file
                    |> Maybe.andThen OpenFile.selectedPerson
                    |> Expect.equal Nothing
        , Test.test "the panel lists the details but not photo or story" <|
            \() ->
                page (step (Select "johan") opened)
                    |> Query.find [ Selector.tag "dl" ]
                    |> Expect.all
                        [ Query.has [ Selector.text "Birthplace" ]
                        , Query.hasNot [ Selector.text "Photo" ]
                        , Query.hasNot [ Selector.text "Story" ]
                        ]
        , Test.test "the panel has no what-we-know header or feature hint" <|
            \() ->
                page (step (Select "william") opened)
                    |> Query.find [ Selector.tag "aside" ]
                    |> Expect.all
                        [ Query.hasNot [ Selector.text "What we know" ]
                        , Query.hasNot [ Selector.text "Featured people get" ]
                        ]
        , Test.test "there is no legend bar" <|
            \() ->
                page opened
                    |> Query.findAll [ Selector.tag "footer" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a photo is shown from its URL" <|
            \() ->
                page opened
                    |> card "Johan"
                    |> Query.find [ Selector.tag "img" ]
                    |> Query.has [ Selector.attribute (Attr.src "photos/silhouette.svg") ]
        , Test.test "cards carry no fact dots" <|
            \() ->
                page opened
                    |> Query.findAll [ Selector.class "dot" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "surnames are coloured from the theme" <|
            \() ->
                page opened
                    |> card "Lily"
                    |> Query.has [ Selector.class "text-surname-2" ]
        , Test.test "featuring someone changes their card at once, then makes room for it" <|
            \() ->
                let
                    roseWidth : Model -> Maybe Float
                    roseWidth =
                        .file >> Maybe.andThen (\file -> Dict.get "rose" file.layout.boxes) >> Maybe.map .width

                    featured : Model
                    featured =
                        step (SetFeatured "rose" True) opened
                in
                [ roseWidth opened, roseWidth featured, roseWidth (step Relayout featured) ]
                    |> Expect.equal [ Just 168, Just 168, Just 250 ]
        , Test.test "a tree opens at full size, then zooms to fit" <|
            \() ->
                Main.update (Read "hartley.ged" hartleyGedcom) Model.init
                    |> Tuple.first
                    |> zoomOf
                    |> Expect.equal (Just 1)
        , Test.test "a pinch zooms at once, but cards change detail only when it settles" <|
            \() ->
                let
                    pinched : Model
                    pinched =
                        opened
                            |> step (ZoomAround 0.5 origin)
                            |> step (ZoomAround 0.5 origin)
                in
                [ pinched, step (Settle 1) pinched, step (Settle 2) pinched ]
                    |> List.map (.file >> Maybe.map (\file -> ( file.panZoom.camera.zoom, file.panZoom.settledZoom, file.panZoom.moving )))
                    |> Expect.equal
                        [ Just ( 0.25, 1, True )
                        , Just ( 0.25, 1, True )
                        , Just ( 0.25, 0.25, False )
                        ]
        , Test.test "the zoom buttons change detail at once" <|
            \() ->
                opened
                    |> step (StepZoomAround 0.5 origin)
                    |> .file
                    |> Maybe.map (\file -> ( file.panZoom.camera.zoom, file.panZoom.settledZoom ))
                    |> Expect.equal (Just ( 0.5, 0.5 ))
        , Test.test "dragging pans the chart by as much as the pointer moved" <|
            \() ->
                opened
                    |> step (PointerDown { id = 1, at = { x = 100, y = 100 } })
                    |> step (PointerMove { id = 1, at = { x = 130, y = 80 } })
                    |> step (PointerMove { id = 1, at = { x = 150, y = 90 } })
                    |> cameraOf
                    |> Expect.equal (Just { x = 50, y = -10, zoom = 1 })
        , Test.test "moving the pointer without pressing does not pan" <|
            \() ->
                opened
                    |> step (PointerMove { id = 1, at = { x = 130, y = 80 } })
                    |> cameraOf
                    |> Expect.equal (Just { x = 0, y = 0, zoom = 1 })
        , Test.test "two fingers pinch" <|
            \() ->
                opened
                    |> step (PointerDown { id = 1, at = { x = 90, y = 100 } })
                    |> step (PointerDown { id = 2, at = { x = 110, y = 100 } })
                    |> step (PointerMove { id = 2, at = { x = 130, y = 100 } })
                    |> cameraOf
                    |> Maybe.map .zoom
                    |> Expect.equal (Just 2)
        , Test.test "a drag that ends on a card does not select it, but the next click does" <|
            \() ->
                let
                    dragged : Model
                    dragged =
                        opened
                            |> step (PointerDown { id = 1, at = { x = 100, y = 100 } })
                            |> step (PointerMove { id = 1, at = { x = 150, y = 100 } })
                            |> step (PointerUp 1)
                            |> step (Select "rose")
                in
                [ dragged, dragged |> step ForgetDrag |> step (Select "rose") ]
                    |> List.map (.file >> Maybe.andThen OpenFile.selectedPerson)
                    |> Expect.equal [ Nothing, Just "rose" ]
        , Test.test "a click that wobbles a little still selects" <|
            \() ->
                opened
                    |> step (PointerDown { id = 1, at = { x = 100, y = 100 } })
                    |> step (PointerMove { id = 1, at = { x = 101, y = 102 } })
                    |> step (PointerUp 1)
                    |> step (Select "rose")
                    |> .file
                    |> Maybe.andThen OpenFile.selectedPerson
                    |> Expect.equal (Just "rose")
        , Test.test "when focus scrolls the view, the camera moves instead" <|
            \() ->
                opened
                    |> step (ScrolledBy 40 25)
                    |> cameraOf
                    |> Expect.equal (Just { x = -40, y = -25, zoom = 1 })
        , Test.test "the wheel pans, Shift+wheel pans sideways, and Ctrl+wheel zooms around the pointer" <|
            \() ->
                let
                    wheel : { ctrl : Bool, shift : Bool, deltaMode : Int } -> Encode.Value
                    wheel { ctrl, shift, deltaMode } =
                        Encode.object
                            [ ( "ctrlKey", Encode.bool ctrl )
                            , ( "shiftKey", Encode.bool shift )
                            , ( "deltaMode", Encode.int deltaMode )
                            , ( "deltaX", Encode.float 0 )
                            , ( "deltaY", Encode.float 3 )
                            , ( "pageX", Encode.float 300 )
                            , ( "pageY", Encode.float 200 )
                            , ( "currentTarget"
                              , Encode.object
                                    [ ( "offsetLeft", Encode.float 0 )
                                    , ( "offsetTop", Encode.float 0 )
                                    , ( "offsetParent", Encode.object [ ( "offsetLeft", Encode.float 0 ), ( "offsetTop", Encode.float 100 ) ] )
                                    ]
                              )
                            ]

                    chart : Query.Single Msg
                    chart =
                        page opened |> Query.find [ Selector.id "chart" ]
                in
                Expect.all
                    [ \_ -> chart |> Event.simulate (Event.custom "wheel" (wheel { ctrl = False, shift = False, deltaMode = 0 })) |> Event.expect (PanBy 0 -3)
                    , \_ -> chart |> Event.simulate (Event.custom "wheel" (wheel { ctrl = False, shift = False, deltaMode = 1 })) |> Event.expect (PanBy 0 -48)
                    , \_ -> chart |> Event.simulate (Event.custom "wheel" (wheel { ctrl = False, shift = True, deltaMode = 0 })) |> Event.expect (PanBy -3 0)
                    , \_ -> chart |> Event.simulate (Event.custom "wheel" (wheel { ctrl = True, shift = False, deltaMode = 0 })) |> Event.expect (ZoomAround (e ^ -0.03) { x = 300, y = 100 })
                    ]
                    ()
        , Test.test "the zoom buttons show the zoom" <|
            \() ->
                page (step (StepZoomAround 0.5 origin) opened)
                    |> Query.find [ Selector.tag "output" ]
                    |> Query.has [ Selector.text "50%" ]
        , Test.test "zoom out asks to zoom by a step" <|
            \() ->
                page opened
                    |> labelledButton "Zoom out"
                    |> Event.simulate Event.click
                    |> Event.expect (ZoomBy (1 / 1.5))
        , Test.test "Share makes a link to the open tree, to copy or stop sharing" <|
            \() ->
                let
                    sharing : Model
                    sharing =
                        step (OpenDialog ShareLink) opened
                in
                Expect.all
                    [ \_ -> page Model.init |> button "Share" |> Query.has [ Selector.disabled True ]
                    , \_ -> page opened |> button "Share" |> Event.simulate Event.click |> Event.expect (OpenDialog ShareLink)
                    , \_ -> dialog sharing |> Query.has [ Selector.text "Making a link…" ]
                    , \_ ->
                        dialog (step (JoinedRoom roomLink) sharing)
                            |> Expect.all
                                [ Query.find [ Selector.tag "input" ] >> Query.has [ Selector.attribute (Attr.value roomLink) ]
                                , button "Copy link" >> Event.simulate Event.click >> Event.expect (CopyLink roomLink)
                                , button "Stop sharing" >> Event.simulate Event.click >> Event.expect StopSharing
                                ]
                    , \_ -> step (JoinedRoom roomLink) sharing |> step StopSharing |> .roomLink |> Expect.equal Nothing
                    ]
                    ()
        , Test.test "a copy from the room joins the open tree, without becoming something to undo here" <|
            \() ->
                let
                    theirs : Model
                    theirs =
                        opened |> step (AddRelative "rose" Spouse)

                    ours : Model
                    ours =
                        opened
                            |> step (SetFeatured "albert" True)
                            |> step (JoinedRoom roomLink)
                            |> step (ReceivedFromRoom (copyOf theirs))
                in
                ours.file
                    |> Maybe.map (\file -> ( Dict.size file.tree.people, Maybe.map .featured (Dict.get "albert" file.tree.people), List.length file.history.past ))
                    |> Expect.equal (Just ( 16, Just True, 1 ))
        , Test.test "a tab opened from a link waits for the tree, then opens it" <|
            \() ->
                let
                    joining : Model
                    joining =
                        Main.start { randomSeed = 0, storedSession = Nothing, room = Just roomLink, driveAvailable = False } |> Tuple.first
                in
                Expect.all
                    [ page >> Query.has [ Selector.text "Waiting for the shared tree" ]
                    , step (ReceivedFromRoom (copyOf opened)) >> .file >> Maybe.map (\file -> ( file.name, Dict.size file.tree.people, file.unsaved )) >> Expect.equal (Just ( "The Hartley family.gdz", 15, False ))
                    , step (ReceivedFromRoom "not a message") >> .file >> Expect.equal Nothing
                    ]
                    joining
        , Test.test "opening another tree leaves the room, so it is not sent to the others" <|
            \() ->
                [ opened |> step (JoinedRoom roomLink) |> step (Read "hartley.ged" hartleyGedcom)
                , opened |> step (JoinedRoom roomLink) |> step StartNewTree
                ]
                    |> List.map .roomLink
                    |> Expect.equal [ Nothing, Nothing ]
        ]
