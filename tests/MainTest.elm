module MainTest exposing (suite)

import Branch exposing (Branch(..))
import Bytes exposing (Bytes)
import Bytes.Encode
import Camera exposing (Camera)
import Check
import Dict
import Document exposing (Relative(..))
import Drive
import Expect exposing (Expectation)
import Format.Archive as Archive
import Format.GedcomWriter as GedcomWriter
import Fuzz
import Html.Attributes as Attr
import Json.Encode as Encode
import Main
import MarriageDetail exposing (Detail(..))
import Media
import Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..), ResizedPhoto)
import OpenFile exposing (Focus, OpenFile)
import PersonDetail exposing (Detail(..))
import Room
import Sample
import Session
import Sheet
import Test exposing (Test)
import Test.Html.Event as Event exposing (Event)
import Test.Html.Query as Query
import Test.Html.Selector as Selector exposing (Selector)
import Time
import Tree exposing (Lineage(..), PersonId, Sex(..))
import TreeDetail exposing (Detail(..))


suite : Test
suite =
    Test.describe "Main"
        [ Test.test "nothing is open at first: an outlined card in place of a tree, and nothing to export" <|
            \() ->
                Main.view Model.init
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "Ancestry" ]
                        , Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 0)
                        , Query.find [ Selector.class "card-placeholder" ] >> Query.has [ Selector.text "John Doe", Selector.text "+ Start a new tree" ]
                        , (\_ -> menuItem MainMenu "Export to" Model.init) >> Query.has [ Selector.disabled True ]
                        ]
        , Test.test "choosing the outlined card starts a new tree" <|
            \() ->
                Main.view Model.init
                    |> Query.fromHtml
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
                    [ Main.view >> Query.fromHtml >> Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 1)
                    , Main.view >> Query.fromHtml >> Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "Our family" ]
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
                    , \_ -> Main.view reloaded |> Query.fromHtml |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 16)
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
                    |> Main.view
                    |> Query.fromHtml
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
                    [ \_ -> Main.view opened |> Query.fromHtml |> labelledButton "Add person" |> Event.simulate Event.click |> Event.expect AddPerson
                    , \_ -> Main.view added |> Query.fromHtml |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 16)
                    , \_ -> added.file |> Maybe.map (\file -> ( file.focus, isEditing file )) |> Expect.equal (Just ( Nothing, True ))
                    ]
                    ()
        , fileMenu
        , Test.test "on a phone the header folds its buttons into a menu, which leads on to the places to import from" <|
            \() ->
                let
                    menuOpen : Model
                    menuOpen =
                        step (OpenDialog FileMenu) opened
                in
                Expect.all
                    [ \() -> Main.view opened |> Query.fromHtml |> Query.find [ Selector.tag "nav" ] |> Query.has [ Selector.class "max-md:hidden" ]
                    , \() -> Main.view opened |> Query.fromHtml |> labelledButton "Menu" |> Event.simulate Event.click |> Event.expect (OpenDialog FileMenu)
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
                            |> Main.view
                            |> Query.fromHtml
                in
                Expect.all
                    [ Query.find [ Selector.tag "dialog" ] >> Query.has [ Selector.style "transform" "translateY(40px)" ]
                    , Query.find [ Selector.tag "aside" ] >> Query.hasNot [ Selector.style "transform" "translateY(40px)" ]
                    ]
                    pulled
        , googleDrive
        , Test.test "the page accepts files dragged onto it" <|
            \() ->
                Main.view Model.init
                    |> Query.fromHtml
                    |> Event.simulate (Event.custom "dragover" (Encode.object []))
                    |> Event.expectPreventDefault
        , Test.test "a tree opens with nobody selected" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.hasNot [ Selector.tag "aside" ]
        , Test.test "a file that is not a tree says why and keeps the open tree" <|
            \() ->
                opened
                    |> step (Read "notes.txt" "hello")
                    |> Main.view
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.find [ attribute "role" "alert" ]
                            >> Query.has [ Selector.text "notes.txt: This is not a GEDCOM file: it does not start with a header." ]
                        , Query.find [ Selector.tag "h1" ] >> Query.has [ Selector.text "The Hartley family" ]
                        ]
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
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "h1" ]
                    |> Query.has [ Selector.text "trad" ]
        , Test.test "the page is titled after the tree" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.each (Query.has [ Selector.text "The Hartley family" ])
                        ]
        , Test.test "everyone gets a card" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "card" ]
                    |> Query.count (Expect.equal 15)
        , Test.test "cards are sized by what is known" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Expect.all
                        [ card "Johan" >> Query.has [ Selector.class "card--full" ]
                        , card "Thomas" >> Query.has [ Selector.class "card--middle" ]
                        , card "Rose" >> Query.has [ Selector.class "card--sparse" ]
                        , card "William" >> Query.has [ Selector.class "card--featured" ]
                        ]
        , Test.test "clicking a card selects that person" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> card "Rose"
                    |> Event.simulate Event.click
                    |> Event.expect (Select "rose")
        , Test.test "the panel shows the selected person" <|
            \() ->
                Main.view (step (Select "rose") opened)
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h2" ]
                    |> Query.each (Query.has [ Selector.text "Rose Hartley" ])
        , Test.test "the feature checkbox features the selected person" <|
            \() ->
                Main.view (step (Select "rose") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "input" ]
                    |> Event.simulate (Event.check True)
                    |> Event.expect (SetFeatured "rose" True)
        , editing
        , treeDetails
        , Test.test "undo and redo are off until there is something to undo or redo" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Expect.all
                        [ labelledButton "Undo" >> Query.has [ Selector.disabled True ]
                        , labelledButton "Redo" >> Query.has [ Selector.disabled True ]
                        ]
        , Test.test "the toolbar over the chart adds a person, undoes, redoes and zooms" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.find [ Selector.id "chart-toolbar" ]
                    |> Query.findAll [ Selector.tag "button" ]
                    |> Expect.all
                        (List.indexedMap (\index label -> Query.index index >> Query.has [ attribute "aria-label" label ])
                            [ "Add person", "Undo", "Redo", "Zoom out", "Zoom in" ]
                        )
        , Test.test "the toolbar undoes the last change" <|
            \() ->
                Main.view (step (SetFeatured "rose" True) opened)
                    |> Query.fromHtml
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
                Main.view (step (SetFeatured "rose" True) opened)
                    |> Query.fromHtml
                    |> card "Rose"
                    |> Query.has [ Selector.class "card--featured" ]
        , Test.test "lines are drawn as one SVG path per child, with none for couples whose cards are joined" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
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
                Main.view opened
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Expect.all (List.map colourAndLines [ thomasAndEllen, johanAndMaria, albertAndIngrid, margaretAndRaymond, graceAndDavid, ( "line-6", 0 ) ])
        , Test.test "clicking the open person again closes the panel" <|
            \() ->
                opened
                    |> step (Select "rose")
                    |> step (Select "rose")
                    |> Main.view
                    |> Query.fromHtml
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
                Main.view (step (Select "margaret") opened)
                    |> Query.fromHtml
                    |> Expect.all
                        [ card "Albert" >> Query.hasNot [ Selector.class "is-faded" ]
                        , card "Lily" >> Query.hasNot [ Selector.class "is-faded" ]
                        , card "Rose" >> Query.has [ Selector.class "is-faded" ]
                        , card "Raymond" >> Query.has [ Selector.class "is-faded" ]
                        ]
        , Test.test "with nobody selected nothing is faded" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "is-faded" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "the panel focuses the chart on the person's ancestors" <|
            \() ->
                Main.view (step (Select "margaret") opened)
                    |> Query.fromHtml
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
                Main.view (step (FocusOn "margaret" Descendants) opened)
                    |> Query.fromHtml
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
                    [ \_ -> Main.view opened |> Query.fromHtml |> labelledButton "Hide descendants of Margaret and Raymond" |> Event.simulate Event.click |> Event.expect (ToggleBranch (DescendantsOf "margaret-raymond"))
                    , \_ -> pruned |> cardIds |> List.filter (\id -> List.member id [ "grace", "samuel", "david", "lily", "raymond" ]) |> Expect.equal [ "raymond" ]
                    , \_ -> Main.view pruned |> Query.fromHtml |> Query.has [ Selector.text "4 hidden" ]
                    , \_ -> Main.view pruned |> Query.fromHtml |> labelledButton "Show descendants of Margaret and Raymond" |> Event.simulate Event.click |> Event.expect (ToggleBranch (DescendantsOf "margaret-raymond"))
                    , \_ -> pruned |> step (ToggleBranch (DescendantsOf "margaret-raymond")) |> cardIds |> Expect.equal (cardIds opened)
                    , \_ -> pruned |> step ShowWholeTree |> cardIds |> Expect.equal (cardIds opened)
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
                    |> List.map (Main.view >> Query.fromHtml >> Query.has [ Selector.text "5 generations · " ])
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
                    |> Maybe.map (\id -> unnamed |> step (FocusOn id Ancestors) |> Main.view |> Query.fromHtml |> Query.has [ Selector.text "Unnamed’s ancestors" ])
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
                Main.view (step (Select "johan") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "dl" ]
                    |> Expect.all
                        [ Query.has [ Selector.text "Birthplace" ]
                        , Query.hasNot [ Selector.text "Photo" ]
                        , Query.hasNot [ Selector.text "Story" ]
                        ]
        , Test.test "the panel has no what-we-know header or feature hint" <|
            \() ->
                Main.view (step (Select "william") opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "aside" ]
                    |> Expect.all
                        [ Query.hasNot [ Selector.text "What we know" ]
                        , Query.hasNot [ Selector.text "Featured people get" ]
                        ]
        , Test.test "there is no legend bar" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "footer" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a photo is shown from its URL" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> card "Johan"
                    |> Query.find [ Selector.tag "img" ]
                    |> Query.has [ Selector.attribute (Attr.src "photos/silhouette.svg") ]
        , Test.test "cards carry no fact dots" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "dot" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "surnames are coloured from the theme" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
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
                        Main.view opened |> Query.fromHtml |> Query.find [ Selector.id "chart" ]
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
                Main.view (step (StepZoomAround 0.5 origin) opened)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "output" ]
                    |> Query.has [ Selector.text "50%" ]
        , Test.test "zoom out asks to zoom by a step" <|
            \() ->
                Main.view opened
                    |> Query.fromHtml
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
                    [ \_ -> Main.view Model.init |> Query.fromHtml |> button "Share" |> Query.has [ Selector.disabled True ]
                    , \_ -> Main.view opened |> Query.fromHtml |> button "Share" |> Event.simulate Event.click |> Event.expect (OpenDialog ShareLink)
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
                    [ Main.view >> Query.fromHtml >> Query.has [ Selector.text "Waiting for the shared tree" ]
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


editing : Test
editing =
    Test.describe "editing"
        [ Test.test "a person without a photo can be given one" <|
            \() ->
                Main.view editingRose
                    |> Query.fromHtml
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
                    , Main.view >> Query.fromHtml >> Query.find [ attribute "alt" "Photo of Johan Lindqvist" ] >> Query.has [ Selector.attribute (Attr.src onePixelGif) ]
                    , .file >> Maybe.map .unsaved >> Expect.equal (Just True)
                    , step Undo >> cardPhotoIs "photos/silhouette.svg"
                    ]
                    withPhoto
        , Test.test "a photo can be removed" <|
            \() ->
                editingJohan
                    |> step (RemovePhoto "johan")
                    |> Main.view
                    |> Query.fromHtml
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
                    |> Main.view
                    |> Query.fromHtml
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
                Main.view (step (Select "rose") opened)
                    |> Query.fromHtml
                    |> button "Edit details"
                    |> Event.simulate Event.click
                    |> Event.expect (Edit True)
        , Test.test "each detail is a field that changes the person when it is left" <|
            \() ->
                Main.view editingRose
                    |> Query.fromHtml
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
                        Main.view >> Query.fromHtml >> Query.find [ Selector.id "detail-given-names" ]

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
                    [ \_ -> Main.view renamed |> Query.fromHtml |> card "Rosie" |> Query.has [ Selector.text "Hartley" ]
                    , \_ -> Main.view (step Undo renamed) |> Query.fromHtml |> Query.findAll [ Selector.class "card", Selector.containing [ Selector.text "Rosie " ] ] |> Query.count (Expect.equal 0)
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
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.id "detail-death-date" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a marriage date is edited on the marriage" <|
            \() ->
                Main.view (step (Edit True) (step (Select "albert") opened))
                    |> Query.fromHtml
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
                    [ \_ -> Main.view added |> Query.fromHtml |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 16)
                    , \_ -> added.file |> Maybe.map (\file -> ( isEditing file, OpenFile.selectedPerson file /= Just "rose" && OpenFile.selectedPerson file /= Nothing )) |> Expect.equal (Just ( True, True ))
                    ]
                    ()
        , Test.test "deleting someone takes their card away and closes the panel" <|
            \() ->
                editingRose
                    |> step (DeletePerson "rose")
                    |> Main.view
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.findAll [ Selector.class "card" ] >> Query.count (Expect.equal 14)
                        , Query.hasNot [ Selector.tag "aside" ]
                        ]
        , Test.test "the panel deletes the person and unlinks their relatives" <|
            \() ->
                Main.view editingRose
                    |> Query.fromHtml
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
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Query.findAll [ Selector.tag "path" ]
                    |> Query.count (Expect.equal 8)
        , Test.test "typing a name in the editor suggests people with it, but not the person being edited" <|
            \() ->
                editingRose
                    |> step (TypeLinkName "har")
                    |> Main.view
                    |> Query.fromHtml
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
                        Main.view typed
                            |> Query.fromHtml
                            |> Query.find [ Selector.id "link-suggestion-johan" ]
                            |> Event.simulate Event.click
                            |> Event.expect (ChooseLinkPerson "johan")
                    , \() ->
                        Main.view typed
                            |> Query.fromHtml
                            |> linkPersonField
                            |> keyDown "ArrowDown"
                            |> Event.expect (HighlightLinkSuggestion 1)
                    , \() ->
                        Main.view (step (HighlightLinkSuggestion 1) typed)
                            |> Query.fromHtml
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
                    |> Main.view
                    |> Query.fromHtml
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
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.find [ attribute "role" "status" ]
                    |> Query.has [ Selector.text "Nobody in the tree has that name." ]
        , Test.test "Link is off until someone is chosen" <|
            \() ->
                Main.view editingRose
                    |> Query.fromHtml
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
                Main.view editingRose
                    |> Query.fromHtml
                    |> Query.find [ Selector.id "detail-sources" ]
                    |> Query.has [ Selector.attribute (Attr.type_ "text"), attribute "inputmode" "numeric" ]
        , Test.test "the sex is chosen from a list" <|
            \() ->
                Main.view editingRose
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "select", Selector.containing [ Selector.text "Female" ] ]
                    |> Event.simulate (changeTo "1")
                    |> Event.expect (SetSex "rose" (Just Female))
        , Test.test "only the divorced have a divorce date" <|
            \() ->
                let
                    divorceDates : Model -> Query.Multiple Msg
                    divorceDates =
                        Main.view >> Query.fromHtml >> Query.findAll [ Selector.tag "label", Selector.containing [ Selector.text "Divorce date" ] ]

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
                    |> Main.view
                    |> Query.fromHtml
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


treeDetails : Test
treeDetails =
    let
        editingTree : Model
        editingTree =
            opened |> step ToggleTreePanel |> step (Edit True)

        title : Model -> Query.Single Msg
        title =
            Main.view >> Query.fromHtml >> Query.find [ Selector.tag "h1" ]

        aside : Model -> Query.Single Msg
        aside =
            Main.view >> Query.fromHtml >> Query.find [ Selector.tag "aside" ]

        asides : Model -> Query.Multiple Msg
        asides =
            Main.view >> Query.fromHtml >> Query.findAll [ Selector.tag "aside" ]
    in
    Test.describe "details of the tree"
        [ Test.test "clicking the title shows them, and clicking it again closes them" <|
            \() ->
                Expect.all
                    [ title >> Query.find [ Selector.tag "button" ] >> Event.simulate Event.click >> Event.expect ToggleTreePanel
                    , step ToggleTreePanel >> aside >> Query.has [ Selector.text "People", Selector.text "15", Selector.text "hartley.ged" ]
                    , step ToggleTreePanel >> step ToggleTreePanel >> asides >> Query.count (Expect.equal 0)
                    ]
                    opened
        , Test.test "each detail is a field that changes the tree when it is left, one step to undo" <|
            \() ->
                Expect.all
                    [ aside >> Query.find [ Selector.id "detail-author" ] >> Event.simulate (changeTo "Lily") >> Event.expect (SetTreeDetail Author "Lily")
                    , step (SetTreeDetail Author " Lily ") >> step (Edit False) >> aside >> Query.has [ Selector.text "Lily" ]
                    , step (SetTreeDetail Author "Lily") >> step Undo >> .file >> Maybe.map .unsaved >> Expect.equal (Just False)
                    ]
                    editingTree
        , Test.test "renaming the tree changes the title, but a tree is never without a name" <|
            \() ->
                Expect.all
                    [ aside >> Query.find [ Selector.id "detail-name-of-the-tree" ] >> Event.simulate (changeTo "Chens") >> Event.expect (RenameTree "Chens")
                    , step (RenameTree "The Chens") >> title >> Query.has [ Selector.text "The Chens" ]
                    , step (RenameTree "  ") >> title >> Query.has [ Selector.text "The Hartley family" ]
                    ]
                    editingTree
        , Test.test "choosing someone while editing the tree shows them, not their editor" <|
            \() ->
                editingTree
                    |> step (Select "rose")
                    |> .file
                    |> Maybe.map (\file -> ( OpenFile.selectedPerson file, isEditing file ))
                    |> Expect.equal (Just ( Just "rose", False ))
        ]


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
    Main.view >> Query.fromHtml >> card "Johan" >> Query.find [ Selector.tag "img" ] >> Query.has [ Selector.attribute (Attr.src src) ]


fileMenu : Test
fileMenu =
    let
        press : String -> ( String, Encode.Value )
        press key =
            Event.custom "keydown" (Encode.object [ ( "key", Encode.string key ) ])
    in
    Test.describe "The File menu"
        [ Test.test "opens and closes from its button" <|
            \() ->
                [ opened, step (ShowMenu MainMenu "") opened ]
                    |> List.map (Main.view >> Query.fromHtml >> Query.find [ Selector.id "file-menu-button" ] >> Event.simulate Event.click >> Event.toResult)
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
                        , Main.view >> Query.fromHtml >> Query.has [ attribute "aria-label" "About this tree" ]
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
                    , \() -> step NewTree opened |> Main.view |> Query.fromHtml |> Query.findAll [ Selector.class "card" ] |> Query.count (Expect.equal 1)
                    ]
                    ()
        ]


menuItem : OpenMenu -> String -> Model -> Query.Single Msg
menuItem menu label =
    step (ShowMenu menu "") >> Main.view >> Query.fromHtml >> Query.find [ attribute "role" "menuitem", Selector.containing [ Selector.text label ] ]


googleDrive : Test
googleDrive =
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
                    [ \() -> Main.view arrived |> Query.fromHtml |> Query.find [ Selector.tag "a" ] |> Query.has [ Selector.text saved.name, Selector.attribute (Attr.href saved.link) ]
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


emptyBytes : Bytes
emptyBytes =
    Bytes.Encode.encode (Bytes.Encode.sequence [])


origin : Camera.Point
origin =
    { x = 0, y = 0 }


sidePanel : Model -> Query.Single Msg
sidePanel =
    Main.view >> Query.fromHtml >> Query.find [ Selector.tag "aside" ]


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
    Main.view >> Query.fromHtml >> Query.find [ Selector.tag "dialog" ]


alert : Model -> Query.Single Msg
alert =
    Main.view >> Query.fromHtml >> Query.find [ attribute "role" "alert" ]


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
    Main.view >> Query.fromHtml >> Query.find [ attribute "aria-label" "Add a relative" ]
