module TreeDetailsTest exposing (suite)

import Expect
import MarriageDetail exposing (Detail(..))
import Model exposing (Model, Msg(..))
import OpenFile
import Page exposing (changeTo, isEditing, opened, page, step)
import PersonDetail exposing (Detail(..))
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import TreeDetail exposing (Detail(..))


suite : Test
suite =
    let
        editingTree : Model
        editingTree =
            opened |> step ToggleTreePanel |> step (Edit True)

        title : Model -> Query.Single Msg
        title =
            page >> Query.find [ Selector.tag "h1" ]

        aside : Model -> Query.Single Msg
        aside =
            page >> Query.find [ Selector.tag "aside" ]

        asides : Model -> Query.Multiple Msg
        asides =
            page >> Query.findAll [ Selector.tag "aside" ]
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
