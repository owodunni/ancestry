module View.Panel exposing (view)

import Html exposing (Html)
import Model exposing (Msg(..))
import OpenFile exposing (OpenFile, OpenPanel, Panel(..))
import Sheet
import Tree
import Ui exposing (viewMaybe)
import View.PersonEditor
import View.PersonPanel
import View.TreePanel


view : Maybe Sheet.Pull -> OpenFile -> OpenPanel -> Html Msg
view sheetPull ({ treeWithPhotos } as file) { about, height, draft, linkForm, photoProblem } =
    let
        sheet : { label : String, title : String, lowerLabel : String } -> List (Html Msg) -> Html Msg
        sheet { label, title, lowerLabel } =
            Sheet.panel { label = label, title = title, lowerLabel = lowerLabel, height = height, pull = sheetPull, onSheet = SheetMsg }

        editing : Bool
        editing =
            height == Sheet.FillingTheScreen
    in
    case about of
        TreePanel ->
            sheet { label = "About this tree", title = file.tree.name, lowerLabel = "Close" }
                (if editing then
                    View.TreePanel.viewEditor draft treeWithPhotos

                 else
                    View.TreePanel.view file
                )

        PersonPanel id ->
            viewMaybe
                (\p ->
                    sheet { label = "Selected person", title = Tree.fullName p, lowerLabel = "Hide details" }
                        (if editing then
                            View.PersonEditor.view treeWithPhotos photoProblem draft linkForm p

                         else
                            View.PersonPanel.view treeWithPhotos file.focus file.layoutStyle p
                        )
                )
                (Tree.person id treeWithPhotos)
