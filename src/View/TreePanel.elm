module View.TreePanel exposing (nameLabel, view, viewEditor)

import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge
import Model exposing (Msg(..))
import OpenFile exposing (Draft, OpenFile)
import Tree exposing (About, Tree)
import TreeDetail
import Ui exposing (textButton)
import View.Controls as Controls exposing (FieldKind(..))


view : OpenFile -> List (Html Msg)
view { name, tree } =
    let
        editable : TreeDetail.Detail -> List Knowledge.Fact
        editable detail =
            Knowledge.whenKnown (TreeDetail.field detail).label (Tree.trimmedUnlessBlank ((TreeDetail.field detail).shown about))

        about : About
        about =
            tree.about
    in
    [ Html.h2 [ Attr.class "font-serif text-[28px]/tight font-bold max-md:hidden" ] [ Html.text tree.name ]
    , textButton [ Events.onClick (Edit True) ] "Edit details"
    , Controls.textSection (TreeDetail.field TreeDetail.Description).label about.description
    , Controls.factList
        (List.concat
            [ Knowledge.whenKnown "People" (Just (String.fromInt (Dict.size tree.people)))
            , Knowledge.whenKnown "Families" (Just (String.fromInt (List.length tree.families)))
            , List.concatMap editable [ TreeDetail.Author, TreeDetail.Address, TreeDetail.Phone, TreeDetail.Email ]
            , Knowledge.whenKnown "File" (Just name)
            , Knowledge.whenKnown "Made with" about.madeWith
            , Knowledge.whenKnown "Exported on" about.exportedOn
            , Knowledge.whenKnown "Original file" about.originalFile
            ]
        )
    , Controls.unreadGedcomSection [ about.unreadGedcom ]
    ]


nameLabel : String
nameLabel =
    "Name of the tree"


viewEditor : Maybe Draft -> Tree -> List (Html Msg)
viewEditor draft tree =
    let
        field : TreeDetail.Detail -> Html Msg
        field detail =
            Controls.editorField draft
                { label = (TreeDetail.field detail).label
                , stored = (TreeDetail.field detail).shown tree.about
                , onLeave = SetTreeDetail detail
                , kind =
                    if List.member detail [ TreeDetail.Description, TreeDetail.Address ] then
                        Paragraph

                    else
                        OneLine
                }
    in
    [ Controls.editorHeading tree.name
    , Controls.editorField draft { label = nameLabel, stored = tree.name, onLeave = RenameTree, kind = OneLine }
    , field TreeDetail.Description
    , field TreeDetail.Author
    , field TreeDetail.Address
    , Controls.twoColumns [ field TreeDetail.Phone, field TreeDetail.Email ]
    ]
