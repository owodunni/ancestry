module View.LinkForm exposing (view)

import Dict
import Document exposing (LinkProblem(..), Relative(..))
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Model exposing (Msg(..))
import OpenFile exposing (LinkForm)
import Tree exposing (Person, Tree)
import Ui exposing (problemAlert, textButton, viewMaybe)
import View.Controls as Controls
import View.PersonCombobox as PersonCombobox
import View.RelativeChoices as RelativeChoices


view : Tree -> LinkForm -> Person -> Html Msg
view tree linkForm p =
    Html.fieldset [ Controls.boxClass ]
        [ Html.legend [ Attr.class "px-1 text-ink-soft" ] [ Html.text "Link someone already in the tree" ]
        , Controls.labelled "As their"
            (Controls.select { chosen = linkForm.relative, onChoose = ChooseLinkRelative }
                (( "Parent", Parent )
                    :: RelativeChoices.parentOfOnlyThem tree p
                    ++ ( "Spouse", Spouse )
                    :: ( "Sibling", Sibling )
                    :: RelativeChoices.halfSiblingRelatives tree p
                    ++ List.map
                        (\family -> ( "Child" ++ RelativeChoices.withPartners (RelativeChoices.otherPartners tree p family), ChildIn family.id ))
                        (Tree.familiesAsPartner p.id tree)
                    ++ RelativeChoices.childWithNobodyElseKnown tree p
                )
            )
        , PersonCombobox.view
            { idPrefix = "link"
            , people = Dict.remove p.id tree.people |> Dict.values
            , search = linkForm.search
            , isChosen = linkForm.other /= Nothing
            , onType = TypeLinkName
            , onHighlight = HighlightLinkSuggestion
            , onChoose = ChooseLinkPerson
            }
            []
        , Html.div []
            [ textButton
                (case linkForm.other of
                    Just other ->
                        [ Events.onClick (Link p.id linkForm.relative other) ]

                    Nothing ->
                        [ Attr.disabled True ]
                )
                "Link"
            ]
        , viewMaybe (linkProblemText >> problemAlert) linkForm.problem
        ]


linkProblemText : LinkProblem -> String
linkProblemText problem =
    case problem of
        SamePerson ->
            "Someone cannot be their own relative."

        NotInTree ->
            "That person is no longer in the tree."

        AlreadyRelated ->
            "They are already related that way."

        HasTwoParents ->
            "Both parents are already known."

        HasParents ->
            "Their parents are already known; link the parents instead."

        NoParentsKnown ->
            "Neither has known parents. Add a parent first."

        NotTheirFamily ->
            "That family is not theirs."

        NotTheirParent ->
            "That is not one of their parents."

        TanglesTheLine ->
            "That would make someone their own ancestor, or marry them into their own line."
