module View.LinkForm exposing (view)

import Chart
import Dict
import Document exposing (LinkProblem(..), Relative(..))
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Model exposing (Msg(..))
import NameSearch
import OpenFile exposing (LinkForm)
import Tree exposing (Person, Tree)
import Ui exposing (boolAttribute, problemAlert, textButton, viewMaybe)
import View.Controls as Controls
import View.RelativeChoices as RelativeChoices


view : Tree -> LinkForm -> Person -> Html Msg
view tree linkForm p =
    let
        relatives : List ( String, String, Relative )
        relatives =
            ( "parent", "Parent", Parent )
                :: RelativeChoices.parentOfOnlyThem tree p
                ++ ( "spouse", "Spouse", Spouse )
                :: ( "sibling", "Sibling", Sibling )
                :: RelativeChoices.halfSiblingRelatives tree p
                ++ List.map
                    (\family ->
                        ( "child-" ++ family.id
                        , "Child" ++ RelativeChoices.withPartners (RelativeChoices.otherPartners tree p family)
                        , Child (Just family.id)
                        )
                    )
                    (Tree.familiesOf p.id tree)
                ++ RelativeChoices.childWithNobodyElseKnown tree p
    in
    Html.fieldset [ Controls.boxClass ]
        [ Html.legend [ Attr.class "px-1 text-ink-soft" ] [ Html.text "Link someone already in the tree" ]
        , Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "As their"
            , Html.select
                [ Controls.inputClass
                , Events.on "change"
                    (Events.targetValue
                        |> Decode.andThen
                            (\value ->
                                case List.filter (\( key, _, _ ) -> key == value) relatives of
                                    ( _, _, relative ) :: _ ->
                                        Decode.succeed (ChooseLinkRelative relative)

                                    [] ->
                                        Decode.fail "not a relative"
                            )
                    )
                ]
                (List.map
                    (\( key, label, relative ) ->
                        Html.option [ Attr.value key, Attr.selected (relative == linkForm.relative) ] [ Html.text label ]
                    )
                    relatives
                )
            ]
        , viewPersonCombobox tree linkForm p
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


{-| Follows the ARIA combobox pattern.
-}
viewPersonCombobox : Tree -> LinkForm -> Person -> Html Msg
viewPersonCombobox tree linkForm p =
    let
        suggestions : List Person
        suggestions =
            if linkForm.other == Nothing then
                Dict.values tree.people
                    |> List.filter (\other -> other.id /= p.id)
                    |> NameSearch.matching linkForm.typedName
                    |> List.take 8

            else
                []

        highlighted : Maybe Person
        highlighted =
            List.drop linkForm.highlightedSuggestion suggestions |> List.head

        suggestionId : Person -> String
        suggestionId other =
            "link-suggestion-" ++ other.id

        keys : String -> Maybe Msg
        keys key =
            case key of
                "ArrowDown" ->
                    Just (HighlightLinkSuggestion (min (List.length suggestions - 1) (linkForm.highlightedSuggestion + 1)))

                "ArrowUp" ->
                    Just (HighlightLinkSuggestion (max 0 (linkForm.highlightedSuggestion - 1)))

                "Enter" ->
                    Maybe.map (.id >> ChooseLinkPerson) highlighted

                _ ->
                    Nothing
    in
    Html.div [ Attr.class "flex flex-col gap-1" ]
        [ Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "Person"
            , Html.input
                [ Controls.inputClass
                , Attr.type_ "text"
                , Attr.placeholder "Type a name…"
                , Attr.autocomplete False
                , Attr.attribute "role" "combobox"
                , Attr.attribute "aria-autocomplete" "list"
                , Attr.attribute "aria-controls" "link-suggestions"
                , Attr.attribute "aria-expanded" (boolAttribute (not (List.isEmpty suggestions)))
                , Attr.attribute "aria-activedescendant" (highlighted |> Maybe.map suggestionId |> Maybe.withDefault "")
                , Attr.value linkForm.typedName
                , Events.onInput TypeLinkName
                , Events.preventDefaultOn "keydown"
                    (Decode.field "key" Decode.string
                        |> Decode.andThen
                            (\key ->
                                case keys key of
                                    Just msg ->
                                        Decode.succeed ( msg, True )

                                    Nothing ->
                                        Decode.fail "not a key the suggestions use"
                            )
                    )
                ]
                []
            ]
        , Html.ul
            [ Attr.id "link-suggestions"
            , Attr.attribute "role" "listbox"
            , Attr.attribute "aria-label" "People with that name"
            , Attr.class "flex flex-col overflow-hidden rounded-lg border border-rule bg-card empty:hidden"
            ]
            (List.indexedMap
                (\index other ->
                    Html.li
                        [ Attr.id (suggestionId other)
                        , Attr.attribute "role" "option"
                        , Attr.attribute "aria-selected" (boolAttribute (index == linkForm.highlightedSuggestion))
                        , Attr.class "flex min-h-11 cursor-pointer items-center px-3 text-ink aria-selected:bg-band"
                        , Events.onMouseEnter (HighlightLinkSuggestion index)
                        , Events.onClick (ChooseLinkPerson other.id)
                        ]
                        [ Html.text (Tree.fullName other ++ " (" ++ Chart.lifespan other ++ ")") ]
                )
                suggestions
            )
        , if linkForm.other == Nothing && not (String.isEmpty (String.trim linkForm.typedName)) && List.isEmpty suggestions then
            Html.p [ Attr.class "text-ink-soft", Attr.attribute "role" "status" ] [ Html.text "Nobody in the tree has that name." ]

          else
            Html.text ""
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
