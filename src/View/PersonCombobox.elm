module View.PersonCombobox exposing (view)

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import NameSearch exposing (Search)
import Tree exposing (Person, PersonId)
import Ui exposing (boolAttribute)
import View.Controls as Controls


view :
    { idPrefix : String
    , people : List Person
    , search : Search
    , isChosen : Bool
    , onType : String -> msg
    , onHighlight : Int -> msg
    , onChoose : PersonId -> msg
    }
    -> List (Html.Attribute msg)
    -> Html msg
view { idPrefix, people, search, isChosen, onType, onHighlight, onChoose } inputAttributes =
    let
        suggestions : List Person
        suggestions =
            if isChosen then
                []

            else
                NameSearch.matching search.typedName people |> List.take 8

        highlighted : Maybe Person
        highlighted =
            List.drop search.highlightedSuggestion suggestions |> List.head

        listId : String
        listId =
            idPrefix ++ "-suggestions"

        suggestionId : Person -> String
        suggestionId person =
            idPrefix ++ "-suggestion-" ++ person.id

        keys : String -> Maybe msg
        keys key =
            case key of
                "ArrowDown" ->
                    Just (onHighlight (min (List.length suggestions - 1) (search.highlightedSuggestion + 1)))

                "ArrowUp" ->
                    Just (onHighlight (max 0 (search.highlightedSuggestion - 1)))

                "Enter" ->
                    Maybe.map (.id >> onChoose) highlighted

                _ ->
                    Nothing
    in
    Html.div [ Attr.class "flex min-w-0 flex-col gap-1" ]
        [ Html.label [ Attr.class "flex flex-col gap-1 text-ink-soft" ]
            [ Html.text "Person"
            , Html.input
                ([ Controls.inputClass
                 , Attr.type_ "text"
                 , Attr.placeholder "Type a name…"
                 , Attr.autocomplete False
                 , Attr.attribute "role" "combobox"
                 , Attr.attribute "aria-autocomplete" "list"
                 , Attr.attribute "aria-controls" listId
                 , Attr.attribute "aria-expanded" (boolAttribute (not (List.isEmpty suggestions)))
                 , Attr.attribute "aria-activedescendant" (highlighted |> Maybe.map suggestionId |> Maybe.withDefault "")
                 , Attr.value search.typedName
                 , Events.onInput onType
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
                    ++ inputAttributes
                )
                []
            ]
        , Html.ul
            [ Attr.id listId
            , Attr.attribute "role" "listbox"
            , Attr.attribute "aria-label" "People with that name"
            , Attr.class "flex flex-col overflow-hidden rounded-lg border border-rule bg-card empty:hidden"
            ]
            (List.indexedMap
                (\index person ->
                    Html.li
                        [ Attr.id (suggestionId person)
                        , Attr.attribute "role" "option"
                        , Attr.attribute "aria-selected" (boolAttribute (index == search.highlightedSuggestion))
                        , Attr.class "flex min-h-11 cursor-pointer items-center px-3 text-ink aria-selected:bg-band"
                        , Events.onMouseEnter (onHighlight index)
                        , Events.onClick (onChoose person.id)
                        ]
                        [ Html.text (Tree.fullName person ++ " (" ++ Tree.lifespan person ++ ")") ]
                )
                suggestions
            )
        , if not isChosen && not (String.isEmpty (String.trim search.typedName)) && List.isEmpty suggestions then
            Html.p [ Attr.class "text-ink-soft", Attr.attribute "role" "status" ] [ Html.text "Nobody in the tree has that name." ]

          else
            Html.text ""
        ]
