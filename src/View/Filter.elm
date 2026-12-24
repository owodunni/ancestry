module View.Filter exposing (view)

import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Model exposing (Msg(..))
import NameSearch exposing (Search)
import OpenFile exposing (FilterChoice(..), Focus, OpenFile)
import Tree exposing (Lineage(..), Tree)
import View.Controls as Controls
import View.PersonCombobox as PersonCombobox


view : OpenFile -> List (Html Msg)
view file =
    -- Lazy because a big tree has many names to search.
    [ Html.Lazy.lazy4 viewSettings file.tree file.generationCount file.focus file.filterSearch ]


viewSettings : Tree -> Int -> Maybe Focus -> Maybe Search -> Html Msg
viewSettings tree generationCount focus filterSearch =
    Html.div [ Attr.class "filter-settings grid gap-3 md:grid-cols-3" ]
        (choice "People"
            (Maybe.map .lineage focus)
            ChooseLineage
            [ ( "Everyone", Nothing )
            , ( "Ancestors of…", Just Ancestors )
            , ( "Descendants of…", Just Descendants )
            , ( "Ancestors and descendants of…", Just Both )
            ]
            :: (case focus of
                    Nothing ->
                        []

                    Just { on, generationsAway } ->
                        [ PersonCombobox.view
                            { idPrefix = "filter"
                            , people = Dict.values tree.people
                            , search = filterSearch |> Maybe.withDefault (NameSearch.startingWith (Tree.person on tree |> Maybe.map Tree.fullName |> Maybe.withDefault ""))
                            , isChosen = filterSearch == Nothing
                            , onType = TypeFilterName
                            , onHighlight = HighlightFilterSuggestion
                            , onChoose = ChooseFilter << ChooseRelativesOf
                            }
                            -- Empty to type in, without having to delete who is chosen first.
                            [ Events.onFocus (TypeFilterName ""), Events.onBlur LeaveFilterName ]
                        , choice "Generations away"
                            generationsAway
                            ChooseGenerationsAway
                            (( "All", Nothing )
                                :: (List.range 1 (max (generationCount - 1) (Maybe.withDefault 1 generationsAway))
                                        |> List.map (\generations -> ( "Up to " ++ String.fromInt generations, Just generations ))
                                   )
                            )
                        ]
               )
        )


choice : String -> a -> (a -> FilterChoice) -> List ( String, a ) -> Html Msg
choice label chosen choose =
    Controls.select { chosen = chosen, onChoose = ChooseFilter << choose } >> Controls.labelled label
