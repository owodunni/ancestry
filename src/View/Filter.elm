module View.Filter exposing (view)

import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Lazy
import Model exposing (Msg(..))
import OpenFile exposing (FilterChoice(..), Focus, OpenFile)
import Tree exposing (Lineage(..), Person, PersonId, Tree)
import View.Controls as Controls


view : OpenFile -> List (Html Msg)
view file =
    -- Lazy because a big tree has many names to sort.
    [ Html.Lazy.lazy3 viewSettings file.tree file.generationCount file.focus ]


viewSettings : Tree -> Int -> Maybe Focus -> Html Msg
viewSettings tree generationCount focus =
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
                        [ choice "Person" on ChooseRelativesOf (everyoneByName tree)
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


everyoneByName : Tree -> List ( String, PersonId )
everyoneByName tree =
    let
        named : Person -> ( String, PersonId )
        named p =
            ( Tree.fullName p ++ ", " ++ Tree.lifespan p, p.id )
    in
    Dict.values tree.people |> List.map named |> List.sortBy Tuple.first
