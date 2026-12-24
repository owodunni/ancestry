module View.PersonPanel exposing (view)

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge
import Model exposing (Msg(..))
import OpenFile exposing (Focus, LayoutStyle(..))
import Tree exposing (Lineage(..), Person, Tree)
import Ui exposing (boolAttribute, textButton)
import View.Controls as Controls


view : Tree -> Maybe Focus -> LayoutStyle -> Person -> List (Html Msg)
view tree focus layoutStyle p =
    let
        focusButton : Lineage -> String -> Html Msg
        focusButton shownLineage label =
            let
                pressed : Bool
                pressed =
                    Maybe.map (\{ on, lineage } -> ( on, lineage )) focus == Just ( p.id, shownLineage )
            in
            Html.button
                [ Attr.type_ "button"
                , Attr.classList
                    [ ( "min-h-11 flex-1 font-medium not-first:border-l not-first:border-rule", True )
                    , ( "bg-ink text-paper", pressed )
                    ]
                , Attr.attribute "aria-pressed" (boolAttribute pressed)
                , Events.onClick
                    (if pressed then
                        ShowWholeTree

                     else
                        FocusOn p.id shownLineage
                    )
                ]
                [ Html.text label ]
    in
    [ Html.div [ Attr.class "flex items-center gap-4" ]
        ((case p.photoUrl of
            Just url ->
                [ Html.img [ Attr.class "photo photo--large", Attr.src url, Attr.alt "" ] [] ]

            Nothing ->
                []
         )
            ++ [ Html.div [ Attr.class "text-ink-soft" ]
                    [ Html.h2 [ Attr.class "mb-1 font-serif text-[28px]/tight font-bold text-ink max-md:hidden" ] [ Html.text (Tree.fullName p) ]
                    , Html.p [] [ Html.text (Tree.lifespan p) ]
                    , Html.p []
                        [ Html.text
                            (if p.birthSurname == p.surname then
                                "Born " ++ p.birthSurname

                             else
                                "Born " ++ p.birthSurname ++ ", " ++ p.surname ++ " by marriage"
                            )
                        ]
                    ]
               ]
        )
    , Controls.checkboxRow "Feature on the chart" p.featured (SetFeatured p.id)
    , Html.div
        [ Attr.class "flex shrink-0 overflow-hidden rounded-lg border border-rule bg-card"
        , Attr.attribute "role" "group"
        , Attr.attribute "aria-label" "Show only"
        ]
        [ focusButton Ancestors "Ancestors"
        , focusButton Descendants "Descendants"
        , focusButton Both "Both"
        ]
    , case layoutStyle of
        Rows ->
            Html.text ""

        PackedStaircase ->
            centreLayoutButtons p.id "staircase" []

        _ ->
            centreLayoutButtons p.id "hourglass" [ textButton [ Events.onClick FoldSideBranches ] "Fold side branches" ]
    , textButton [ Events.onClick (Edit True) ] "Edit details"
    , Controls.factList (Knowledge.factsExceptPhotoAndStory tree p ++ Knowledge.factsNotCountedAsKnowledge tree p)
    , Controls.textSection "Story" p.story
    , Controls.textSection "Source notes" p.sourceNotes
    , Controls.unreadGedcomSection
        (p.unreadGedcom :: List.map .unreadGedcom (Tree.familiesAsPartner p.id tree))
    ]


centreLayoutButtons : Tree.PersonId -> String -> List (Html Msg) -> Html Msg
centreLayoutButtons id layoutName others =
    Html.div [ Attr.class "flex shrink-0 gap-2" ]
        (textButton [ Events.onClick (CentreLayoutOn id), Attr.class "flex-1" ] ("Centre the " ++ layoutName ++ " here") :: others)
