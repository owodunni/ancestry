module View.PersonEditor exposing (view)

import Dict
import Document exposing (Relative(..))
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Json.Decode as Decode
import MarriageDetail
import Model exposing (Msg(..))
import OpenFile exposing (Draft, LinkForm)
import PersonDetail exposing (Detail(..))
import Tree exposing (Death(..), Divorce(..), Family, Person, Sex(..), Tree)
import Ui exposing (problemAlert, textButton, viewMaybe)
import View.Controls as Controls exposing (FieldKind(..))
import View.LinkForm
import View.RelativeChoices as RelativeChoices


view : Tree -> Maybe String -> Maybe Draft -> LinkForm -> Person -> List (Html Msg)
view tree photoProblem draft linkForm p =
    let
        field : Detail -> Html Msg
        field detail =
            Controls.editorField draft
                { label = (PersonDetail.field detail).label
                , stored = (PersonDetail.field detail).shown p
                , onLeave = SetPersonDetail p.id detail
                , kind =
                    case detail of
                        Story ->
                            Paragraph

                        SourceNotes ->
                            Paragraph

                        Sources ->
                            Number

                        _ ->
                            OneLine
                }

        living : Bool
        living =
            p.death == Living

        birthFamily : Maybe Family
        birthFamily =
            Tree.birthFamily p.id tree

        families : List Family
        families =
            Tree.familiesOf p.id tree

        canAddParent : Bool
        canAddParent =
            Maybe.map (\family -> List.length family.partners < 2) birthFamily |> Maybe.withDefault True
    in
    [ Controls.editorHeading (Tree.fullName p)
    , Controls.twoColumns
        [ field Given
        , field Surname
        , field CallName
        , field BirthSurname
        , viewSexField p
        , field BirthDate
        ]
    , field BirthPlace
    , Controls.twoColumns [ field ChristeningDate, field ChristeningPlace ]
    , Controls.checkboxRow "Living" living (SetLiving p.id)
    , if living then
        Html.text ""

      else
        Controls.twoColumns [ field DeathDate, field DeathPlace, field BurialDate, field BurialPlace ]
    , Controls.twoColumns [ field Occupation, field Sources ]
    , viewPhotoEditor photoProblem p
    , field Story
    , field SourceNotes
    , Html.h3 [ Controls.sectionHeadingClass ] [ Html.text "Family" ]
    , case birthFamily of
        Just family ->
            relativeRow
                { label = "Parents"
                , people = RelativeChoices.peopleIn tree family.partners
                , remove = Unlink family.id p.id
                , removeLabel = "Remove " ++ Tree.fullName p ++ " from their parents"
                }

        Nothing ->
            Html.text ""
    , Html.div [ Attr.class "flex flex-col gap-3" ] (List.map (viewFamily tree draft p) families)
    , Html.div [ Attr.class "flex flex-wrap items-center gap-2", Attr.attribute "role" "group", Attr.attribute "aria-label" "Add a relative" ]
        (Html.span [ Attr.class "text-ink-soft" ] [ Html.text "Add" ]
            :: textButton [ Events.onClick (AddRelative p.id Parent), Attr.disabled (not canAddParent) ] "Parent"
            :: addRelativeButtons p (RelativeChoices.parentOfOnlyThem tree p)
            ++ textButton [ Events.onClick (AddRelative p.id Spouse) ] "Spouse"
            :: textButton [ Events.onClick (AddRelative p.id Sibling), Attr.disabled (birthFamily == Nothing) ] "Sibling"
            :: addRelativeButtons p (RelativeChoices.halfSiblingRelatives tree p ++ RelativeChoices.childWithNobodyElseKnown tree p)
        )

    -- Lazy: sorting everyone for the list is slow in a big tree, and typing redraws.
    , Html.Lazy.lazy3 View.LinkForm.view tree linkForm p
    , Html.button
        [ Attr.type_ "button"
        , Attr.class "mt-2 min-h-11 rounded-lg border border-unknown px-4 font-medium text-unknown"
        , Events.onClick (DeletePerson p.id)
        ]
        [ Html.text ("Delete " ++ Tree.fullName p) ]
    ]


viewPhotoEditor : Maybe String -> Person -> Html Msg
viewPhotoEditor photoProblem p =
    Html.div [ Attr.class "flex flex-col gap-1 text-ink-soft", Attr.attribute "role" "group", Attr.attribute "aria-label" "Photo" ]
        [ Html.text "Photo"
        , Html.div [ Attr.class "flex flex-wrap items-center gap-3" ]
            (case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo", Attr.src url, Attr.alt ("Photo of " ++ Tree.fullName p) ] []
                    , textButton [ Events.onClick (ChoosePhoto p.id) ] "Replace…"
                    , textButton [ Events.onClick (RemovePhoto p.id) ] "Remove"
                    ]

                Nothing ->
                    [ textButton [ Events.onClick (ChoosePhoto p.id) ] "Choose photo…" ]
            )
        , viewMaybe problemAlert photoProblem
        ]


viewSexField : Person -> Html Msg
viewSexField p =
    let
        options : List ( String, Maybe Sex )
        options =
            ( "Unknown", Nothing ) :: List.map (\sex -> ( PersonDetail.sexLabel sex, Just sex )) [ Female, Male, OtherSex ]
    in
    Controls.labelled "Sex"
        (Html.select
            [ Controls.inputClass
            , Events.on "change"
                (Decode.map (\chosen -> SetSex p.id (Dict.fromList options |> Dict.get chosen |> Maybe.andThen identity)) Events.targetValue)
            ]
            (List.map (\( label, sex ) -> Html.option [ Attr.value label, Attr.selected (sex == p.sex) ] [ Html.text label ]) options)
        )


viewFamily : Tree -> Maybe Draft -> Person -> Family -> Html Msg
viewFamily tree draft p family =
    let
        partners : List Person
        partners =
            RelativeChoices.otherPartners tree p family

        field : MarriageDetail.Detail -> Html Msg
        field detail =
            Html.label [ Attr.class "flex items-center justify-between gap-3 text-ink-soft" ]
                [ Html.text (MarriageDetail.field detail).label
                , Html.input
                    (Attr.type_ "text"
                        :: Attr.class "w-44"
                        :: Controls.fieldAttributes draft
                            { id = Controls.fieldId (MarriageDetail.field detail).label ++ "-" ++ family.id
                            , stored = (MarriageDetail.field detail).shown family.marriage
                            , onLeave = SetMarriageDetail family.id detail
                            }
                    )
                    []
                ]

        marriageFields : List (Html Msg)
        marriageFields =
            if List.isEmpty partners then
                []

            else
                [ field MarriageDetail.MarriageDate
                , field MarriageDetail.MarriagePlace
                , field MarriageDetail.MarriageNote
                , Controls.checkboxRow "Divorced" (family.marriage.divorce /= NotDivorced) (SetDivorced family.id)
                ]
                    ++ (if family.marriage.divorce == NotDivorced then
                            []

                        else
                            [ field MarriageDetail.DivorceDate ]
                       )
    in
    Html.div [ Controls.boxClass ]
        (List.map
            (\partner ->
                relativeRow
                    { label = "Spouse"
                    , people = [ partner ]
                    , remove = Unlink family.id partner.id
                    , removeLabel = "Remove " ++ Tree.fullName partner ++ " as spouse"
                    }
            )
            partners
            ++ marriageFields
            ++ List.map
                (\child ->
                    relativeRow
                        { label = "Child"
                        , people = [ child ]
                        , remove = Unlink family.id child.id
                        , removeLabel = "Remove " ++ Tree.fullName child ++ " as child"
                        }
                )
                (RelativeChoices.peopleIn tree family.children)
            ++ [ Html.div []
                    [ textButton
                        [ Events.onClick (AddRelative p.id (Child (Just family.id))) ]
                        ("Add child" ++ RelativeChoices.withPartners partners)
                    ]
               ]
        )


relativeRow : { label : String, people : List Person, remove : Msg, removeLabel : String } -> Html Msg
relativeRow { label, people, remove, removeLabel } =
    Html.div [ Attr.class "flex items-center gap-2" ]
        [ Html.span [ Attr.class "w-16 shrink-0 text-ink-soft" ] [ Html.text label ]
        , Html.span [ Attr.class "flex min-w-0 flex-1 flex-wrap gap-x-2" ]
            (List.map
                (\relative ->
                    Html.button
                        [ Attr.type_ "button"
                        , Attr.class "min-h-11 text-left font-medium underline decoration-rule underline-offset-4"
                        , Events.onClick (Select relative.id)
                        ]
                        [ Html.text (Tree.fullName relative) ]
                )
                people
            )
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "min-h-11 min-w-11 rounded-lg text-ink-soft"
            , Attr.attribute "aria-label" removeLabel
            , Attr.title removeLabel
            , Events.onClick remove
            ]
            [ Html.text "✕" ]
        ]


addRelativeButtons : Person -> List ( String, String, Relative ) -> List (Html Msg)
addRelativeButtons p =
    List.map (\( _, label, relative ) -> textButton [ Events.onClick (AddRelative p.id relative) ] label)
