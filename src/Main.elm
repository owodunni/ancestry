module Main exposing (Model, Msg(..), init, main, update, view)

import Browser
import Chart
import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge
import Layout
import Sample
import Set
import Tree exposing (Person, PersonId, Tree)


main : Program () Model Msg
main =
    Browser.sandbox { init = init, update = update, view = view }



-- MODEL


type alias Model =
    { tree : Tree

    -- Whose details are open in the side panel, if anyone's.
    , selected : Maybe PersonId
    }


init : Model
init =
    { tree = Sample.tree
    , selected = Just "william"
    }



-- UPDATE


type Msg
    = Select PersonId
    | SetFeatured PersonId Bool


update : Msg -> Model -> Model
update msg model =
    case msg of
        Select id ->
            { model
                | selected =
                    if model.selected == Just id then
                        Nothing

                    else
                        Just id
            }

        SetFeatured id featured ->
            { model | tree = Tree.setFeatured id featured model.tree }



-- VIEW


view : Model -> Html Msg
view model =
    Html.div [ Attr.class "flex min-h-screen flex-col" ]
        [ Html.header [ Attr.class "border-b border-rule px-8 pt-6 pb-4" ]
            [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ]
                [ Html.text model.tree.name ]
            , Html.p [ Attr.class "mt-1 text-lg text-ink-soft italic" ] [ Html.text (summary model.tree) ]
            ]
        , Html.main_ [ Attr.class "flex min-h-0 flex-1 flex-wrap" ]
            [ Html.section [ Attr.class "min-w-0 flex-[999_1_560px] overflow-auto print:overflow-visible", Attr.attribute "aria-label" "Family tree" ]
                [ Chart.view
                    { tree = model.tree
                    , layout = Layout.layout (Chart.sizeOf model.tree) model.tree
                    , selected = model.selected
                    , onSelect = Select
                    }
                ]
            , model.selected
                |> Maybe.andThen (\id -> Tree.person id model.tree)
                |> Maybe.map (viewPanel model.tree)
                |> Maybe.withDefault (Html.text "")
            ]
        ]


summary : Tree -> String
summary tree =
    let
        generations : Int
        generations =
            Layout.generations tree |> Dict.values |> Set.fromList |> Set.size

        earliest : String
        earliest =
            Dict.values tree.people |> List.filterMap .born |> List.minimum |> Maybe.map String.fromInt |> Maybe.withDefault "?"

        surnames : Int
        surnames =
            List.length (Tree.surnames tree)
    in
    String.fromInt generations ++ " generations · " ++ String.fromInt surnames ++ " surnames · " ++ earliest ++ " – today"


viewPanel : Tree -> Person -> Html Msg
viewPanel tree p =
    Html.aside
        [ Attr.class "flex flex-[1_1_340px] flex-col gap-3.5 border-t border-rule bg-panel p-7 font-sans text-[15px] md:max-w-[420px] md:border-t-0 md:border-l print:hidden"
        , Attr.attribute "aria-label" "Selected person"
        ]
        [ Html.div [ Attr.class "flex items-center gap-4" ]
            ((case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo photo--large", Attr.src url, Attr.alt "" ] [] ]

                Nothing ->
                    []
             )
                ++ [ Html.div [ Attr.class "text-ink-soft" ]
                        [ Html.h2 [ Attr.class "mb-1 font-serif text-[28px]/tight font-bold text-ink" ] [ Html.text (p.given ++ " " ++ p.surname) ]
                        , Html.p [] [ Html.text (Chart.lifespan p) ]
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
        , Html.label [ Attr.class "flex min-h-11 cursor-pointer items-center gap-3 rounded-lg border border-rule bg-card px-3.5 font-medium" ]
            [ Html.input
                [ Attr.type_ "checkbox"
                , Attr.class "size-5 accent-gold"
                , Attr.checked p.featured
                , Events.onCheck (SetFeatured p.id)
                ]
                []
            , Html.text "Feature on the chart"
            ]
        , Html.dl [ Attr.class "grid grid-cols-[auto_1fr]" ]
            (List.concatMap
                (\fact ->
                    [ Html.dt [ Attr.class "border-b border-rule py-1.5 text-ink-soft" ] [ Html.text fact.label ]
                    , Html.dd
                        [ Attr.classList
                            [ ( "border-b border-rule py-1.5 text-right font-medium", True )
                            , ( "text-unknown", not fact.known )
                            ]
                        ]
                        [ Html.text fact.value ]
                    ]
                )
                (Knowledge.factsExceptPhotoAndStory tree p)
            )
        , case p.story of
            Just story ->
                Html.div []
                    [ Html.h3 [ Attr.class "mt-2 text-xs font-semibold tracking-[0.14em] text-ink-soft uppercase" ] [ Html.text "Story" ]
                    , Html.p [ Attr.class "mt-1 font-serif text-lg/snug" ] [ Html.text story ]
                    ]

            Nothing ->
                Html.text ""
        ]
