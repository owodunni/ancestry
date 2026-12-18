module Main exposing (Highlight(..), Model, Msg(..), init, main, update, view)

import Browser
import Chart
import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge exposing (Level(..))
import Layout
import Sample
import Set exposing (Set)
import Tree exposing (Person, Tree)


main : Program () Model Msg
main =
    Browser.sandbox { init = init, update = update, view = view }



-- MODEL


type alias Model =
    { tree : Tree
    , selected : String
    , highlight : Highlight
    }


type Highlight
    = Everyone
    | DirectLine
    | Surname String
    | NeedsResearch


init : Model
init =
    { tree = Sample.tree
    , selected = "william"
    , highlight = Everyone
    }



-- UPDATE


type Msg
    = Select String
    | SetFeatured String Bool
    | ToggleHighlight Highlight


update : Msg -> Model -> Model
update msg model =
    case msg of
        Select id ->
            { model | selected = id }

        SetFeatured id featured ->
            { model | tree = Tree.setFeatured id featured model.tree }

        ToggleHighlight highlight ->
            { model
                | highlight =
                    if model.highlight == highlight then
                        Everyone

                    else
                        highlight
            }


{-| Who stays lit, or Nothing when everyone is shown.
-}
lit : Model -> Maybe (Set String)
lit model =
    case model.highlight of
        Everyone ->
            Nothing

        DirectLine ->
            Just (Set.insert model.tree.home (Tree.ancestors model.tree.home model.tree))

        Surname name ->
            Just (Tree.bearersOfSurname name model.tree)

        NeedsResearch ->
            model.tree.people
                |> Dict.filter (\_ p -> Knowledge.documentedLevel model.tree p == Sparse)
                |> Dict.keys
                |> Set.fromList
                |> Just



-- VIEW


view : Model -> Html Msg
view model =
    let
        home : Maybe Person
        home =
            Tree.person model.tree.home model.tree
    in
    Html.div [ Attr.class "app" ]
        [ Html.header [ Attr.class "app-header" ]
            [ Html.div []
                [ Html.h1 [] [ Html.text (home |> Maybe.map (\p -> p.given ++ " " ++ p.surname ++ "’s family") |> Maybe.withDefault "Family tree") ]
                , Html.p [ Attr.class "subtitle" ] [ Html.text (summary model.tree) ]
                ]
            , viewHighlights model home
            ]
        , Html.main_ [ Attr.class "workspace" ]
            [ Html.section [ Attr.class "chart-scroll", Attr.attribute "aria-label" "Family tree" ]
                [ Chart.view
                    { tree = model.tree
                    , layout = Layout.layout (Chart.sizeOf model.tree) model.tree
                    , selected = model.selected
                    , lit = lit model
                    , onSelect = Select
                    }
                ]
            , Tree.person model.selected model.tree
                |> Maybe.map (viewPanel model.tree)
                |> Maybe.withDefault (Html.text "")
            ]
        , viewLegend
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


viewHighlights : Model -> Maybe Person -> Html Msg
viewHighlights model home =
    let
        chip : String -> Highlight -> Html Msg
        chip label highlight =
            Html.button
                [ Attr.type_ "button"
                , Attr.class "chip"
                , Attr.attribute "aria-pressed" (boolString (model.highlight == highlight))
                , Events.onClick (ToggleHighlight highlight)
                ]
                [ Html.text label ]

        status : String
        status =
            case ( model.highlight, lit model ) of
                ( DirectLine, Just people ) ->
                    "Direct ancestors of " ++ (home |> Maybe.map .given |> Maybe.withDefault "") ++ " · " ++ count people

                ( Surname name, Just people ) ->
                    "Everyone who bore the name " ++ name ++ " · " ++ count people

                ( NeedsResearch, Just people ) ->
                    "Little known so far · " ++ count people

                _ ->
                    "Highlight a line, a surname, or who needs research"

        count : Set String -> String
        count people =
            String.fromInt (Set.size people) ++ " people"
    in
    Html.div [ Attr.class "highlights" ]
        [ Html.div [ Attr.class "chips", Attr.attribute "role" "group", Attr.attribute "aria-label" "Highlight" ]
            (chip ((home |> Maybe.map .given |> Maybe.withDefault "Home") ++ "’s direct line") DirectLine
                :: List.map (\name -> chip name (Surname name)) (Tree.surnames model.tree)
                ++ [ chip "Needs research" NeedsResearch ]
            )
        , Html.p [ Attr.class "status", Attr.attribute "aria-live" "polite" ] [ Html.text status ]
        ]


viewPanel : Tree -> Person -> Html Msg
viewPanel tree p =
    let
        facts : List Knowledge.Fact
        facts =
            Knowledge.facts tree p
    in
    Html.aside [ Attr.class "panel", Attr.attribute "aria-label" "Selected person" ]
        [ Html.div [ Attr.class "panel-head" ]
            [ Html.span [ Attr.class "photo photo--large", Attr.attribute "aria-hidden" "true" ] []
            , Html.div []
                [ Html.h2 [] [ Html.text (p.given ++ " " ++ p.surname) ]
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
        , Html.label [ Attr.class "feature" ]
            [ Html.input [ Attr.type_ "checkbox", Attr.checked p.featured, Events.onCheck (SetFeatured p.id) ] []
            , Html.text "Feature on the chart"
            ]
        , Html.p [ Attr.class "hint" ] [ Html.text "Featured people get a full card with their story, however much else is known." ]
        , Html.h3 [] [ Html.text ("What we know · " ++ String.fromInt (Knowledge.knownCount facts) ++ " of " ++ String.fromInt (List.length facts)) ]
        , Html.dl [ Attr.class "facts" ]
            (List.concatMap
                (\fact ->
                    [ Html.dt [] [ Html.text fact.label ]
                    , Html.dd [ Attr.classList [ ( "is-unknown", not fact.known ) ] ] [ Html.text fact.value ]
                    ]
                )
                facts
            )
        , case p.story of
            Just story ->
                Html.div []
                    [ Html.h3 [] [ Html.text "Story" ]
                    , Html.p [ Attr.class "story" ] [ Html.text story ]
                    ]

            Nothing ->
                Html.text ""
        ]


viewLegend : Html msg
viewLegend =
    Html.footer [ Attr.class "legend" ]
        [ Html.p []
            [ Html.span [ Attr.class "dots", Attr.attribute "aria-hidden" "true" ]
                [ Html.span [ Attr.class "dot dot--known" ] []
                , Html.span [ Attr.class "dot dot--known" ] []
                , Html.span [ Attr.class "dot" ] []
                ]
            , Html.text " Facts known"
            ]
        , Html.p [] [ Html.text "Photo or story and 70% of facts: full card" ]
        , Html.p [] [ Html.text "Half the facts: dates, places and work" ]
        , Html.p [] [ Html.text "Fewer: name and dates" ]
        , Html.p [] [ Html.text "★ Featured" ]
        , Html.p [] [ Html.text "Surnames keep their colour as they pass on" ]
        ]


boolString : Bool -> String
boolString b =
    if b then
        "true"

    else
        "false"
