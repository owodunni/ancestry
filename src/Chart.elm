module Chart exposing (Config, lifespan, sizeOf, view)

{-| Draws a laid-out tree: one card per person, sized by how much we know
about them, and the lines between them.
-}

import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge exposing (Level(..))
import Layout exposing (Box, Layout, Segment, Size)
import Set exposing (Set)
import Svg
import Svg.Attributes as SvgAttr
import Tree exposing (Death(..), Person, Tree)


type alias Config msg =
    { tree : Tree
    , layout : Layout
    , selected : String

    -- Nothing when everyone is shown; otherwise who stays lit.
    , lit : Maybe (Set String)
    , onSelect : String -> msg
    }


{-| What a card shows, which depends on how much we know.
-}
type alias Content =
    { level : Level
    , photo : Bool
    , nee : Maybe String
    , places : Maybe String
    , occupation : Maybe String
    , story : Maybe String
    }


content : Tree -> Person -> Content
content tree p =
    let
        level : Level
        level =
            Knowledge.level tree p

        detailed : Bool
        detailed =
            level /= Sparse

        only : Bool -> Maybe a -> Maybe a
        only condition value =
            if condition then
                value

            else
                Nothing
    in
    { level = level
    , photo = p.hasPhoto && (level == Featured || level == Full)
    , nee = only (p.birthSurname /= p.surname) (Just p.birthSurname)
    , places = only detailed (places p)
    , occupation = only detailed p.occupation
    , story = only (level == Featured) p.story
    }


{-| A card's size, from the lines it shows. The numbers match the padding
and line heights in style.css.
-}
sizeOf : Tree -> Person -> Size
sizeOf tree p =
    let
        shown : Content
        shown =
            content tree p

        width : Float
        width =
            case shown.level of
                Featured ->
                    250

                Full ->
                    230

                Middle ->
                    200

                Sparse ->
                    168

        textWidth : Float
        textWidth =
            width
                - 28
                - (if shown.photo then
                    62

                   else
                    0
                  )

        lineHeight : Float
        lineHeight =
            18

        storyHeight : String -> Float
        storyHeight story =
            4 + lineHeight * toFloat (clamp 1 3 (ceiling (toFloat (String.length story) * 6.5 / textWidth)))

        textHeight : Float
        textHeight =
            List.sum
                [ 21
                , if shown.nee == Nothing then
                    0

                  else
                    lineHeight
                , lineHeight
                , if shown.places == Nothing then
                    0

                  else
                    lineHeight
                , if shown.occupation == Nothing then
                    0

                  else
                    lineHeight
                , shown.story |> Maybe.map storyHeight |> Maybe.withDefault 0
                , 12
                ]

        frame : Float
        frame =
            case shown.level of
                Featured ->
                    24

                Sparse ->
                    14

                _ ->
                    22
    in
    Size width
        (frame
            + (if shown.photo then
                max 64 textHeight

               else
                textHeight
              )
        )


{-| Each surname keeps one colour wherever it appears.
-}
surnameColour : Tree -> String -> String
surnameColour tree name =
    let
        palette : List String
        palette =
            [ "#a0522d", "#1f6f7a", "#3d6aa8", "#2f7a4b", "#7a3e6e", "#6b6b1f" ]

        index : Int
        index =
            Tree.surnames tree
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, s ) -> s == name)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0
    in
    palette
        |> List.drop (modBy (List.length palette) index)
        |> List.head
        |> Maybe.withDefault "#2b2620"


view : Config msg -> Html msg
view config =
    let
        isLit : String -> Bool
        isLit id =
            config.lit |> Maybe.map (Set.member id) |> Maybe.withDefault True
    in
    Html.div
        [ Attr.class "chart"
        , Attr.style "width" (px config.layout.width)
        , Attr.style "height" (px config.layout.height)
        ]
        (viewConnectors isLit config.layout
            :: (config.tree.people
                    |> Dict.values
                    |> List.filterMap
                        (\p ->
                            Dict.get p.id config.layout.boxes
                                |> Maybe.map (viewCard config (isLit p.id) p)
                        )
               )
        )


{-| All the lines, as one SVG drawing behind the cards: one path for each
marriage and each line of descent.
-}
viewConnectors : (String -> Bool) -> Layout -> Html msg
viewConnectors isLit layout =
    Svg.svg
        [ SvgAttr.class "connectors"
        , SvgAttr.width (String.fromFloat layout.width)
        , SvgAttr.height (String.fromFloat layout.height)
        , SvgAttr.viewBox ("0 0 " ++ String.fromFloat layout.width ++ " " ++ String.fromFloat layout.height)
        , Attr.attribute "aria-hidden" "true"
        ]
        (List.map
            (\connector ->
                Svg.path
                    [ SvgAttr.d (String.join " " (List.map pathOf connector.segments))
                    , SvgAttr.class
                        (if List.all isLit connector.people then
                            "connector"

                         else
                            "connector is-dimmed"
                        )
                    ]
                    []
            )
            layout.connectors
        )


pathOf : Segment -> String
pathOf segment =
    "M"
        ++ String.fromFloat segment.x
        ++ " "
        ++ String.fromFloat segment.y
        ++ (if segment.horizontal then
                " h"

            else
                " v"
           )
        ++ String.fromFloat segment.length


viewCard : Config msg -> Bool -> Person -> Box -> Html msg
viewCard config lit p box =
    let
        shown : Content
        shown =
            content config.tree p

        facts : List Knowledge.Fact
        facts =
            Knowledge.facts config.tree p

        line : String -> String -> Html msg
        line class text =
            Html.span [ Attr.class class ] [ Html.text text ]

        optional : (a -> Html msg) -> Maybe a -> List (Html msg)
        optional toHtml value =
            value |> Maybe.map (\v -> [ toHtml v ]) |> Maybe.withDefault []

        colour : String -> Html.Attribute msg
        colour name =
            Attr.style "color" (surnameColour config.tree name)
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.classList
            [ ( "card", True )
            , ( "card--" ++ levelName shown.level, True )
            , ( "is-selected", p.id == config.selected )
            , ( "is-dimmed", not lit )
            ]
        , Attr.attribute "aria-pressed" (boolString (p.id == config.selected))
        , Attr.style "left" (px box.x)
        , Attr.style "top" (px box.y)
        , Attr.style "width" (px box.width)
        , Attr.style "height" (px box.height)
        , Events.onClick (config.onSelect p.id)
        ]
        ((if shown.photo then
            [ Html.span [ Attr.class "photo", Attr.attribute "aria-hidden" "true" ] [] ]

          else
            []
         )
            ++ [ Html.span [ Attr.class "card-text" ]
                    (Html.span [ Attr.class "card-name" ]
                        ([ Html.text (p.given ++ " ")
                         , Html.span [ colour p.surname ] [ Html.text p.surname ]
                         ]
                            ++ (if p.featured then
                                    [ Html.span [ Attr.class "star" ]
                                        [ Html.span [ Attr.attribute "aria-hidden" "true" ] [ Html.text " ★" ]
                                        , Html.span [ Attr.class "visually-hidden" ] [ Html.text " (featured)" ]
                                        ]
                                    ]

                                else
                                    []
                               )
                        )
                        :: optional (\name -> Html.span [ Attr.class "card-nee" ] [ Html.text "née ", Html.span [ colour name ] [ Html.text name ] ]) shown.nee
                        ++ [ line "card-dates" (lifespan p) ]
                        ++ optional (line "card-detail") shown.places
                        ++ optional (line "card-detail") shown.occupation
                        ++ optional (line "card-story") shown.story
                        ++ [ Html.span [ Attr.class "dots", Attr.attribute "aria-hidden" "true" ]
                                (List.map
                                    (\fact -> Html.span [ Attr.classList [ ( "dot", True ), ( "dot--known", fact.known ) ] ] [])
                                    facts
                                )
                           , Html.span [ Attr.class "visually-hidden" ]
                                [ Html.text
                                    (", " ++ String.fromInt (Knowledge.knownCount facts) ++ " of " ++ String.fromInt (List.length facts) ++ " facts known")
                                ]
                           ]
                    )
               ]
        )


levelName : Level -> String
levelName level =
    case level of
        Featured ->
            "featured"

        Full ->
            "full"

        Middle ->
            "middle"

        Sparse ->
            "sparse"


lifespan : Person -> String
lifespan p =
    let
        year : Maybe Int -> String
        year =
            Maybe.map String.fromInt >> Maybe.withDefault "?"
    in
    case p.death of
        Living ->
            "born " ++ year p.born

        Died died ->
            year p.born ++ " – " ++ year died.year


places : Person -> Maybe String
places p =
    let
        deathPlace : Maybe String
        deathPlace =
            case p.death of
                Died died ->
                    died.place

                Living ->
                    Nothing
    in
    case ( p.birthPlace, deathPlace ) of
        ( Just birth, Just death ) ->
            if birth == death then
                Just birth

            else
                Just (birth ++ " → " ++ death)

        ( Just birth, Nothing ) ->
            Just birth

        ( Nothing, Just death ) ->
            Just ("† " ++ death)

        ( Nothing, Nothing ) ->
            Nothing


boolString : Bool -> String
boolString b =
    if b then
        "true"

    else
        "false"


px : Float -> String
px n =
    String.fromFloat n ++ "px"
