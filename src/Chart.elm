module Chart exposing (Config, lifespan, sizeOf, view)

{-| Draws a laid-out tree. Each person is a card: a box on the chart with
their name and dates, plus more lines the more we know about them. Lines
between the cards join partners and lead down to their children.
-}

import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge exposing (Level(..))
import Layout exposing (Box, Layout, Segment, Size)
import Svg
import Svg.Attributes as SvgAttr
import Tree exposing (Death(..), Person, PersonId, Tree)



-- TYPES


type alias Config msg =
    { tree : Tree
    , layout : Layout
    , selected : Maybe PersonId
    , onSelect : PersonId -> msg
    }


{-| The lines on one person's card. Which of them are filled in depends on
the card's level: a sparse card shows only the name and dates, a featured
one everything we have.
-}
type alias CardContent =
    { level : Level
    , photoUrl : Maybe String
    , nee : Maybe String
    , places : Maybe String
    , occupation : Maybe String
    , story : Maybe String
    }



-- VIEW


view : Config msg -> Html msg
view config =
    Html.div
        [ Attr.class "relative"
        , Attr.style "width" (px config.layout.width)
        , Attr.style "height" (px config.layout.height)
        ]
        (viewConnectors config.layout
            :: (config.tree.people
                    |> Dict.values
                    |> List.filterMap
                        (\p ->
                            Dict.get p.id config.layout.boxes
                                |> Maybe.map (viewCard config p)
                        )
               )
        )


{-| All the lines, as one SVG drawing behind the cards: one path for each
marriage and each line of descent.
-}
viewConnectors : Layout -> Html msg
viewConnectors layout =
    Svg.svg
        [ SvgAttr.class "connectors absolute inset-0"
        , SvgAttr.width (String.fromFloat layout.width)
        , SvgAttr.height (String.fromFloat layout.height)
        , SvgAttr.viewBox ("0 0 " ++ String.fromFloat layout.width ++ " " ++ String.fromFloat layout.height)
        , Attr.attribute "aria-hidden" "true"
        ]
        (List.map
            (\connector ->
                Svg.path
                    [ SvgAttr.d (String.join " " (List.map pathOf connector.segments))
                    , SvgAttr.class "connector"
                    ]
                    []
            )
            layout.connectors
        )


viewCard : Config msg -> Person -> Box -> Html msg
viewCard config p box =
    let
        shown : CardContent
        shown =
            cardContent config.tree p

        selected : Bool
        selected =
            config.selected == Just p.id

        line : String -> String -> Html msg
        line class text =
            Html.span [ Attr.class ("card-line " ++ class) ] [ Html.text text ]

        optional : (a -> Html msg) -> Maybe a -> List (Html msg)
        optional toHtml value =
            value |> Maybe.map (\v -> [ toHtml v ]) |> Maybe.withDefault []

        surname : String -> Html msg
        surname name =
            Html.span [ Attr.class (surnameClass config.tree name) ] [ Html.text name ]

        star : List (Html msg)
        star =
            if p.featured then
                [ Html.span [ Attr.class "text-gold" ]
                    [ Html.span [ Attr.attribute "aria-hidden" "true" ] [ Html.text " ★" ]
                    , Html.span [ Attr.class "sr-only" ] [ Html.text " (featured)" ]
                    ]
                ]

            else
                []
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.classList
            [ ( "card", True )
            , ( "card--" ++ levelName shown.level, True )
            , ( "is-selected", selected )
            ]
        , ariaPressed selected
        , Attr.style "left" (px box.x)
        , Attr.style "top" (px box.y)
        , Attr.style "width" (px box.width)
        , Attr.style "height" (px box.height)
        , Events.onClick (config.onSelect p.id)
        ]
        ((case shown.photoUrl of
            Just url ->
                [ Html.img [ Attr.class "photo", Attr.src url, Attr.alt "" ] [] ]

            Nothing ->
                []
         )
            ++ [ Html.span [ Attr.class "flex min-w-0 flex-1 flex-col" ]
                    (Html.span [ Attr.class "card-line card-name" ] (Html.text (p.given ++ " ") :: surname p.surname :: star)
                        :: optional (\name -> Html.span [ Attr.class "card-line text-ink-soft italic" ] [ Html.text "née ", surname name ]) shown.nee
                        ++ [ line "" (lifespan p) ]
                        ++ optional (line "text-ink-soft") shown.places
                        ++ optional (line "text-ink-soft") shown.occupation
                        ++ optional (\story -> Html.span [ Attr.class "card-story" ] [ Html.text story ]) shown.story
                    )
               ]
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



-- SIZE


{-| A card's size, from the lines it shows. The numbers match the padding
and line heights in style.css.
-}
sizeOf : Tree -> Person -> Size
sizeOf tree p =
    let
        shown : CardContent
        shown =
            cardContent tree p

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
                - (if shown.photoUrl /= Nothing then
                    62

                   else
                    0
                  )

        lineHeight : Float
        lineHeight =
            18

        ifShown : Maybe a -> Float
        ifShown value =
            if value == Nothing then
                0

            else
                lineHeight

        storyHeight : String -> Float
        storyHeight story =
            4 + lineHeight * toFloat (clamp 1 3 (ceiling (toFloat (String.length story) * 6.5 / textWidth)))

        textHeight : Float
        textHeight =
            List.sum
                [ 21
                , ifShown shown.nee
                , lineHeight
                , ifShown shown.places
                , ifShown shown.occupation
                , shown.story |> Maybe.map storyHeight |> Maybe.withDefault 0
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
            + (if shown.photoUrl /= Nothing then
                max 64 textHeight

               else
                textHeight
              )
        )



-- HELPERS


cardContent : Tree -> Person -> CardContent
cardContent tree p =
    let
        level : Level
        level =
            Knowledge.featuredOrLevelFromFactsKnown tree p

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
    , photoUrl = only (level == Featured || level == Full) p.photoUrl
    , nee = only (p.birthSurname /= p.surname) (Just p.birthSurname)
    , places = only detailed (birthAndDeathPlaces p)
    , occupation = only detailed p.occupation
    , story = only (level == Featured) p.story
    }


{-| Each surname keeps one colour wherever it appears. The colours are
text-surname-1 to text-surname-6 in the theme in style.css.
-}
surnameClass : Tree -> String -> String
surnameClass tree name =
    let
        classes : List String
        classes =
            [ "text-surname-1", "text-surname-2", "text-surname-3", "text-surname-4", "text-surname-5", "text-surname-6" ]

        index : Int
        index =
            Tree.surnames tree
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, s ) -> s == name)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault 0
    in
    classes
        |> List.drop (modBy (List.length classes) index)
        |> List.head
        |> Maybe.withDefault ""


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


{-| Where someone was born and died, as one line for their card:

  - "Leeds" when born and died in the same place, or only the birthplace is known
  - "Leeds → York" when born in one place and died in another
  - "† York" when only the place of death is known
  - Nothing when neither is known

-}
birthAndDeathPlaces : Person -> Maybe String
birthAndDeathPlaces p =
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


{-| Tells screen readers whether a card is pressed, that is selected.
ARIA takes the words "true" and "false", and Html.Attributes has no
helper for aria-pressed, so we write them out.
-}
ariaPressed : Bool -> Html.Attribute msg
ariaPressed pressed =
    Attr.attribute "aria-pressed"
        (if pressed then
            "true"

         else
            "false"
        )


px : Float -> String
px n =
    String.fromFloat n ++ "px"
