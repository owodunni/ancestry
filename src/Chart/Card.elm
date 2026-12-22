module Chart.Card exposing (birthAndDeathPlaces, sizeOf, surnameColourClasses, view)

import Dict exposing (Dict)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge exposing (Level(..))
import Layout exposing (Size)
import Layout.Lines exposing (Box)
import Tree exposing (Death(..), Person, PersonId, Tree)
import Ui exposing (px)


type alias CardContent =
    { level : Level
    , photoUrl : Maybe String
    , nee : Maybe String
    , places : Maybe String
    , occupation : Maybe String
    , story : Maybe String
    }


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


view : (PersonId -> msg) -> Tree -> Maybe PersonId -> Bool -> Dict String ( String, String ) -> Person -> Box -> Html msg
view onSelect tree selectedId faded surnameStyles p box =
    let
        shown : CardContent
        shown =
            cardContent tree p

        selected : Bool
        selected =
            selectedId == Just p.id

        line : String -> String -> Html msg
        line class text =
            Html.span [ Attr.class ("card-line " ++ class) ] [ Html.text text ]

        optional : (a -> Html msg) -> Maybe a -> List (Html msg)
        optional toHtml value =
            value |> Maybe.map (\v -> [ toHtml v ]) |> Maybe.withDefault []

        surnameStyle : (( String, String ) -> String) -> String -> String
        surnameStyle pick name =
            Dict.get name surnameStyles |> Maybe.map pick |> Maybe.withDefault ""

        surname : String -> Html msg
        surname name =
            Html.span [ Attr.class (surnameStyle Tuple.first name) ] [ Html.text name ]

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
            , ( surnameStyle Tuple.second p.birthSurname, True )
            , ( "is-selected", selected )
            , ( "is-faded", faded )
            ]
        , Attr.attribute "aria-pressed" (Ui.boolAttribute selected)
        , Attr.style "left" (px box.x)
        , Attr.style "top" (px box.y)
        , Attr.style "width" (px box.width)
        , Attr.style "height" (px box.height)
        , Attr.title (p.given ++ " " ++ p.surname ++ ", " ++ Tree.lifespan p)
        , Events.onClick (onSelect p.id)
        ]
        ((case shown.photoUrl of
            Just url ->
                [ Html.img [ Attr.class "photo card-detail", Attr.src url, Attr.alt "" ] [] ]

            Nothing ->
                []
         )
            ++ [ Html.span [ Attr.class "flex min-w-0 flex-1 flex-col" ]
                    (Html.span [ Attr.class "card-line card-short", Attr.attribute "aria-hidden" "true" ]
                        [ Html.text (List.head (String.words p.given) |> Maybe.map (\first -> first ++ " ") |> Maybe.withDefault ""), surname p.surname ]
                        :: Html.span [ Attr.class "card-line card-name" ] (Html.text (p.given ++ " ") :: surname p.surname :: star)
                        :: optional (\name -> Html.span [ Attr.class "card-line card-detail text-ink-soft italic" ] [ Html.text "née ", surname name ]) shown.nee
                        ++ [ line "card-dates" (Tree.lifespan p) ]
                        ++ optional (line "card-detail text-ink-soft") shown.places
                        ++ optional (line "card-detail text-ink-soft") shown.occupation
                        ++ optional (\story -> Html.span [ Attr.class "card-story card-detail" ] [ Html.text story ]) shown.story
                    )
               ]
        )


surnameColourClasses : Tree -> Dict String ( String, String )
surnameColourClasses tree =
    let
        -- Written out in full so that Tailwind finds them.
        classes : List ( String, String )
        classes =
            [ ( "text-surname-1", "house-1" )
            , ( "text-surname-2", "house-2" )
            , ( "text-surname-3", "house-3" )
            , ( "text-surname-4", "house-4" )
            , ( "text-surname-5", "house-5" )
            , ( "text-surname-6", "house-6" )
            ]
    in
    Tree.surnames tree
        |> List.indexedMap (\index name -> ( name, List.drop (modBy 6 index) classes |> List.head |> Maybe.withDefault ( "", "" ) ))
        |> Dict.fromList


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


birthAndDeathPlaces : Person -> Maybe String
birthAndDeathPlaces p =
    let
        birthOrChristeningPlace : Maybe String
        birthOrChristeningPlace =
            Tree.firstKnown [ p.birthPlace, p.christening.place ]

        deathPlace : Maybe String
        deathPlace =
            case p.death of
                Died { death } ->
                    death.place

                Living ->
                    Nothing
    in
    case ( birthOrChristeningPlace, deathPlace ) of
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
