module Chart exposing (Config, ZoomDetail(..), lifespan, sizeOf, view, zoomDetail)

{-| Draws a laid-out tree. Each person is a card: a box on the chart with
their name and dates, plus more lines the more we know about them. Partners'
cards are joined, with their marriage hung below, and lines lead down to
their children.
-}

import Branch exposing (Branch)
import Camera exposing (Camera)
import Date
import Dict exposing (Dict)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Knowledge exposing (Level(..))
import Layout exposing (Box, Connector, GenerationBand, Layout, Segment, Size)
import Set exposing (Set)
import Svg
import Svg.Attributes as SvgAttr
import Tree exposing (Death(..), Divorce(..), Family, Marriage, Person, PersonId, Tree)



-- TYPES


type alias Config msg =
    { tree : Tree
    , layout : Layout
    , selected : Maybe PersonId
    , onSelect : PersonId -> msg
    , branchToggles : List Branch.Toggle
    , onToggleBranch : Branch -> msg
    , camera : Camera
    , settledZoom : Float
    , moving : Bool
    }


type ZoomDetail
    = AllDetails
    | NamesOnly
    | ShapeOnly


zoomDetail : Float -> ZoomDetail
zoomDetail zoomLevel =
    if zoomLevel >= 0.6 then
        AllDetails

    else if zoomLevel >= 0.25 then
        NamesOnly

    else
        ShapeOnly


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
    Html.div [ Attr.class "absolute inset-0" ]
        [ viewBirthYearBands config.camera config.layout.bands
        , Html.div
            [ Attr.classList
                [ ( "chart chart--" ++ zoomDetailName (zoomDetail config.settledZoom), True )
                , ( "is-moving", config.moving )
                ]

            -- Attr.style cannot set custom properties such as --settled-zoom.
            , Attr.attribute "style"
                ("width:"
                    ++ px config.layout.width
                    ++ ";height:"
                    ++ px config.layout.height
                    ++ ";--settled-zoom:"
                    ++ String.fromFloat config.settledZoom
                    ++ ";transform:translate("
                    ++ px config.camera.x
                    ++ ","
                    ++ px config.camera.y
                    ++ ") scale("
                    ++ String.fromFloat config.camera.zoom
                    ++ ")"
                )
            ]
            -- Lazy so that panning and zooming leave the cards alone.
            [ Html.Lazy.lazy6 viewDrawing config.onSelect config.onToggleBranch config.tree config.layout config.branchToggles config.selected ]
        ]


viewDrawing : (PersonId -> msg) -> (Branch -> msg) -> Tree -> Layout -> List Branch.Toggle -> Maybe PersonId -> Html msg
viewDrawing onSelect onToggleBranch tree layout branchToggles selected =
    let
        styles : Dict String ( String, String )
        styles =
            surnameColourClasses tree

        isFaded : PersonId -> Bool
        isFaded =
            case selected of
                Just id ->
                    let
                        line : Set PersonId
                        line =
                            Tree.directLine id tree
                    in
                    \other -> not (Set.member other line)

                Nothing ->
                    \_ -> False
    in
    Html.div [ Attr.class "absolute inset-0" ]
        (viewConnectors isFaded layout
            :: List.filterMap (viewMarriage isFaded layout.boxes) tree.families
            ++ (tree.people
                    |> Dict.values
                    |> List.filterMap
                        (\p ->
                            Dict.get p.id layout.boxes
                                |> Maybe.map (viewCard onSelect tree selected (isFaded p.id) styles p)
                        )
               )
            ++ List.map (viewBranchToggle onToggleBranch) branchToggles
        )


{-| Drawn in the view, not on the chart, so they run right across it.
-}
viewBirthYearBands : Camera -> List GenerationBand -> Html msg
viewBirthYearBands camera bands =
    Html.div [ Attr.class "bands", Attr.attribute "aria-hidden" "true" ]
        (List.map
            (\band ->
                Html.div
                    [ Attr.class "band"
                    , Attr.style "top" (px (camera.y + band.top * camera.zoom))
                    , Attr.style "height" (px (band.height * camera.zoom))
                    ]
                    [ case band.typicalBirthYear of
                        Just year ->
                            if band.height * camera.zoom < bandLabelHeight then
                                Html.text ""

                            else
                                Html.span [ Attr.class "band-label" ] [ Html.text ("born c. " ++ String.fromInt (year // 10 * 10)) ]

                        Nothing ->
                            Html.text ""
                    ]
            )
            bands
        )


{-| Matches `.band-label` in style.css.
-}
bandLabelHeight : Float
bandLabelHeight =
    17


{-| A line stays bright only where it joins two people on the direct line.
-}
viewConnectors : (PersonId -> Bool) -> Layout -> Html msg
viewConnectors isFaded layout =
    let
        colours : Dict (List PersonId) Int
        colours =
            familyColours layout

        colourOf : Connector -> String
        colourOf connector =
            "line-" ++ String.fromInt (Dict.get connector.family colours |> Maybe.withDefault 0)
    in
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
                    , SvgAttr.class
                        (String.join " "
                            [ "connector"
                            , colourOf connector
                            , if joinsTheLine isFaded connector.people then
                                ""

                              else
                                "is-faded"
                            ]
                        )
                    ]
                    []
            )
            layout.connectors
        )


joinsTheLine : (PersonId -> Bool) -> List PersonId -> Bool
joinsTheLine isFaded people =
    List.length (List.filter (not << isFaded) people) >= 2


viewMarriage : (PersonId -> Bool) -> Dict PersonId Box -> Family -> Maybe (Html msg)
viewMarriage isFaded boxes family =
    if family.marriage == Tree.unknownMarriage || List.length (List.filter (\p -> Dict.member p boxes) family.partners) < 2 then
        Nothing

    else
        Layout.descentStart boxes family
            |> Maybe.map
                (\( x, y ) ->
                    Html.span
                        [ Attr.classList [ ( "marriage", True ), ( "is-faded", not (joinsTheLine isFaded family.partners) ) ]
                        , Attr.style "left" (px x)
                        , Attr.style "top" (px y)
                        , Attr.attribute "role" "img"
                        , Attr.attribute "aria-label" (marriageInWords family.marriage)
                        , Attr.title (marriageInWords family.marriage)
                        ]
                        [ weddingRings, Html.text (marriageYears family.marriage) ]
                )


viewBranchToggle : (Branch -> msg) -> Branch.Toggle -> Html msg
viewBranchToggle onToggle toggle =
    let
        ( action, sign ) =
            if toggle.hidden then
                ( "Show", "M4 8h8M8 4v8" )

            else
                ( "Hide", "M4 8h8" )

        ( relatives, place ) =
            case toggle.branch of
                Branch.AncestorsOf _ ->
                    ( "ancestors", "branch-toggle--above" )

                Branch.DescendantsOf _ ->
                    ( "descendants", "branch-toggle--below" )

        label : String
        label =
            action ++ " " ++ relatives ++ " of " ++ toggle.name
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.classList [ ( "branch-toggle " ++ place, True ), ( "is-hiding", toggle.hidden ) ]
        , Attr.style "left" (px toggle.x)
        , Attr.style "top" (px toggle.y)
        , Attr.attribute "aria-label" label
        , Attr.title label
        , Events.onClick (onToggle toggle.branch)
        ]
        [ Svg.svg [ SvgAttr.viewBox "0 0 16 16", SvgAttr.width "16", SvgAttr.height "16", Attr.attribute "aria-hidden" "true" ]
            [ Svg.path [ SvgAttr.d sign, SvgAttr.fill "none", SvgAttr.stroke "currentColor", SvgAttr.strokeWidth "2" ] [] ]
        ]


weddingRings : Html msg
weddingRings =
    Svg.svg [ SvgAttr.viewBox "0 0 18 12", SvgAttr.width "18", SvgAttr.height "12", SvgAttr.class "shrink-0" ]
        (List.map
            (\cx -> Svg.circle [ SvgAttr.cx cx, SvgAttr.cy "6", SvgAttr.r "4.5", SvgAttr.fill "none", SvgAttr.stroke "currentColor", SvgAttr.strokeWidth "1.5" ] [])
            [ "6", "12" ]
        )


{-| "1923", "1923 – 1931" once divorced, or nothing when no year is known.
-}
marriageYears : Marriage -> String
marriageYears marriage =
    let
        married : Maybe Int
        married =
            Maybe.andThen Date.year marriage.date
    in
    case marriage.divorce of
        Divorced date ->
            yearOrUnknown married ++ " – " ++ yearOrUnknown (Maybe.andThen Date.year date)

        NotDivorced ->
            Maybe.map String.fromInt married |> Maybe.withDefault ""


marriageInWords : Marriage -> String
marriageInWords marriage =
    let
        divorced : Maybe String
        divorced =
            case marriage.divorce of
                Divorced date ->
                    Tree.joinKnown " " [ Just "divorced", Maybe.map Date.toText date ]

                NotDivorced ->
                    Nothing
    in
    Tree.joinKnown ", " [ Tree.joinKnown " " [ Just "Married", Maybe.map Date.toText marriage.date ], marriage.place, divorced ]
        |> Maybe.withDefault "Married"


viewCard : (PersonId -> msg) -> Tree -> Maybe PersonId -> Bool -> Dict String ( String, String ) -> Person -> Box -> Html msg
viewCard onSelect tree selectedId faded surnameStyles p box =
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
        , ariaPressed selected
        , Attr.style "left" (px box.x)
        , Attr.style "top" (px box.y)
        , Attr.style "width" (px box.width)
        , Attr.style "height" (px box.height)
        , Attr.title (p.given ++ " " ++ p.surname ++ ", " ++ lifespan p)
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
                        ++ [ line "card-dates" (lifespan p) ]
                        ++ optional (line "card-detail text-ink-soft") shown.places
                        ++ optional (line "card-detail text-ink-soft") shown.occupation
                        ++ optional (\story -> Html.span [ Attr.class "card-story card-detail" ] [ Html.text story ]) shown.story
                    )
               ]
        )


{-| One of six colours for each family's lines, numbered in reading order of
where the parents sit, so that families side by side never share a colour.
-}
familyColours : Layout -> Dict (List PersonId) Int
familyColours layout =
    layout.connectors
        |> List.map .family
        |> Set.fromList
        |> Set.toList
        |> List.filterMap
            (\family ->
                family
                    |> List.filterMap (\p -> Dict.get p layout.boxes)
                    |> List.head
                    |> Maybe.map (\box -> ( ( box.y, box.x ), family ))
            )
        |> List.sort
        |> List.indexedMap (\index ( _, family ) -> ( family, modBy 6 index + 1 ))
        |> Dict.fromList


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


zoomDetailName : ZoomDetail -> String
zoomDetailName detail =
    case detail of
        AllDetails ->
            "close"

        NamesOnly ->
            "names"

        ShapeOnly ->
            "shape"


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
    case p.death of
        Living ->
            "born " ++ yearOrUnknown (Tree.birthYear p)

        Died _ ->
            yearOrUnknown (Tree.birthYear p) ++ " – " ++ yearOrUnknown (Tree.deathYear p)


yearOrUnknown : Maybe Int -> String
yearOrUnknown =
    Maybe.map String.fromInt >> Maybe.withDefault "?"


{-| Where someone was born and died, as one line for their card:

  - "Leeds" when born and died in the same place, or only the birthplace is known
  - "Leeds → York" when born in one place and died in another
  - "† York" when only the place of death is known
  - Nothing when neither is known

-}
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
