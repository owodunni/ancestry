module Chart exposing (Config, ZoomDetail(..), view, viewPicture, zoomDetail)

import Branch exposing (Branch)
import Camera exposing (Camera)
import Chart.BranchToggle
import Chart.Card
import Date
import Dict exposing (Dict)
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Layout exposing (GenerationBand, Layout)
import Layout.Block exposing (Chip, ChipAction(..))
import Layout.Lines as Lines exposing (Connector, Segment)
import Set exposing (Set)
import Svg
import Svg.Attributes as SvgAttr
import Tree exposing (Divorce(..), Family, Marriage, PersonId, Tree)
import Ui exposing (px)


type alias Config msg =
    { tree : Tree
    , layout : Layout
    , selected : Maybe PersonId
    , onSelect : PersonId -> msg
    , branchToggles : List Chart.BranchToggle.Toggle
    , onToggleBranch : Branch -> msg
    , chips : List Chip
    , onChip : ChipAction -> msg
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


view : Config msg -> Html msg
view config =
    Html.div [ Attr.class "absolute inset-0" ]
        [ viewBandsAcrossTheView config.camera config.layout.bands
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
            [ Html.Lazy.lazy8 viewDrawing config.onSelect config.onToggleBranch config.onChip config.tree config.layout config.branchToggles config.chips config.selected ]
        ]


{-| The chart at full size with every detail, and nothing to press.
-}
viewPicture :
    { tree : Tree
    , layout : Layout
    , chips : List Chip
    , background : Bool
    , onSelect : PersonId -> msg
    , onToggleBranch : Branch -> msg
    , onChip : ChipAction -> msg
    }
    -> Html msg
viewPicture { tree, layout, chips, background, onSelect, onToggleBranch, onChip } =
    Html.div [ Attr.class "absolute inset-0" ]
        [ if background then
            viewBandsAcrossTheView Camera.initial layout.bands

          else
            Html.text ""
        , Html.Lazy.lazy8 viewDrawing onSelect onToggleBranch onChip tree layout [] chips Nothing
        ]


viewDrawing : (PersonId -> msg) -> (Branch -> msg) -> (ChipAction -> msg) -> Tree -> Layout -> List Chart.BranchToggle.Toggle -> List Chip -> Maybe PersonId -> Html msg
viewDrawing onSelect onToggleBranch onChip tree layout branchToggles chips selected =
    let
        styles : Dict String ( String, String )
        styles =
            Chart.Card.surnameColourClasses tree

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
            :: List.filterMap (viewMarriage isFaded layout) tree.families
            ++ (tree.people
                    |> Dict.values
                    |> List.filterMap
                        (\p ->
                            Dict.get p.id layout.boxes
                                |> Maybe.map (Chart.Card.view onSelect tree selected (isFaded p.id) styles p)
                        )
               )
            ++ List.map (Chart.BranchToggle.view onToggleBranch) branchToggles
            ++ List.map (viewChip onChip tree) chips
        )


viewChip : (ChipAction -> msg) -> Tree -> Chip -> Html msg
viewChip onChip tree chip =
    let
        ( label, description ) =
            case chip.action of
                GoTo id ->
                    Tree.person id tree
                        |> Maybe.map (\p -> ( "↗ " ++ Tree.fullName p, "Go to " ++ Tree.fullName p ))
                        |> Maybe.withDefault ( "↗", "Go to" )

                Unfold _ count ->
                    ( "+" ++ String.fromInt count, "Show " ++ String.fromInt count ++ " more" )
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.class "chip"
        , Attr.style "left" (px chip.box.x)
        , Attr.style "top" (px chip.box.y)
        , Attr.style "width" (px chip.box.width)
        , Attr.style "height" (px chip.box.height)
        , Attr.title description
        , Attr.attribute "aria-label" description
        , Events.onClick (onChip chip.action)
        ]
        [ Html.text label ]


viewBandsAcrossTheView : Camera -> List GenerationBand -> Html msg
viewBandsAcrossTheView camera bands =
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


viewConnectors : (PersonId -> Bool) -> Layout -> Html msg
viewConnectors isFaded layout =
    let
        colours : Dict (List PersonId) Int
        colours =
            familyColoursInReadingOrder layout

        colourOf : Connector -> String
        colourOf connector =
            "line-" ++ String.fromInt (Dict.get connector.partners colours |> Maybe.withDefault 0)

        joinsTwoOnTheDirectLine : Connector -> Bool
        joinsTwoOnTheDirectLine { joins } =
            List.length (List.filter (not << isFaded) joins) >= 2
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
                            , if joinsTwoOnTheDirectLine connector then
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


{-| Left out rather than faded when neither partner is on the direct line, as
the line behind would show through its text.
-}
viewMarriage : (PersonId -> Bool) -> Layout -> Family -> Maybe (Html msg)
viewMarriage isFaded layout family =
    if family.marriage == Tree.unknownMarriage || List.all isFaded family.partners || List.length (List.filter (\p -> Dict.member p layout.boxes) family.partners) < 2 then
        Nothing

    else
        Lines.lineToChildrenStart layout family
            |> Maybe.map
                (\( x, y ) ->
                    Html.span
                        [ Attr.class "marriage"
                        , Attr.style "left" (px x)
                        , Attr.style "top" (px y)
                        , Attr.attribute "role" "img"
                        , Attr.attribute "aria-label" (marriageInWords family.marriage)
                        , Attr.title (marriageInWords family.marriage)
                        ]
                        [ weddingRings, Html.text (marriageYears family.marriage) ]
                )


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
            Tree.yearOrUnknown married ++ " – " ++ Tree.yearOrUnknown (Maybe.andThen Date.year date)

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


{-| One of six colours for each family's lines, numbered in reading order of
where the parents sit, so that families side by side never share a colour.
-}
familyColoursInReadingOrder : Layout -> Dict (List PersonId) Int
familyColoursInReadingOrder layout =
    layout.connectors
        |> List.map .partners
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
pathOf { x1, y1, x2, y2 } =
    "M" ++ String.join " " (List.map String.fromFloat [ x1, y1, x2, y2 ])


zoomDetailName : ZoomDetail -> String
zoomDetailName detail =
    case detail of
        AllDetails ->
            "close"

        NamesOnly ->
            "names"

        ShapeOnly ->
            "shape"
