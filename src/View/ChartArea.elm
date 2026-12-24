module View.ChartArea exposing (chartId, view)

import Camera exposing (Point)
import Chart
import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Model exposing (Dialog(..), Msg(..))
import OpenFile exposing (Focus, LayoutStyle(..), OpenFile)
import PanZoom
import Sheet
import Tree exposing (Lineage(..), Tree)
import Ui exposing (boolAttribute, icon, iconButton, textButton)
import View.Controls as Controls


view : OpenFile -> Html Msg
view ({ treeWithPhotos, layout, focus, panZoom } as file) =
    Html.div [ Attr.class "relative flex max-h-full min-h-0 min-w-0 flex-[999_1_560px]" ]
        [ Html.section
            ([ Attr.id chartId
             , Attr.class "relative min-w-0 flex-1 touch-none overflow-hidden print:overflow-visible"
             , Attr.attribute "aria-label" "Family tree"
             , panOrZoomOnWheel
             , panInsteadOfScrolling
             ]
                ++ panOrPinchOnPointers
            )
            [ Chart.view
                { tree = treeWithPhotos
                , layout = layout
                , selected = OpenFile.selectedPerson file
                , onSelect = Select
                , branchToggles = file.branchToggles
                , onToggleBranch = ToggleBranch
                , chips = file.chips
                , onChip = ChipClicked
                , camera = panZoom.camera
                , settledZoom = panZoom.settledZoom
                , moving = panZoom.moving
                }
            ]
        , if Dict.isEmpty treeWithPhotos.people then
            Html.div [ Attr.class "absolute inset-0 flex items-center justify-center" ]
                [ Controls.placeholderCard AddPerson "Add the first person" ]

          else
            Html.text ""
        , viewToolbar file
        , case List.filterMap identity [ Maybe.andThen (whoseLineage treeWithPhotos) focus, OpenFile.howManyHidden file ] of
            [] ->
                Html.text ""

            partsShown ->
                viewPartShown (String.join " · " partsShown)
        ]


chartId : String
chartId =
    "chart"


viewToolbar : OpenFile -> Html Msg
viewToolbar { openPanel, history, layoutStyle, focus, treeWithPhotos, panZoom } =
    let
        panelOnPhone : Maybe Sheet.Height
        panelOnPhone =
            Maybe.map .height openPanel

        zoom : Float
        zoom =
            panZoom.camera.zoom

        smallButton : Bool -> String -> String -> List (Html.Attribute Msg) -> Html Msg
        smallButton active label path attributes =
            iconButton
                ([ Attr.class "relative min-h-9! min-w-9! rounded-md after:absolute after:-inset-x-0.5 after:-inset-y-1 after:content-['']"
                 , Attr.classList [ ( "bg-ink text-paper", active ) ]
                 , Attr.attribute "aria-label" label
                 , Attr.title label
                 ]
                    ++ attributes
                )
                [ icon path ]

        layoutButton : LayoutStyle -> String -> String -> Html Msg
        layoutButton style label path =
            smallButton (style == layoutStyle)
                label
                path
                [ Events.onClick (UseLayout style), Attr.attribute "aria-pressed" (boolAttribute (style == layoutStyle)) ]
    in
    Html.div
        [ Attr.id "chart-toolbar"
        , Attr.classList
            [ ( "absolute left-4 flex items-center divide-x divide-rule rounded-lg border border-rule bg-card font-sans text-[15px] shadow-sm print:hidden", True )
            , ( "bottom-4", panelOnPhone /= Just Sheet.Peeking )
            , ( "bottom-4 max-md:bottom-24", panelOnPhone == Just Sheet.Peeking )
            , ( "max-md:hidden", List.member panelOnPhone [ Just Sheet.Raised, Just Sheet.FillingTheScreen ] )
            ]
        ]
        [ iconButton [ Events.onClick AddPerson, Attr.attribute "aria-label" "Add person" ] [ icon "M10 4v12M4 10h12" ]
        , Html.div [ Attr.class "flex", Attr.attribute "role" "group", Attr.attribute "aria-label" "Edit" ]
            [ iconButton [ Events.onClick Undo, Attr.disabled (List.isEmpty history.past), Attr.attribute "aria-label" "Undo", Attr.attribute "aria-keyshortcuts" "Control+Z Meta+Z" ]
                [ icon "M8 4 4 8l4 4M4 8h8a4 4 0 0 1 0 8H9" ]
            , iconButton [ Events.onClick Redo, Attr.disabled (List.isEmpty history.future), Attr.attribute "aria-label" "Redo", Attr.attribute "aria-keyshortcuts" "Control+Shift+Z Meta+Shift+Z Control+Y" ]
                [ icon "M12 4l4 4-4 4M16 8H8a4 4 0 0 0 0 8h3" ]
            ]
        , Html.div [ Attr.class "flex divide-x divide-rule max-md:absolute max-md:bottom-full max-md:-left-px max-md:mb-2 max-md:rounded-lg max-md:border max-md:border-rule max-md:bg-card max-md:shadow-sm" ]
            [ Html.div [ Attr.class "flex gap-1 p-1", Attr.attribute "role" "group", Attr.attribute "aria-label" "Layout" ]
                [ layoutButton Rows "Rows by birth year" "M3 4h6v4H3zM11 4h6v4h-6zM3 12h4v4H3zM8 12h4v4H8zM13 12h4v4h-4z"
                , layoutButton Hourglass "Hourglass (prototype)" "M4 3h12l-6 7 6 7H4l6-7z"
                , layoutButton SidewaysHourglass "Sideways hourglass (prototype)" "M3 4v12l7-6 7 6V4l-7 6z"
                , layoutButton PackedStaircase "Packed staircase (prototype)" "M2 16h5v-4h-5zM8 11h4v-4h-4zM13 6h5v-4h-5z"
                ]
            , Html.div [ Attr.class "p-1" ]
                [ smallButton (focus /= Nothing)
                    "Filter"
                    "M3 5h14M6 10h8M9 15h2"
                    [ Events.onClick (OpenDialog Filter), Attr.disabled (Dict.isEmpty treeWithPhotos.people), Attr.attribute "aria-haspopup" "dialog" ]
                ]
            ]
        , Html.div [ Attr.class "flex items-center", Attr.attribute "role" "group", Attr.attribute "aria-label" "Zoom" ]
            [ iconButton [ Events.onClick (ZoomBy (1 / 1.5)), Attr.disabled (zoom <= Camera.minZoom), Attr.attribute "aria-label" "Zoom out" ] [ Html.text "−" ]
            , Html.output [ Attr.class "w-14 text-center tabular-nums", Attr.attribute "aria-live" "polite" ]
                [ Html.text (String.fromInt (round (zoom * 100)) ++ "%") ]
            , iconButton [ Events.onClick (ZoomBy 1.5), Attr.disabled (zoom >= Camera.maxZoom), Attr.attribute "aria-label" "Zoom in" ] [ Html.text "+" ]
            , iconButton [ Events.onClick Fit, Attr.class "border-l border-rule px-3 font-medium" ] [ Html.text "Fit" ]
            ]
        ]


whoseLineage : Tree -> Focus -> Maybe String
whoseLineage tree { on, lineage, generationsAway } =
    Tree.person on tree
        |> Maybe.map
            (\p ->
                Tree.fullName p
                    ++ "’s "
                    ++ (case lineage of
                            Ancestors ->
                                "ancestors"

                            Descendants ->
                                "descendants"

                            Both ->
                                "ancestors and descendants"
                       )
                    ++ (case generationsAway of
                            Just 1 ->
                                ", up to 1 generation away"

                            Just most ->
                                ", up to " ++ String.fromInt most ++ " generations away"

                            Nothing ->
                                ""
                       )
            )


viewPartShown : String -> Html Msg
viewPartShown shown =
    Html.div [ Attr.class "absolute top-4 left-4 flex items-center gap-3 rounded-lg border border-rule bg-card py-1 pr-1 pl-3.5 font-sans text-[15px] shadow-sm print:hidden" ]
        [ Html.p [] [ Html.text shown ]
        , textButton [ Events.onClick ShowWholeTree ] "Show whole tree"
        ]


panOrZoomOnWheel : Html.Attribute Msg
panOrZoomOnWheel =
    let
        toPixels : Decode.Decoder (Float -> Float)
        toPixels =
            Decode.map
                (\deltaMode ->
                    if deltaMode == domDeltaLine then
                        (*) lineHeight

                    else if deltaMode == domDeltaPage then
                        (*) pageHeight

                    else
                        identity
                )
                (Decode.oneOf [ Decode.field "deltaMode" Decode.int, Decode.succeed 0 ])

        ( domDeltaLine, domDeltaPage ) =
            ( 1, 2 )

        ( lineHeight, pageHeight ) =
            ( 16, 400 )
    in
    Events.preventDefaultOn "wheel"
        (Decode.map5
            (\ctrl shift pixels ( dx, dy ) at ->
                ( if ctrl then
                    ZoomAround (e ^ (clamp -50 50 (pixels dy) * -0.01)) at

                  else if shift && dx == 0 then
                    PanBy -(pixels dy) 0

                  else
                    PanBy -(pixels dx) -(pixels dy)
                , True
                )
            )
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.oneOf [ Decode.field "shiftKey" Decode.bool, Decode.succeed False ])
            toPixels
            (Decode.map2 Tuple.pair
                (Decode.oneOf [ Decode.field "deltaX" Decode.float, Decode.succeed 0 ])
                (Decode.field "deltaY" Decode.float)
            )
            pointInView
        )


panOrPinchOnPointers : List (Html.Attribute Msg)
panOrPinchOnPointers =
    let
        pointer : Decode.Decoder PanZoom.Pointer
        pointer =
            Decode.map2 PanZoom.Pointer (Decode.field "pointerId" Decode.int) pointInView

        primaryButton : Decode.Decoder PanZoom.Pointer
        primaryButton =
            Decode.field "button" Decode.int
                |> Decode.andThen
                    (\button ->
                        if button == 0 then
                            pointer

                        else
                            Decode.fail "only the primary button drags"
                    )

        up : Decode.Decoder Msg
        up =
            Decode.map PointerUp (Decode.field "pointerId" Decode.int)
    in
    [ Events.on "pointerdown" (Decode.map PointerDown primaryButton)
    , Events.on "pointermove" (Decode.map PointerMove pointer)
    , Events.on "pointerup" up
    , Events.on "pointercancel" up
    , Events.on "pointerleave" up
    ]


{-| The view still scrolls when a card off screen gets focus.
-}
panInsteadOfScrolling : Html.Attribute Msg
panInsteadOfScrolling =
    Events.on "scroll"
        (Decode.map2 ScrolledBy
            (Decode.at [ "currentTarget", "scrollLeft" ] Decode.float)
            (Decode.at [ "currentTarget", "scrollTop" ] Decode.float)
        )


pointInView : Decode.Decoder Point
pointInView =
    let
        viewOffsetFromPage : String -> Decode.Decoder Float
        viewOffsetFromPage field =
            Decode.map2 (+)
                (Decode.at [ "currentTarget", field ] Decode.float)
                (Decode.oneOf [ Decode.at [ "currentTarget", "offsetParent", field ] Decode.float, Decode.succeed 0 ])
    in
    Decode.map2 Point
        (Decode.map2 (-) (Decode.field "pageX" Decode.float) (viewOffsetFromPage "offsetLeft"))
        (Decode.map2 (-) (Decode.field "pageY" Decode.float) (viewOffsetFromPage "offsetTop"))
