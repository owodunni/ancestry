module Ui exposing (boolAttribute, closeButton, icon, iconButton, maxClickWobble, problemAlert, px, textButton, viewMaybe)

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Svg
import Svg.Attributes as SvgAttr


icon : String -> Html msg
icon path =
    Svg.svg [ SvgAttr.viewBox "0 0 20 20", SvgAttr.width "20", SvgAttr.height "20", SvgAttr.class "shrink-0", Attr.attribute "aria-hidden" "true" ]
        [ Svg.path [ SvgAttr.d path, SvgAttr.fill "none", SvgAttr.stroke "currentColor", SvgAttr.strokeWidth "1.75", SvgAttr.strokeLinecap "round", SvgAttr.strokeLinejoin "round" ] [] ]


iconButton : List (Html.Attribute msg) -> List (Html msg) -> Html msg
iconButton attributes =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "flex min-h-11 min-w-11 items-center justify-center text-lg disabled:opacity-40"
            :: attributes
        )


closeButton : { label : String, class : String, onClick : msg } -> Html msg
closeButton { label, class, onClick } =
    iconButton [ Attr.class "text-ink-soft", Attr.class class, Attr.attribute "aria-label" label, Events.onClick onClick ]
        [ icon "M5 5l10 10M15 5L5 15" ]


textButton : List (Html.Attribute msg) -> String -> Html msg
textButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 rounded-lg border border-rule bg-card px-4 font-medium"
            :: attributes
        )
        [ Html.text label ]


problemAlert : String -> Html msg
problemAlert problem =
    Html.p [ Attr.class "text-unknown", Attr.attribute "role" "alert" ] [ Html.text problem ]


viewMaybe : (a -> Html msg) -> Maybe a -> Html msg
viewMaybe view =
    Maybe.map view >> Maybe.withDefault (Html.text "")


boolAttribute : Bool -> String
boolAttribute bool =
    if bool then
        "true"

    else
        "false"


maxClickWobble : Float
maxClickWobble =
    4


px : Float -> String
px n =
    String.fromFloat n ++ "px"
