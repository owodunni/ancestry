module Picture exposing (Format(..), Look, Theme(..), formatName, initialLook, themeClass, titleOf)

{-| A picture of the chart to save: as a PDF, by way of printing, or an SVG.
-}


type Format
    = Pdf
    | Svg


type alias Look =
    { theme : Theme
    , background : Bool
    }


type Theme
    = White
    | Paper
    | Dark


{-| White whatever the page looks like, as most pictures end up on paper.
-}
initialLook : Look
initialLook =
    { theme = White, background = True }


formatName : Format -> String
formatName format =
    case format of
        Pdf ->
            "PDF"

        Svg ->
            "SVG"


{-| Written out in full so that Tailwind finds them.
-}
themeClass : Theme -> String
themeClass theme =
    case theme of
        White ->
            "theme-white"

        Paper ->
            "theme-paper"

        Dark ->
            "theme-dark"


titleOf : Format -> String
titleOf format =
    "Save as " ++ formatName format
