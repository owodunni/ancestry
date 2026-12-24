module Picture exposing (Cards(..), Choice(..), Format(..), Options, Theme(..), choose, initialOptions, namesAndDatesOnly, themeClass, titleOf)

import Dict
import Paper exposing (Paper, Sheets)
import Tree exposing (Death(..), Person, Tree)


type Format
    = Pdf
    | Svg


type alias Options =
    { theme : Theme
    , background : Bool
    , cards : Cards
    , paper : Paper
    , sheets : Sheets
    }


type Theme
    = White
    | Paper
    | Dark


type Cards
    = FullCards
    | SmallCards


{-| White whatever the page looks like, as most pictures end up on paper.
-}
initialOptions : Options
initialOptions =
    { theme = White
    , background = True
    , cards = FullCards
    , paper = Paper.A4
    , sheets = Paper.UpTo 1
    }


themeClass : Theme -> String
themeClass theme =
    case theme of
        White ->
            "theme-white"

        Paper ->
            "theme-paper"

        Dark ->
            "theme-dark"


{-| One at a time, so that two made before the page is redrawn both count.
-}
type Choice
    = ChooseTheme Theme
    | ShowBackground Bool
    | ChooseCards Cards
    | ChoosePaper Paper
    | ChooseSheets Sheets


choose : Choice -> Options -> Options
choose choice options =
    case choice of
        ChooseTheme theme ->
            { options | theme = theme }

        ShowBackground background ->
            { options | background = background }

        ChooseCards cards ->
            { options | cards = cards }

        ChoosePaper paper ->
            { options | paper = paper }

        ChooseSheets sheets ->
            { options | sheets = sheets }


titleOf : Format -> String
titleOf format =
    case format of
        Pdf ->
            "Save as PDF"

        Svg ->
            "Save as SVG"


{-| With so little known about them, everyone gets the smallest card.
-}
namesAndDatesOnly : Tree -> Tree
namesAndDatesOnly tree =
    { tree | people = Dict.map (\_ -> nameAndDatesOnly) tree.people }


nameAndDatesOnly : Person -> Person
nameAndDatesOnly p =
    { p
        | birthPlace = Nothing
        , christening = withoutPlace p.christening
        , death =
            case p.death of
                Died { death, burial } ->
                    Died { death = withoutPlace death, burial = withoutPlace burial }

                Living ->
                    Living
        , occupation = Nothing
        , photoUrl = Nothing
        , story = Nothing
        , sources = 0
        , featured = False
    }


withoutPlace : Tree.Event -> Tree.Event
withoutPlace event =
    { event | place = Nothing }
