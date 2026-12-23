module Picture exposing (Cards(..), Choice(..), Format(..), Options, People, Theme(..), choose, initialOptions, namesAndDatesOnly, themeClass, titleOf)

{-| A picture of the chart to save: as a PDF, by way of printing, or an SVG.
-}

import Dict
import Paper exposing (Paper, Sheets)
import Tree exposing (Death(..), Lineage, Person, PersonId, Tree)


type Format
    = Pdf
    | Svg


type alias Options =
    { theme : Theme
    , background : Bool
    , people : People
    , cards : Cards
    , paper : Paper
    , sheets : Sheets
    }


type Theme
    = White
    | Paper
    | Dark


{-| Without a lineage, everyone on the chart. The rest is kept meanwhile, for
when one is chosen again.
-}
type alias People =
    { lineage : Maybe Lineage
    , relativesOf : Maybe PersonId
    , generationsAway : Maybe Int
    }


type Cards
    = FullCards
    | SmallCards


{-| White whatever the page looks like, as most pictures end up on paper.
-}
initialOptions : Options
initialOptions =
    { theme = White
    , background = True
    , people = { lineage = Nothing, relativesOf = Nothing, generationsAway = Nothing }
    , cards = FullCards
    , paper = Paper.A4
    , sheets = Paper.UpTo 1
    }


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


{-| One at a time, so that two made before the page is redrawn both count.
-}
type Choice
    = ChooseTheme Theme
    | ShowBackground Bool
    | ChooseLineage (Maybe Lineage)
    | ChooseRelativesOf (Maybe PersonId)
    | ChooseGenerationsAway (Maybe Int)
    | ChooseCards Cards
    | ChoosePaper Paper
    | ChooseSheets Sheets


choose : Choice -> Options -> Options
choose choice ({ people } as options) =
    case choice of
        ChooseTheme theme ->
            { options | theme = theme }

        ShowBackground background ->
            { options | background = background }

        ChooseLineage lineage ->
            { options | people = { people | lineage = lineage } }

        ChooseRelativesOf person ->
            { options | people = { people | relativesOf = person } }

        ChooseGenerationsAway generations ->
            { options | people = { people | generationsAway = generations } }

        ChooseCards cards ->
            { options | cards = cards }

        ChoosePaper paper ->
            { options | paper = paper }

        ChooseSheets sheets ->
            { options | sheets = sheets }


titleOf : Format -> String
titleOf format =
    "Save as " ++ formatName format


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
