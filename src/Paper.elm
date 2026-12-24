module Paper exposing (Arrangement, Paper(..), Sheets(..), all, arrange, assembledSize, isReadable, isSideways, name, sheetCount, smallTextInPoints)

{-| Paper is measured in millimetres, charts in CSS pixels.
-}

import Layout exposing (Size)


type Paper
    = A4
    | A3
    | A2
    | A1
    | A0
    | Letter
    | Legal
    | Tabloid


type Sheets
    = UpTo Int
    | EnoughToRead


{-| `trim`: what to cut off each side of a sheet before joining it.
-}
type alias Arrangement =
    { pageWidth : Float
    , pageHeight : Float
    , trim : Float
    , columns : Int
    , rows : Int
    , scale : Float
    }


all : List Paper
all =
    [ A4, A3, A2, A1, A0, Letter, Legal, Tabloid ]


name : Paper -> String
name paper =
    case paper of
        A4 ->
            "A4"

        A3 ->
            "A3"

        A2 ->
            "A2"

        A1 ->
            "A1"

        A0 ->
            "A0"

        Letter ->
            "US Letter"

        Legal ->
            "US Legal"

        Tabloid ->
            "US Tabloid"


upright : Paper -> Size
upright paper =
    case paper of
        A4 ->
            Size 210 297

        A3 ->
            Size 297 420

        A2 ->
            Size 420 594

        A1 ->
            Size 594 841

        A0 ->
            Size 841 1189

        Letter ->
            Size 215.9 279.4

        Legal ->
            Size 215.9 355.6

        Tabloid ->
            Size 279.4 431.8


{-| Most printers cannot print closer to the edge than this.
-}
unprintableEdge : Float
unprintableEdge =
    10


pixelsPerMillimetre : Float
pixelsPerMillimetre =
    96 / 25.4


{-| So that a family of three does not become a billboard.
-}
largestScale : Float
largestScale =
    3


smallestReadableScale : Float
smallestReadableScale =
    6 / smallTextInPointsAtFullSize


{-| 14 pixels, as `.card` in style.css.
-}
smallTextInPointsAtFullSize : Float
smallTextInPointsAtFullSize =
    10.5


smallTextInPoints : Arrangement -> Float
smallTextInPoints { scale } =
    scale * smallTextInPointsAtFullSize


isReadable : Arrangement -> Bool
isReadable { scale } =
    -- Rounding can leave a scale a hair below the one aimed for.
    scale >= smallestReadableScale - 0.0001


sheetCount : Arrangement -> Int
sheetCount { columns, rows } =
    columns * rows


isSideways : Arrangement -> Bool
isSideways { pageWidth, pageHeight } =
    pageWidth > pageHeight


{-| Shows the chart as large as possible, on no more sheets than that takes.
-}
arrange : Paper -> Sheets -> Size -> Arrangement
arrange paper sheets chart =
    let
        portrait : Size
        portrait =
            upright paper

        landscape : Size
        landscape =
            { width = portrait.height, height = portrait.width }

        grids : Size -> List ( Int, Int )
        grids page =
            case sheets of
                UpTo most ->
                    List.range 1 most
                        |> List.concatMap (\columns -> List.range 1 (most // columns) |> List.map (Tuple.pair columns))

                EnoughToRead ->
                    [ ( sheetsAcross chart.width (printable page.width), sheetsAcross chart.height (printable page.height) ) ]

        order : ( Size, ( Int, Int ) ) -> ( Float, Float, Float )
        order ( page, ( columns, rows ) ) =
            let
                scale : Float
                scale =
                    (onGrid page chart ( columns, rows )).scale

                count : Float
                count =
                    toFloat (columns * rows)

                fitting : Float
                fitting =
                    scaleToFill page chart ( columns, rows )
            in
            -- The last turns the paper the way of a chart small enough to fit either way.
            case sheets of
                UpTo _ ->
                    ( negate scale, count, negate fitting )

                EnoughToRead ->
                    ( count, negate scale, negate fitting )

        ( bestPage, bestGrid ) =
            [ portrait, landscape ]
                |> List.concatMap (\page -> List.map (Tuple.pair page) (grids page))
                |> List.sortBy order
                |> List.head
                |> Maybe.withDefault ( portrait, ( 1, 1 ) )
    in
    onGrid bestPage chart bestGrid


sheetsAcross : Float -> Float -> Int
sheetsAcross chartSide printableSide =
    max 1 (ceiling (chartSide * smallestReadableScale / printableSide))


printable : Float -> Float
printable side =
    (side - 2 * unprintableEdge) * pixelsPerMillimetre


onGrid : Size -> Size -> ( Int, Int ) -> Arrangement
onGrid page chart ( columns, rows ) =
    { pageWidth = page.width
    , pageHeight = page.height
    , trim =
        if columns * rows == 1 then
            0

        else
            unprintableEdge
    , columns = columns
    , rows = rows
    , scale =
        min largestScale (scaleToFill page chart ( columns, rows ))
    }


scaleToFill : Size -> Size -> ( Int, Int ) -> Float
scaleToFill page chart ( columns, rows ) =
    min (toFloat columns * printable page.width / chart.width)
        (toFloat rows * printable page.height / chart.height)


{-| In CSS pixels, once trimmed and joined.
-}
assembledSize : Arrangement -> Size
assembledSize { pageWidth, pageHeight, trim, columns, rows } =
    { width = toFloat columns * (pageWidth - 2 * trim) * pixelsPerMillimetre
    , height = toFloat rows * (pageHeight - 2 * trim) * pixelsPerMillimetre
    }
