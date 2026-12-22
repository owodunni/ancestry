module Layout.Block exposing (Block, Chip, ChipAction(..), Item(..), LaidOut, Placed, beside, centreTopRowUnderLine, childLineX, empty, leftEdge, merge, rightEdge, shift, shiftRows, shiftToClear, single, toLayout, turned, withLine, withoutGenerationBands)

import Dict exposing (Dict)
import Layout exposing (Layout, Size)
import Layout.Lines as Lines exposing (Box)
import Set
import Tree exposing (Family, FamilyId, PersonId, Tree)


type alias Block =
    { placed : List Placed
    , outline : Dict Int ( Float, Float )
    , linesBetweenKeys : List Family
    }


type alias Placed =
    { key : String
    , item : Item
    , row : Int
    , x : Float
    , size : Size
    }


type Item
    = Card PersonId
    | ChipFor ChipAction


type alias Chip =
    { box : Box
    , action : ChipAction
    }


type ChipAction
    = GoTo PersonId
    | Unfold FamilyId Int


type alias LaidOut =
    { layout : Layout
    , chips : List Chip
    }


empty : Block
empty =
    { placed = [], outline = Dict.empty, linesBetweenKeys = [] }


single : String -> Item -> Size -> Int -> Block
single key item size row =
    { placed = [ { key = key, item = item, row = row, x = 0, size = size } ]
    , outline = Dict.singleton row ( 0, size.width )
    , linesBetweenKeys = []
    }


withLine : Family -> List String -> List String -> Block -> Block
withLine family partnerKeys childKeys block =
    { block | linesBetweenKeys = { family | partners = partnerKeys, children = childKeys } :: block.linesBetweenKeys }


shift : Float -> Block -> Block
shift dx block =
    { block
        | placed = List.map (\p -> { p | x = p.x + dx }) block.placed
        , outline = Dict.map (\_ ( l, r ) -> ( l + dx, r + dx )) block.outline
    }


shiftRows : Int -> Block -> Block
shiftRows by block =
    { block
        | placed = List.map (\p -> { p | row = p.row + by }) block.placed
        , outline = Dict.foldl (\row stretch -> Dict.insert (row + by) stretch) Dict.empty block.outline
    }


merge : Block -> Block -> Block
merge a b =
    { placed = a.placed ++ b.placed
    , outline =
        Dict.foldl (\row ( l, r ) -> Dict.update row (Maybe.map (\( l2, r2 ) -> ( min l l2, max r r2 )) >> Maybe.withDefault ( l, r ) >> Just))
            a.outline
            b.outline
    , linesBetweenKeys = a.linesBetweenKeys ++ b.linesBetweenKeys
    }


leftEdge : Block -> Float
leftEdge block =
    block.outline |> Dict.values |> List.map Tuple.first |> List.minimum |> Maybe.withDefault 0


rightEdge : Block -> Float
rightEdge block =
    block.outline |> Dict.values |> List.map Tuple.second |> List.maximum |> Maybe.withDefault 0


shiftToClear : Float -> Block -> Block -> Maybe Float
shiftToClear gap left right =
    Dict.merge (\_ _ acc -> acc)
        (\_ ( _, leftEnd ) ( rightStart, _ ) acc -> Just (max (Maybe.withDefault (leftEnd - rightStart + gap) acc) (leftEnd - rightStart + gap)))
        (\_ _ acc -> acc)
        left.outline
        right.outline
        Nothing


beside : Float -> Block -> Block -> Block
beside gap left right =
    if List.isEmpty left.placed then
        right

    else
        merge left (shift (shiftToClear gap left right |> Maybe.withDefault (rightEdge left - leftEdge right + gap)) right)


centreTopRowUnderLine : List String -> Block -> Block -> Block
centreTopRowUnderLine parentKeys above below =
    Maybe.map2 (\x ( l, r ) -> shift (x - (l + r) / 2) below)
        (childLineX parentKeys above)
        (below.outline |> Dict.values |> List.head)
        |> Maybe.withDefault below


childLineX : List String -> Block -> Maybe Float
childLineX parentKeys block =
    block.placed
        |> List.filter (\p -> List.member p.key parentKeys)
        |> List.sortBy .x
        |> List.map (\p -> { x = p.x, width = p.size.width, isParentAlone = False })
        |> Lines.lineStartX


toLayout : Tree -> Block -> LaidOut
toLayout tree block =
    let
        everyRowTopToBottom : List Int
        everyRowTopToBottom =
            Maybe.map2 List.range (List.minimum (Dict.keys block.outline)) (List.maximum (Dict.keys block.outline))
                |> Maybe.withDefault []

        heightOf : Int -> Float
        heightOf row =
            block.placed |> List.filter (.row >> (==) row) |> List.map (.size >> .height) |> List.maximum |> Maybe.withDefault 0

        tops : Dict Int Float
        tops =
            everyRowTopToBottom
                |> List.foldl (\row ( top, acc ) -> ( top + heightOf row + Layout.rowGap, Dict.insert row top acc )) ( Layout.margin, Dict.empty )
                |> Tuple.second

        topOf : Int -> Float
        topOf row =
            Dict.get row tops |> Maybe.withDefault 0

        boxOf : Placed -> Box
        boxOf p =
            { x = p.x - leftEdge block + Layout.margin
            , y = topOf p.row
            , width = p.size.width
            , height = p.size.height
            }

        cardAndChipBoxes : Dict String Box
        cardAndChipBoxes =
            block.placed |> List.map (\p -> ( p.key, boxOf p )) |> Dict.fromList

        noBars : Lines.Bars
        noBars =
            { rowOf = block.placed |> List.map (\p -> ( p.key, p.row )) |> Dict.fromList
            , siblings = Dict.empty
            , marriages = Dict.empty
            }

        edgesAroundGapBelow : Int -> { bottom : Float, topOfNext : Float }
        edgesAroundGapBelow row =
            { bottom = topOf row + heightOf row, topOfNext = topOf (row + 1) }

        birthYearOf : Placed -> Maybe Int
        birthYearOf p =
            case p.item of
                Card id ->
                    Tree.person id tree |> Maybe.andThen Tree.birthYear

                ChipFor _ ->
                    Nothing

        size : Size
        size =
            Layout.sizeAround (Dict.values cardAndChipBoxes)
    in
    { layout =
        { boxes =
            block.placed
                |> List.filterMap
                    (\p ->
                        case p.item of
                            Card id ->
                                Just ( id, boxOf p )

                            ChipFor _ ->
                                Nothing
                    )
                |> Dict.fromList
        , connectors = List.concatMap (Lines.connectorsFor { boxes = cardAndChipBoxes, parentsAlone = Set.empty } edgesAroundGapBelow noBars) block.linesBetweenKeys
        , bands =
            List.map
                (\row ->
                    { top = topOf row - Layout.rowGap / 2
                    , height = heightOf row + Layout.rowGap
                    , typicalBirthYear = block.placed |> List.filter (.row >> (==) row) |> List.filterMap birthYearOf |> Layout.median
                    }
                )
                everyRowTopToBottom
        , parentsAlone = Set.empty
        , width = size.width
        , height = size.height
        }
    , chips =
        block.placed
            |> List.filterMap
                (\p ->
                    case p.item of
                        ChipFor action ->
                            Just { box = boxOf p, action = action }

                        Card _ ->
                            Nothing
                )
    }


turned : LaidOut -> LaidOut
turned laidOut =
    let
        across : Layout
        across =
            laidOut.layout

        turnBox : Box -> Box
        turnBox b =
            { x = b.y, y = b.x, width = b.height, height = b.width }
    in
    withoutGenerationBands
        { layout =
            { across
                | boxes = Dict.map (\_ b -> turnBox b) across.boxes
                , connectors = List.map (\c -> { c | segments = List.map (\s -> { x1 = s.y1, y1 = s.x1, x2 = s.y2, y2 = s.x2 }) c.segments }) across.connectors
                , width = across.height
                , height = across.width
            }
        , chips = List.map (\chip -> { chip | box = turnBox chip.box }) laidOut.chips
        }


withoutGenerationBands : LaidOut -> LaidOut
withoutGenerationBands laidOut =
    let
        layout : Layout
        layout =
            laidOut.layout
    in
    { laidOut | layout = { layout | bands = [] } }
