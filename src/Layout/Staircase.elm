module Layout.Staircase exposing (layout)

import Dict exposing (Dict)
import Layout exposing (Size)
import Layout.Block as Block exposing (Block, Item(..), LaidOut)
import Layout.FamilyWalk as FamilyWalk exposing (Context, Drawn, Side(..))
import Set
import Tree exposing (Family, Person, PersonId, Tree)


type alias ParentsToPlace =
    { family : Family
    , child : PersonId
    , childRow : Int
    , childCentre : Float
    , outward : Side
    }


type alias Staircase =
    { block : Block
    , taken : Spans
    , drawn : Drawn
    }


type alias Spans =
    Dict Int (List ( Float, Float ))


slideCostingOneRow : Float
slideCostingOneRow =
    200


layout : (Person -> Size) -> PersonId -> Tree -> LaidOut
layout sizeOf centre tree =
    let
        context : Context
        context =
            FamilyWalk.contextFor identity FamilyWalk.gapsBetweenCardsSideBySide sizeOf (tree.families |> List.map .id |> Set.fromList) tree

        ( own, _, drawn ) =
            FamilyWalk.withDescendants context 0 centre FamilyWalk.nothingDrawn
    in
    placeParentsGenerationByGeneration context
        (( centre, Left )
            :: List.map (\partner -> ( partner, Right )) (FamilyWalk.partnersOf context centre)
            |> List.filterMap (\( id, outward ) -> parentsToPlaceAbove context own 0 outward id)
        )
        { block = own, taken = spansOf own, drawn = drawn }
        |> .block
        |> Block.toLayout tree
        |> Block.withoutGenerationBands


parentsToPlaceAbove : Context -> Block -> Int -> Side -> PersonId -> Maybe ParentsToPlace
parentsToPlaceAbove context block row outward child =
    Maybe.map2 (\family card -> { family = family, child = child, childRow = row, childCentre = card.x + card.size.width / 2, outward = outward })
        (Dict.get child context.birthFamily |> Maybe.andThen withParents)
        (block.placed |> List.filter (.item >> (==) (Card child)) |> List.head)


withParents : Family -> Maybe Family
withParents family =
    if List.isEmpty family.partners then
        Nothing

    else
        Just family


placeParentsGenerationByGeneration : Context -> List ParentsToPlace -> Staircase -> Staircase
placeParentsGenerationByGeneration context queue stairs =
    case queue of
        [] ->
            stairs

        next :: later ->
            let
                ( unplaced, drawn ) =
                    parentsWithTheirOtherDescendants context next stairs.drawn

                ( row, slide ) =
                    cheapestRowAndSlide context.gaps.sibling stairs.taken next unplaced

                placed : Block
                placed =
                    unplaced |> Block.shiftRows row |> Block.shift slide
            in
            placeParentsGenerationByGeneration context
                (later
                    ++ List.filterMap identity
                        (List.indexedMap (\index parent -> parentsToPlaceAbove context placed row (FamilyWalk.sideOfParent next.outward next.family.partners index) parent) next.family.partners)
                )
                { block = Block.merge stairs.block placed
                , taken = mergeSpans stairs.taken (spansWithStemDownTo next.childRow row (next.childCentre + slide) (Block.shift slide unplaced))
                , drawn = drawn
                }


parentsWithTheirOtherDescendants : Context -> ParentsToPlace -> Drawn -> ( Block, Drawn )
parentsWithTheirOtherDescendants context next drawn =
    let
        ( couple, parentKeys, afterParents ) =
            FamilyWalk.sideBySide context.gaps.partner (FamilyWalk.cardUnlessDrawn context 0) next.family.partners drawn

        ( siblings, siblingKeys, afterSiblings ) =
            FamilyWalk.childrenOrChip context 1 next.family (List.filter ((/=) next.child) next.family.children) afterParents

        siblingsOutward : Block
        siblingsOutward =
            case next.outward of
                Left ->
                    Block.shift (next.childCentre - context.gaps.sibling - Block.rightEdge siblings) siblings

                Right ->
                    Block.shift (next.childCentre + context.gaps.sibling - Block.leftEdge siblings) siblings
    in
    ( Block.merge (Block.shift (next.childCentre - Maybe.withDefault next.childCentre (Block.childLineX parentKeys couple)) couple) siblingsOutward
        |> Block.withLine next.family parentKeys (next.child :: siblingKeys)
    , afterSiblings
    )


cheapestRowAndSlide : Float -> Spans -> ParentsToPlace -> Block -> ( Int, Float )
cheapestRowAndSlide gap taken next unplaced =
    let
        highestTaken : Int
        highestTaken =
            Dict.keys taken |> List.minimum |> Maybe.withDefault next.childRow

        outwardSign : Float
        outwardSign =
            case next.outward of
                Left ->
                    -1

                Right ->
                    1

        slideIn : Int -> ( Int, Float )
        slideIn row =
            ( row, outwardSign * smallestOutwardSlideClearOf gap next.outward taken (spansWithStemDownTo next.childRow row next.childCentre unplaced) )

        cost : ( Int, Float ) -> Float
        cost ( row, slide ) =
            toFloat (next.childRow - 1 - row) * slideCostingOneRow + abs slide
    in
    List.range (min (highestTaken - 1) (next.childRow - 1)) (next.childRow - 1)
        |> List.reverse
        |> List.map slideIn
        |> List.sortBy cost
        |> List.head
        |> Maybe.withDefault ( next.childRow - 1, 0 )


smallestOutwardSlideClearOf : Float -> Side -> Spans -> Spans -> Float
smallestOutwardSlideClearOf gap outward taken wanted =
    let
        leftwards : ( Float, Float ) -> ( Float, Float )
        leftwards ( l, r ) =
            case outward of
                Left ->
                    ( l, r )

                Right ->
                    ( negate r, negate l )

        slidesThatTouch : List { from : Float, clearAt : Float }
        slidesThatTouch =
            Dict.toList wanted
                |> List.concatMap
                    (\( row, spans ) ->
                        List.concatMap
                            (\mine ->
                                List.map
                                    (\theirs ->
                                        let
                                            ( l, r ) =
                                                leftwards mine

                                            ( tl, tr ) =
                                                leftwards theirs
                                        in
                                        { from = l - tr - gap, clearAt = r - tl + gap }
                                    )
                                    (Dict.get row taken |> Maybe.withDefault [])
                            )
                            spans
                    )
    in
    slidesThatTouch
        |> List.sortBy .from
        |> List.foldl
            (\touch slide ->
                if touch.from < slide && slide < touch.clearAt then
                    touch.clearAt

                else
                    slide
            )
            0


spansWithStemDownTo : Int -> Int -> Float -> Block -> Spans
spansWithStemDownTo childRow row stem block =
    List.range (row + 1) (childRow - 1)
        |> List.foldl (\r -> Dict.insert r [ ( stem, stem ) ]) Dict.empty
        |> mergeSpans (spansOf (Block.shiftRows row block))


spansOf : Block -> Spans
spansOf block =
    Dict.map (\_ span -> [ span ]) block.outline


mergeSpans : Spans -> Spans -> Spans
mergeSpans a b =
    Dict.foldl (\row spans -> Dict.update row (Maybe.withDefault [] >> (\existing -> spans ++ existing) >> Just)) b a
