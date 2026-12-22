module Layout.Hourglass exposing (downwards, sideways)

import Dict
import Layout exposing (Size)
import Layout.Block as Block exposing (Block, LaidOut)
import Layout.FamilyWalk as FamilyWalk exposing (Context, Drawn, Gaps, Side(..))
import Set exposing (Set)
import Tree exposing (FamilyId, Person, PersonId, Tree)


downwards : (Person -> Size) -> Set FamilyId -> PersonId -> Tree -> LaidOut
downwards sizeOf unfolded centre tree =
    around identity FamilyWalk.gapsBetweenCardsSideBySide sizeOf unfolded centre tree


sideways : (Person -> Size) -> Set FamilyId -> PersonId -> Tree -> LaidOut
sideways sizeOf unfolded centre tree =
    around swapWidthAndHeight gapsBetweenStackedCards sizeOf unfolded centre tree |> Block.turned


gapsBetweenStackedCards : Gaps
gapsBetweenStackedCards =
    { partner = 16, sibling = 8, other = 24 }


swapWidthAndHeight : Size -> Size
swapWidthAndHeight size =
    { width = size.height, height = size.width }


around : (Size -> Size) -> Gaps -> (Person -> Size) -> Set FamilyId -> PersonId -> Tree -> LaidOut
around turnSize gaps sizeOf unfolded centre tree =
    let
        context : Context
        context =
            FamilyWalk.contextFor turnSize gaps sizeOf (Set.union unfolded (familiesOfDescendants centre tree)) tree

        couple : List PersonId
        couple =
            centre :: FamilyWalk.partnersOf context centre

        ( coupleBlock, coupleKeys, afterCouple ) =
            FamilyWalk.sideBySide context.gaps.other
                (\id ->
                    withAncestors context
                        (if id == centre then
                            Left

                         else
                            Right
                        )
                        0
                        id
                )
                couple
                FamilyWalk.nothingDrawn

        ( children, _ ) =
            FamilyWalk.childrenOf context 1 (FamilyWalk.familiesOf context centre) (FamilyWalk.keyIn couple coupleKeys) afterCouple
    in
    Block.merge coupleBlock (Block.centreTopRowUnderLine (List.take 2 coupleKeys) coupleBlock children)
        |> Block.toLayout tree


familiesOfDescendants : PersonId -> Tree -> Set FamilyId
familiesOfDescendants centre tree =
    let
        descendants : Set PersonId
        descendants =
            Set.insert centre (Tree.descendantsOf centre tree)
    in
    tree.families |> List.filter (.partners >> List.any (\p -> Set.member p descendants)) |> List.map .id |> Set.fromList


withAncestors : Context -> Side -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
withAncestors context siblingsSide row id drawn =
    -- IGNORE TCO: recurses once per generation of ancestors
    let
        ( card, key, afterCard ) =
            FamilyWalk.cardUnlessDrawn context row id drawn
    in
    case ( Set.member id drawn.people, Dict.get id context.birthFamily ) of
        ( False, Just family ) ->
            let
                ( parents, parentKeys, afterParents ) =
                    FamilyWalk.sideBySide context.gaps.other
                        (\( index, parent ) -> withAncestors context (FamilyWalk.sideOfParent siblingsSide family.partners index) (row - 1) parent)
                        (List.indexedMap Tuple.pair family.partners)
                        afterCard

                withParents : Block
                withParents =
                    Block.merge parents (Block.centreTopRowUnderLine parentKeys parents card)

                ( siblings, siblingKeys, afterSiblings ) =
                    FamilyWalk.childrenOrChip context row family (List.filter ((/=) id) family.children) afterParents

                besideCard : Block
                besideCard =
                    case siblingsSide of
                        Left ->
                            Block.shift (negate (Block.shiftToClear context.gaps.sibling siblings withParents |> Maybe.withDefault 0)) siblings

                        Right ->
                            Block.shift (Block.shiftToClear context.gaps.sibling withParents siblings |> Maybe.withDefault 0) siblings
            in
            ( Block.merge withParents besideCard |> Block.withLine family parentKeys (id :: siblingKeys), key, afterSiblings )

        _ ->
            ( card, key, afterCard )
