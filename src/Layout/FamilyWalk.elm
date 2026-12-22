module Layout.FamilyWalk exposing (Context, Drawn, Gaps, Side(..), cardUnlessDrawn, childrenOf, childrenOrChip, contextFor, familiesOf, gapsBetweenCardsSideBySide, keyIn, nothingDrawn, partnersOf, sideBySide, sideOfParent, withDescendants)

import Dict exposing (Dict)
import Layout exposing (Size)
import Layout.Block as Block exposing (Block, ChipAction(..), Item(..))
import Layout.Positions as Positions
import Layout.Relatives as Relatives
import Set exposing (Set)
import Tree exposing (Family, FamilyId, Person, PersonId, Tree)


type alias Context =
    { tree : Tree
    , sizeOf : Person -> Size
    , unfoldChip : Size
    , goToChip : Size
    , gaps : Gaps
    , openFamilies : Set FamilyId
    , birthFamily : Dict PersonId Family
    , families : Dict PersonId (List Family)
    }


type alias Gaps =
    { partner : Float
    , sibling : Float
    , other : Float
    }


type alias Drawn =
    { people : Set PersonId
    , chips : Int
    }


type Side
    = Left
    | Right


gapsBetweenCardsSideBySide : Gaps
gapsBetweenCardsSideBySide =
    { partner = 0, sibling = Positions.siblingGap, other = Positions.otherGap }


contextFor : (Size -> Size) -> Gaps -> (Person -> Size) -> Set FamilyId -> Tree -> Context
contextFor turnSize gaps sizeOf openFamilies tree =
    { tree = tree
    , sizeOf = sizeOf >> turnSize
    , unfoldChip = turnSize { width = 56, height = 32 }
    , goToChip = turnSize { width = 150, height = 32 }
    , gaps = gaps
    , openFamilies = openFamilies
    , birthFamily = List.foldr (\family index -> List.foldl (\child -> Dict.insert child family) index family.children) Dict.empty tree.families
    , families = Relatives.indexBy .partners List.singleton tree |> Dict.map (\_ -> List.reverse)
    }


nothingDrawn : Drawn
nothingDrawn =
    { people = Set.empty, chips = 0 }


familiesOf : Context -> PersonId -> List Family
familiesOf context id =
    Relatives.lookup context.families id


partnersOf : Context -> PersonId -> List PersonId
partnersOf context id =
    familiesOf context id |> List.concatMap .partners |> List.filter ((/=) id)


sideOfParent : Side -> List PersonId -> Int -> Side
sideOfParent childSide parents index =
    case ( parents, index ) of
        ( [ _ ], _ ) ->
            childSide

        ( _, 0 ) ->
            Left

        _ ->
            Right


keyIn : List PersonId -> List String -> PersonId -> String
keyIn ids keys id =
    List.map2 Tuple.pair ids keys |> Dict.fromList |> Dict.get id |> Maybe.withDefault id


sideBySide : Float -> (a -> Drawn -> ( Block, String, Drawn )) -> List a -> Drawn -> ( Block, List String, Drawn )
sideBySide gap place items drawn =
    List.foldl
        (\item ( block, keys, before ) ->
            let
                ( placed, key, after ) =
                    place item before
            in
            ( Block.beside gap block placed, keys ++ [ key ], after )
        )
        ( Block.empty, [], drawn )
        items


withDescendants : Context -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
withDescendants context row id drawn =
    if Set.member id drawn.people then
        chipGoingTo context row id drawn

    else
        let
            couple : List PersonId
            couple =
                id :: partnersOf context id

            ( coupleBlock, coupleKeys, afterCouple ) =
                sideBySide context.gaps.partner (cardUnlessDrawn context row) couple drawn

            ( children, afterChildren ) =
                childrenOf context (row + 1) (familiesOf context id) (keyIn couple coupleKeys) afterCouple
        in
        ( Block.merge coupleBlock (Block.centreTopRowUnderLine coupleKeys coupleBlock children), id, afterChildren )


childrenOf : Context -> Int -> List Family -> (PersonId -> String) -> Drawn -> ( Block, Drawn )
childrenOf context row families keyOf drawn =
    let
        ( block, _, afterChildren ) =
            sideBySide context.gaps.other
                (\family before ->
                    let
                        ( familyBlock, childKeys, after ) =
                            childrenOrChip context row family family.children before
                    in
                    ( Block.withLine family (List.map keyOf family.partners) childKeys familyBlock, family.id, after )
                )
                families
                drawn
    in
    ( block, afterChildren )


childrenOrChip : Context -> Int -> Family -> List PersonId -> Drawn -> ( Block, List String, Drawn )
childrenOrChip context row family children drawn =
    if List.isEmpty children then
        ( Block.empty, [], drawn )

    else if Set.member family.id context.openFamilies then
        sideBySide context.gaps.sibling (withDescendants context row) children drawn

    else
        let
            ( chip, key, afterChip ) =
                nextChip (Unfold family.id (List.length children)) context.unfoldChip row drawn
        in
        ( chip, [ key ], afterChip )


cardUnlessDrawn : Context -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
cardUnlessDrawn context row id drawn =
    if Set.member id drawn.people then
        chipGoingTo context row id drawn

    else
        ( Block.single id (Card id) (Tree.person id context.tree |> Maybe.map context.sizeOf |> Maybe.withDefault { width = 0, height = 0 }) row
        , id
        , { drawn | people = Set.insert id drawn.people }
        )


chipGoingTo : Context -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
chipGoingTo context row id =
    nextChip (GoTo id) context.goToChip row


nextChip : ChipAction -> Size -> Int -> Drawn -> ( Block, String, Drawn )
nextChip action size row drawn =
    let
        key : String
        key =
            "chip-" ++ String.fromInt drawn.chips
    in
    ( Block.single key (ChipFor action) size row, key, { drawn | chips = drawn.chips + 1 } )
