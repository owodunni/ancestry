module TreeLayout exposing (Direction(..), Hourglass, Stub, StubAction(..), layout, mainPerson)

{-| A prototype layout: an hourglass around one person. Their ancestors sit
above them as a pedigree, father's side to the left and mother's side to
the right, and their descendants below. Side branches start folded into
chips beside the line; unfolding one lays that branch out as a tidy tree.
Someone met a second time, as in pedigree collapse, becomes a chip that
leads to their card.

Sideways, generations run left to right as columns instead. The layout is
worked out the same way, with each card's width and height swapped, and
turned at the end.

Blocks are packed by their outline row by row, so a branch tucks in under
a narrower one above it instead of keeping to its bounding box.

-}

import Dict exposing (Dict)
import Layout exposing (Layout, Size)
import Layout.Lines as Lines exposing (Box)
import Set exposing (Set)
import Tree exposing (Family, FamilyId, Person, PersonId, Tree)


type alias Hourglass =
    { layout : Layout
    , stubs : List Stub
    }


{-| A chip standing in for cards not drawn.
-}
type alias Stub =
    { box : Box
    , action : StubAction
    }


type StubAction
    = GoTo PersonId
    | Unfold FamilyId Int


type Item
    = Card PersonId
    | Chip StubAction


type alias Placed =
    { key : String
    , item : Item
    , row : Int
    , x : Float
    , size : Size
    }


{-| Families and the keys of what joins them: cards or chips.
-}
type alias Line =
    { family : Family
    , partners : List String
    , children : List String
    }


type alias Block =
    { placed : List Placed
    , outline : Dict Int ( Float, Float )
    , lines : List Line
    }


type alias Context =
    { tree : Tree
    , sizeOf : Person -> Size
    , unfoldChip : Size
    , goToChip : Size
    , gaps : { partner : Float, sibling : Float, other : Float }
    , unfolded : Set FamilyId
    , birthFamily : Dict PersonId Family
    , families : Dict PersonId (List Family)
    }


type alias Drawn =
    { people : Set PersonId
    , chips : Int
    }


type Side
    = Left
    | Right


type Direction
    = Downwards
    | Sideways


unfoldChip : Size
unfoldChip =
    { width = 56, height = 32 }


goToChip : Size
goToChip =
    { width = 150, height = 32 }


{-| Lays out `main`'s hourglass; the families in `unfolded` show their
children instead of a chip.
-}
layout : Direction -> (Person -> Size) -> Set FamilyId -> PersonId -> Tree -> Hourglass
layout direction sizeOf unfolded main tree =
    let
        turnSize : Size -> Size
        turnSize size =
            case direction of
                Downwards ->
                    size

                Sideways ->
                    { width = size.height, height = size.width }
    in
    if Dict.member main tree.people then
        hourglass
            { tree = tree
            , sizeOf = sizeOf >> turnSize
            , unfoldChip = turnSize unfoldChip
            , goToChip = turnSize goToChip
            , gaps =
                case direction of
                    Downwards ->
                        { partner = 0, sibling = 24, other = 96 }

                    -- Cards are far shorter than they are wide.
                    Sideways ->
                        { partner = 16, sibling = 8, other = 24 }
            , unfolded = unfolded
            , birthFamily = birthFamilies tree
            , families =
                List.foldr (\family index -> List.foldl (\p -> Dict.update p (Maybe.withDefault [] >> (::) family >> Just)) index family.partners)
                    Dict.empty
                    tree.families
            }
            main
            |> toHourglass tree
            |> (case direction of
                    Downwards ->
                        identity

                    Sideways ->
                        turn
               )

    else
        { layout = { boxes = Dict.empty, connectors = [], bands = [], parentsAlone = Set.empty, width = 0, height = 0 }, stubs = [] }


{-| The person with the longest line of ancestors; the youngest if several
tie, as the tree was most likely researched back from them.
-}
mainPerson : Tree -> Maybe PersonId
mainPerson tree =
    let
        parents : Dict PersonId Family
        parents =
            birthFamilies tree

        depthOf : List PersonId -> PersonId -> Dict PersonId Int -> ( Int, Dict PersonId Int )
        depthOf path id memo =
            -- IGNORE TCO: recurses once per generation of ancestors
            case Dict.get id memo of
                Just depth ->
                    ( depth, memo )

                Nothing ->
                    if List.member id path then
                        ( 0, memo )

                    else
                        let
                            ( deepest, memoAfter ) =
                                Dict.get id parents
                                    |> Maybe.map .partners
                                    |> Maybe.withDefault []
                                    |> List.foldl
                                        (\p ( best, m ) ->
                                            depthOf (id :: path) p m |> Tuple.mapFirst (max best)
                                        )
                                        ( 0, memo )
                        in
                        ( deepest + 1, Dict.insert id (deepest + 1) memoAfter )

        depths : Dict PersonId Int
        depths =
            Dict.foldl (\id _ memo -> depthOf [] id memo |> Tuple.second) Dict.empty tree.people
    in
    tree.people
        |> Dict.values
        |> List.sortBy (\p -> ( negate (Dict.get p.id depths |> Maybe.withDefault 0), negate (Maybe.withDefault 0 (Tree.birthYear p)), p.id ))
        |> List.head
        |> Maybe.map .id


birthFamilies : Tree -> Dict PersonId Family
birthFamilies tree =
    List.foldr (\family index -> List.foldl (\c -> Dict.insert c family) index family.children) Dict.empty tree.families



-- THE HOURGLASS


hourglass : Context -> PersonId -> Block
hourglass context main =
    let
        families : List Family
        families =
            Dict.get main context.families |> Maybe.withDefault []

        spouses : List PersonId
        spouses =
            families |> List.concatMap .partners |> List.filter ((/=) main)

        ( mainSide, mainKey, afterMain ) =
            up context Left 0 main { people = Set.empty, chips = 0 }

        ( couple, spouseKeys, afterSpouses ) =
            List.foldl
                (\spouse ( block, keys, drawn ) ->
                    let
                        ( spouseSide, key, after ) =
                            up context Right 0 spouse drawn
                    in
                    ( beside context.gaps.other block spouseSide, keys ++ [ ( spouse, key ) ], after )
                )
                ( mainSide, [], afterMain )
                spouses

        keyOf : PersonId -> String
        keyOf id =
            if id == main then
                mainKey

            else
                spouseKeys |> List.filter (Tuple.first >> (==) id) |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault id

        ( children, _ ) =
            childrenOf context True 1 families keyOf afterSpouses
    in
    -- ponytail: the children are centred under the couple without checking
    -- the parents' unfolded siblings below them; pack them by outline if
    -- that overlap shows up.
    merge couple (centreUnder (List.map keyOf (main :: List.take 1 spouses)) couple children)


{-| Someone with their ancestors above them and their brothers and sisters
on the far `side`, away from their partner.
-}
up : Context -> Side -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
up context side row id drawn =
    -- IGNORE TCO: recurses once per generation of ancestors
    if Set.member id drawn.people then
        goTo context row id drawn

    else
        let
            card : Block
            card =
                cardBlock context row id

            marked : Drawn
            marked =
                { drawn | people = Set.insert id drawn.people }
        in
        case Dict.get id context.birthFamily of
            Nothing ->
                ( card, id, marked )

            Just family ->
                let
                    ( parents, parentKeys, afterParents ) =
                        family.partners
                            |> List.indexedMap Tuple.pair
                            |> List.foldl
                                (\( index, parent ) ( block, keys, d ) ->
                                    let
                                        parentSide : Side
                                        parentSide =
                                            if index == 0 then
                                                Left

                                            else
                                                Right

                                        ( parentBlock, key, after ) =
                                            up context parentSide (row - 1) parent d
                                    in
                                    ( beside context.gaps.other block parentBlock, keys ++ [ key ], after )
                                )
                                ( empty, [], marked )

                    core : Block
                    core =
                        merge parents (centreUnder parentKeys parents card)

                    siblings : List PersonId
                    siblings =
                        List.filter ((/=) id) family.children

                    ( siblingBlock, siblingKeys, afterSiblings ) =
                        branches context False row family siblings afterParents

                    placedSiblings : Block
                    placedSiblings =
                        case side of
                            Left ->
                                shift (negate (clearance context.gaps.sibling siblingBlock core |> Maybe.withDefault 0)) siblingBlock

                            Right ->
                                shift (clearance context.gaps.sibling core siblingBlock |> Maybe.withDefault 0) siblingBlock
                in
                ( merge core placedSiblings
                    |> withLine { family = family, partners = parentKeys, children = id :: siblingKeys }
                , id
                , afterSiblings
                )


{-| Someone with their partners beside them and their children below.
-}
down : Context -> Bool -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
down context alwaysOpen row id drawn =
    if Set.member id drawn.people then
        goTo context row id drawn

    else
        let
            families : List Family
            families =
                Dict.get id context.families |> Maybe.withDefault []

            ( couple, partnerKeys, afterPartners ) =
                families
                    |> List.concatMap .partners
                    |> List.filter ((/=) id)
                    |> List.foldl
                        (\partner ( block, keys, d ) ->
                            let
                                ( partnerBlock, key, after ) =
                                    if Set.member partner d.people then
                                        goTo context row partner d

                                    else
                                        ( cardBlock context row partner, partner, { d | people = Set.insert partner d.people } )
                            in
                            ( beside context.gaps.partner block partnerBlock, Dict.insert partner key keys, after )
                        )
                        ( cardBlock context row id, Dict.empty, { drawn | people = Set.insert id drawn.people } )

            keyOf : PersonId -> String
            keyOf p =
                Dict.get p partnerKeys |> Maybe.withDefault p

            ( children, afterChildren ) =
                childrenOf context alwaysOpen (row + 1) families keyOf afterPartners
        in
        ( merge couple (centreUnder (List.map keyOf (id :: Dict.keys partnerKeys)) couple children), id, afterChildren )


childrenOf : Context -> Bool -> Int -> List Family -> (PersonId -> String) -> Drawn -> ( Block, Drawn )
childrenOf context alwaysOpen row families keyOf drawn =
    List.foldl
        (\family ( block, d ) ->
            let
                ( familyBlock, keys, after ) =
                    branches context alwaysOpen row family family.children d
            in
            ( beside context.gaps.other block (familyBlock |> withLine { family = family, partners = List.map keyOf family.partners, children = keys })
            , after
            )
        )
        ( empty, drawn )
        families


{-| Children of a family, side by side, or a chip saying how many there are
while the family is folded.
-}
branches : Context -> Bool -> Int -> Family -> List PersonId -> Drawn -> ( Block, List String, Drawn )
branches context alwaysOpen row family children drawn =
    if List.isEmpty children then
        ( empty, [], drawn )

    else if alwaysOpen || Set.member family.id context.unfolded then
        List.foldl
            (\child ( block, keys, d ) ->
                let
                    ( childBlock, key, after ) =
                        down context alwaysOpen row child d
                in
                ( beside context.gaps.sibling block childBlock, keys ++ [ key ], after )
            )
            ( empty, [], drawn )
            children

    else
        let
            key : String
            key =
                "chip-" ++ String.fromInt drawn.chips
        in
        ( single key (Chip (Unfold family.id (List.length children))) context.unfoldChip row
        , [ key ]
        , { drawn | chips = drawn.chips + 1 }
        )


goTo : Context -> Int -> PersonId -> Drawn -> ( Block, String, Drawn )
goTo context row id drawn =
    let
        key : String
        key =
            "chip-" ++ String.fromInt drawn.chips
    in
    ( single key (Chip (GoTo id)) context.goToChip row, key, { drawn | chips = drawn.chips + 1 } )


cardBlock : Context -> Int -> PersonId -> Block
cardBlock context row id =
    single id
        (Card id)
        (Tree.person id context.tree |> Maybe.map context.sizeOf |> Maybe.withDefault { width = 0, height = 0 })
        row



-- BLOCKS


empty : Block
empty =
    { placed = [], outline = Dict.empty, lines = [] }


single : String -> Item -> Size -> Int -> Block
single key item size row =
    { placed = [ { key = key, item = item, row = row, x = 0, size = size } ]
    , outline = Dict.singleton row ( 0, size.width )
    , lines = []
    }


withLine : Line -> Block -> Block
withLine line block =
    { block | lines = line :: block.lines }


shift : Float -> Block -> Block
shift dx block =
    { block
        | placed = List.map (\p -> { p | x = p.x + dx }) block.placed
        , outline = Dict.map (\_ ( l, r ) -> ( l + dx, r + dx )) block.outline
    }


merge : Block -> Block -> Block
merge a b =
    { placed = a.placed ++ b.placed
    , outline =
        Dict.foldl (\row ( l, r ) -> Dict.update row (Maybe.map (\( l2, r2 ) -> ( min l l2, max r r2 )) >> Maybe.withDefault ( l, r ) >> Just))
            a.outline
            b.outline
    , lines = a.lines ++ b.lines
    }


{-| How far right `b` must move to clear `a` by `gap` in every row they share.
-}
clearance : Float -> Block -> Block -> Maybe Float
clearance gap a b =
    Dict.merge (\_ _ acc -> acc)
        (\_ ( _, aRight ) ( bLeft, _ ) acc -> Just (max (Maybe.withDefault (aRight - bLeft + gap) acc) (aRight - bLeft + gap)))
        (\_ _ acc -> acc)
        a.outline
        b.outline
        Nothing


{-| `b` to the right of `a`, as close as their outlines allow.
-}
beside : Float -> Block -> Block -> Block
beside gap a b =
    if List.isEmpty a.placed then
        b

    else
        let
            rightmost : Float
            rightmost =
                a.outline |> Dict.values |> List.map Tuple.second |> List.maximum |> Maybe.withDefault 0

            leftmost : Float
            leftmost =
                b.outline |> Dict.values |> List.map Tuple.first |> List.minimum |> Maybe.withDefault 0
        in
        merge a (shift (clearance gap a b |> Maybe.withDefault (rightmost - leftmost + gap)) b)


{-| `below` moved so its top row is centred under the line between `parents`.
-}
centreUnder : List String -> Block -> Block -> Block
centreUnder parents above below =
    let
        parentBoxes : List Placed
        parentBoxes =
            above.placed |> List.filter (\p -> List.member p.key parents) |> List.sortBy .x

        lineX : Maybe Float
        lineX =
            case parentBoxes of
                [ only ] ->
                    Just (only.x + only.size.width / 2)

                first :: second :: _ ->
                    Just ((first.x + first.size.width + second.x) / 2)

                [] ->
                    Nothing

        topRow : Maybe ( Float, Float )
        topRow =
            below.outline |> Dict.toList |> List.head |> Maybe.map Tuple.second
    in
    Maybe.map2 (\x ( l, r ) -> shift (x - (l + r) / 2) below) lineX topRow
        |> Maybe.withDefault below



-- TO A LAYOUT


margin : Float
margin =
    32


rowGap : Float
rowGap =
    72


toHourglass : Tree -> Block -> Hourglass
toHourglass tree block =
    let
        rows : List Int
        rows =
            Dict.keys block.outline

        heightOf : Int -> Float
        heightOf row =
            block.placed |> List.filter (.row >> (==) row) |> List.map (.size >> .height) |> List.maximum |> Maybe.withDefault 0

        tops : Dict Int Float
        tops =
            rows
                |> List.foldl (\row ( top, acc ) -> ( top + heightOf row + rowGap, Dict.insert row top acc )) ( margin, Dict.empty )
                |> Tuple.second

        topOf : Int -> Float
        topOf row =
            Dict.get row tops |> Maybe.withDefault 0

        leftmost : Float
        leftmost =
            block.placed |> List.map .x |> List.minimum |> Maybe.withDefault 0

        boxOf : Placed -> Box
        boxOf p =
            { x = p.x - leftmost + margin
            , y = topOf p.row
            , width = p.size.width
            , height = p.size.height
            }

        {- Keyed by card or chip, so that lines reach chips as well as cards. -}
        boxes : Dict String Box
        boxes =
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

        all : List Box
        all =
            Dict.values boxes
    in
    { layout =
        { boxes =
            block.placed
                |> List.filterMap
                    (\p ->
                        case p.item of
                            Card id ->
                                Just ( id, boxOf p )

                            Chip _ ->
                                Nothing
                    )
                |> Dict.fromList
        , connectors =
            block.lines
                |> List.concatMap
                    (\line ->
                        Lines.connectorsFor { boxes = boxes, parentsAlone = Set.empty }
                            edgesAroundGapBelow
                            noBars
                            (betweenKeys line)
                    )
        , bands =
            rows
                |> List.map
                    (\row ->
                        { top = topOf row - rowGap / 2
                        , height = heightOf row + rowGap
                        , typicalBirthYear =
                            block.placed
                                |> List.filterMap
                                    (\p ->
                                        case ( p.item, p.row == row ) of
                                            ( Card id, True ) ->
                                                Tree.person id tree |> Maybe.andThen Tree.birthYear

                                            _ ->
                                                Nothing
                                    )
                                |> median
                        }
                    )
        , parentsAlone = Set.empty
        , width = (all |> List.map (\b -> b.x + b.width) |> List.maximum |> Maybe.withDefault 0) + margin
        , height = (all |> List.map (\b -> b.y + b.height) |> List.maximum |> Maybe.withDefault 0) + margin
        }
    , stubs =
        block.placed
            |> List.filterMap
                (\p ->
                    case p.item of
                        Chip action ->
                            Just { box = boxOf p, action = action }

                        Card _ ->
                            Nothing
                )
    }


betweenKeys : Line -> Family
betweenKeys { family, partners, children } =
    { family | partners = partners, children = children }


{-| Swaps across and down. The birth-year bands are dropped: they only
run across the chart.
-}
turn : Hourglass -> Hourglass
turn hourglassAcross =
    let
        across : Layout
        across =
            hourglassAcross.layout

        turnBox : Box -> Box
        turnBox b =
            { x = b.y, y = b.x, width = b.height, height = b.width }
    in
    { layout =
        { boxes = Dict.map (\_ b -> turnBox b) across.boxes
        , connectors =
            List.map
                (\c -> { c | segments = List.map (\s -> { x1 = s.y1, y1 = s.x1, x2 = s.y2, y2 = s.x2 }) c.segments })
                across.connectors
        , bands = []
        , parentsAlone = across.parentsAlone
        , width = across.height
        , height = across.width
        }
    , stubs = List.map (\stub -> { stub | box = turnBox stub.box }) hourglassAcross.stubs
    }


median : List Int -> Maybe Int
median years =
    List.sort years |> List.drop (List.length years // 2) |> List.head
