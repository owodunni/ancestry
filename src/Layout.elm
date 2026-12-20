module Layout exposing
    ( Box
    , Connector
    , GenerationBand
    , Layout
    , Segment
    , Size
    , Stub
    , StubAction(..)
    , childLineAboveCard
    , familyLines
    , generations
    , layout
    , margin
    , otherGap
    , partnerGap
    , rowGap
    , siblingGap
    )

{-| Places everyone in rows by generation: partners side by side, children
centred under their parents, and lines for marriages and descent.

The layout only needs each card's size, so it can be tested without a
browser and used for both screen and print.

-}

import Dict exposing (Dict)
import Set exposing (Set)
import Tree exposing (Family, Person, PersonId, Tree)


type alias Size =
    { width : Float
    , height : Float
    }


type alias Box =
    { x : Float
    , y : Float
    , width : Float
    , height : Float
    }


{-| A straight line, across from (x, y) when horizontal, else down from it.
-}
type alias Segment =
    { x : Float
    , y : Float
    , length : Float
    , horizontal : Bool
    }


{-| The lines joining some people: two partners, or parents and a child.
`family` names the partners whose family the line belongs to.
-}
type alias Connector =
    { family : List PersonId
    , people : List PersonId
    , segments : List Segment
    }


type alias Layout =
    { boxes : Dict PersonId Box
    , stubs : List Stub
    , connectors : List Connector
    , bands : List GenerationBand
    , width : Float
    , height : Float
    }


{-| A small chip standing in for people drawn elsewhere or folded away.
-}
type alias Stub =
    { box : Box
    , action : StubAction
    }


type StubAction
    = GoTo PersonId
    | Unfold (List PersonId) Int


type alias GenerationBand =
    { top : Float
    , height : Float
    , typicalBirthYear : Maybe Int
    }


margin : Float
margin =
    32


partnerGap : Float
partnerGap =
    40


siblingGap : Float
siblingGap =
    24


otherGap : Float
otherGap =
    96


rowGap : Float
rowGap =
    72


marriageLineBelowCardTop : Float
marriageLineBelowCardTop =
    30


childLineAboveCard : Float
childLineAboveCard =
    28


barSpacing : Float
barSpacing =
    10


barClearance : Float
barClearance =
    16


layout : (Person -> Size) -> Tree -> Layout
layout sizeOf tree =
    separateFamiliesLargestFirst tree
        |> List.map (layoutFamily sizeOf)
        |> packFamiliesOnShelves


packFamiliesOnShelves : List Layout -> Layout
packFamiliesOnShelves parts =
    let
        shelfWidth : Float
        shelfWidth =
            parts |> List.map .width |> List.maximum |> Maybe.withDefault 0 |> max 1200

        place : Layout -> { x : Float, y : Float, shelf : Float, placed : List Layout } -> { x : Float, y : Float, shelf : Float, placed : List Layout }
        place part acc =
            if acc.x > 0 && acc.x + part.width > shelfWidth then
                place part { acc | x = 0, y = acc.y + acc.shelf, shelf = 0 }

            else
                { x = acc.x + part.width
                , y = acc.y
                , shelf = max acc.shelf part.height
                , placed = moveBy acc.x acc.y part :: acc.placed
                }

        placed : List Layout
        placed =
            (List.foldl place { x = 0, y = 0, shelf = 0, placed = [] } parts).placed
    in
    { boxes = List.foldl (.boxes >> Dict.union) Dict.empty placed
    , stubs = List.concatMap .stubs placed
    , connectors = List.concatMap .connectors placed
    , bands = List.head parts |> Maybe.map .bands |> Maybe.withDefault []
    , width = placed |> List.map .width |> List.maximum |> Maybe.withDefault 0
    , height = placed |> List.map .height |> List.maximum |> Maybe.withDefault 0
    }


moveBy : Float -> Float -> Layout -> Layout
moveBy dx dy part =
    { boxes = Dict.map (\_ b -> { b | x = b.x + dx, y = b.y + dy }) part.boxes
    , stubs = List.map (\stub -> { stub | box = (\b -> { b | x = b.x + dx, y = b.y + dy }) stub.box }) part.stubs
    , connectors = List.map (\c -> { c | segments = List.map (\s -> { s | x = s.x + dx, y = s.y + dy }) c.segments }) part.connectors
    , bands = List.map (\b -> { b | top = b.top + dy }) part.bands
    , width = part.width + dx
    , height = part.height + dy
    }


separateFamiliesLargestFirst : Tree -> List Tree
separateFamiliesLargestFirst tree =
    let
        members : Family -> List PersonId
        members family =
            family.partners ++ family.children

        neighbours : Dict PersonId (List PersonId)
        neighbours =
            indexBy members members tree

        reach : List PersonId -> Set PersonId -> Set PersonId
        reach stack seen =
            case stack of
                [] ->
                    seen

                id :: rest ->
                    if Set.member id seen then
                        reach rest seen

                    else
                        reach (lookup neighbours id ++ rest) (Set.insert id seen)

        addPartOf : PersonId -> Person -> ( Set PersonId, List (Set PersonId) ) -> ( Set PersonId, List (Set PersonId) )
        addPartOf id _ ( seen, parts ) =
            if Set.member id seen then
                ( seen, parts )

            else
                let
                    part : Set PersonId
                    part =
                        reach [ id ] Set.empty
                in
                ( Set.union part seen, part :: parts )
    in
    Dict.foldl addPartOf ( Set.empty, [] ) tree.people
        |> Tuple.second
        |> List.sortBy (\part -> ( negate (Set.size part), Set.toList part ))
        |> List.map
            (\part ->
                { tree
                    | people = Dict.filter (\id _ -> Set.member id part) tree.people
                    , families = List.filter (\family -> List.any (\p -> Set.member p part) (members family)) tree.families
                }
            )


layoutFamily : (Person -> Size) -> Tree -> Layout
layoutFamily sizeOf tree =
    let
        sizes : Dict PersonId Size
        sizes =
            Dict.map (\_ p -> sizeOf p) tree.people

        widthOf : PersonId -> Float
        widthOf id =
            Dict.get id sizes |> Maybe.map .width |> Maybe.withDefault 0

        gens : Dict PersonId Int
        gens =
            generations tree

        links : PartnerAndSiblingLookup
        links =
            linksOf tree

        rows : List (List PersonId)
        rows =
            rowsOf gens (visitOrder tree gens) |> untangle tree links

        xs : Dict PersonId Float
        xs =
            xPositions tree links widthOf rows |> normalise

        rowOf : Dict PersonId Int
        rowOf =
            rows
                |> List.indexedMap (\index row -> List.map (\id -> ( id, index )) row)
                |> List.concat
                |> Dict.fromList

        tracks : Dict ( List PersonId, Int ) Int
        tracks =
            barTracks widthOf xs rowOf tree.families

        gapAbove : Int -> Float
        gapAbove index =
            tracks
                |> Dict.filter (\( _, row ) _ -> row == index)
                |> Dict.values
                |> List.maximum
                |> Maybe.withDefault 0
                |> (\highest -> rowGap + toFloat highest * barSpacing)

        trackOf : Family -> PersonId -> Int
        trackOf family child =
            Dict.get child rowOf
                |> Maybe.andThen (\row -> Dict.get ( family.partners, row ) tracks)
                |> Maybe.withDefault 0

        rowsWithTopAndHeight : List ( Int, ( List PersonId, Float, Float ) )
        rowsWithTopAndHeight =
            rows
                |> List.indexedMap Tuple.pair
                |> List.foldl
                    (\( index, row ) ( top, acc ) ->
                        let
                            height : Float
                            height =
                                row |> List.filterMap (\id -> Dict.get id sizes) |> List.map .height |> List.maximum |> Maybe.withDefault 0
                        in
                        ( top + height + gapAbove (index + 1), ( index, ( row, top, height ) ) :: acc )
                    )
                    ( margin, [] )
                |> Tuple.second
                |> List.reverse

        boxes : Dict PersonId Box
        boxes =
            rowsWithTopAndHeight
                |> List.concatMap
                    (\( _, ( row, top, _ ) ) ->
                        List.filterMap (\id -> Maybe.map2 (\x size -> ( id, Box x top size.width size.height )) (Dict.get id xs) (Dict.get id sizes)) row
                    )
                |> Dict.fromList

        bands : List GenerationBand
        bands =
            List.map
                (\( index, ( row, top, height ) ) ->
                    { top = top - gapAbove index / 2
                    , height = height + gapAbove index / 2 + gapAbove (index + 1) / 2
                    , typicalBirthYear = row |> List.filterMap (\id -> Tree.person id tree |> Maybe.andThen .born) |> median
                    }
                )
                rowsWithTopAndHeight

        all : List Box
        all =
            Dict.values boxes
    in
    { boxes = boxes
    , stubs = []
    , connectors = List.concatMap (\family -> connectorsFor boxes (trackOf family) family) tree.families
    , bands = bands
    , width = (all |> List.map (\b -> b.x + b.width) |> List.maximum |> Maybe.withDefault 0) + margin
    , height = (all |> List.map (\b -> b.y + b.height) |> List.maximum |> Maybe.withDefault 0) + margin
    }


median : List Int -> Maybe Int
median years =
    List.head (List.drop (List.length years // 2) (List.sort years))


average : List Float -> Maybe Float
average values =
    if List.isEmpty values then
        Nothing

    else
        Just (List.sum values / toFloat (List.length values))


indexBy : (Family -> List PersonId) -> (Family -> List a) -> Tree -> Dict PersonId (List a)
indexBy keys values tree =
    List.foldl
        (\family acc -> List.foldl (\key -> Dict.update key (\old -> Just (values family ++ Maybe.withDefault [] old))) acc (keys family))
        Dict.empty
        tree.families


lookup : Dict PersonId (List a) -> PersonId -> List a
lookup dict id =
    Dict.get id dict |> Maybe.withDefault []



-- GENERATIONS


generations : Tree -> Dict PersonId Int
generations tree =
    let
        earliest : Int
        earliest =
            Dict.values tree.people |> List.filterMap .born |> List.minimum |> Maybe.withDefault 0

        byBirth : Dict PersonId Int
        byBirth =
            Dict.map (\_ p -> p.born |> Maybe.map (\year -> (year - earliest) // typicalYearsBetweenParentAndChild) |> Maybe.withDefault 0) tree.people

        gens : Dict PersonId Int
        gens =
            relax (2 * Dict.size tree.people + 2) tree byBirth

        top : Int
        top =
            Dict.values gens |> List.minimum |> Maybe.withDefault 0
    in
    Dict.map (\_ generation -> generation - top) gens


typicalYearsBetweenParentAndChild : Int
typicalYearsBetweenParentAndChild =
    30


relax : Int -> Tree -> Dict PersonId Int -> Dict PersonId Int
relax fuel tree gens =
    let
        next : Dict PersonId Int
        next =
            gens |> pushDown tree |> pullParents tree
    in
    if fuel <= 0 || next == gens then
        next

    else
        relax (fuel - 1) tree next


generationOf : Dict PersonId Int -> PersonId -> Int
generationOf gens id =
    Dict.get id gens |> Maybe.withDefault 0


lowerToAtLeast : Int -> PersonId -> Dict PersonId Int -> Dict PersonId Int
lowerToAtLeast generation id =
    Dict.update id (Maybe.map (max generation))


pushDown : Tree -> Dict PersonId Int -> Dict PersonId Int
pushDown tree gens =
    List.foldl
        (\family acc ->
            case family.partners |> List.map (generationOf acc) |> List.maximum of
                Just generation ->
                    family.children
                        |> List.foldl (lowerToAtLeast (generation + 1)) (List.foldl (lowerToAtLeast generation) acc family.partners)

                Nothing ->
                    acc
        )
        gens
        tree.families


pullParents : Tree -> Dict PersonId Int -> Dict PersonId Int
pullParents tree gens =
    let
        highestChild : Dict PersonId Int
        highestChild =
            List.foldl
                (\family acc ->
                    case family.children |> List.filterMap (\c -> Dict.get c gens) |> List.minimum of
                        Just highest ->
                            List.foldl (\p -> Dict.update p (Just << min highest << Maybe.withDefault highest)) acc family.partners

                        Nothing ->
                            acc
                )
                Dict.empty
                tree.families
    in
    Dict.foldl (\id highest -> lowerToAtLeast (highest - 1) id) gens highestChild



-- ORDER WITHIN ROWS


visitOrder : Tree -> Dict PersonId Int -> List PersonId
visitOrder tree gens =
    let
        roots : List PersonId
        roots =
            Dict.values tree.people
                |> List.sortBy (\p -> ( generationOf gens p.id, Maybe.withDefault 9999 p.born, p.id ))
                |> List.map .id
    in
    visit tree roots Set.empty []


visit : Tree -> List PersonId -> Set PersonId -> List PersonId -> List PersonId
visit tree stack seen acc =
    case stack of
        [] ->
            List.reverse acc

        id :: rest ->
            if Set.member id seen || Tree.person id tree == Nothing then
                visit tree rest seen acc

            else
                let
                    families : List Family
                    families =
                        Tree.familiesOf id tree
                in
                visit tree
                    ((families |> List.concatMap .partners |> List.filter ((/=) id))
                        ++ (families |> List.concatMap .children |> siblingsByBirthMarriedLast tree)
                        ++ rest
                    )
                    (Set.insert id seen)
                    (id :: acc)


siblingsByBirthMarriedLast : Tree -> List PersonId -> List PersonId
siblingsByBirthMarriedLast tree =
    List.sortBy
        (\id ->
            ( if List.any (\family -> List.length family.partners > 1) (Tree.familiesOf id tree) then
                1

              else
                0
            , Tree.person id tree |> Maybe.andThen .born |> Maybe.withDefault 9999
            )
        )


{-| Barycentre ordering: each partner group moves to the average place of
its parents (sweeping down) or children (sweeping up).
-}
untangle : Tree -> PartnerAndSiblingLookup -> List (List PersonId) -> List (List PersonId)
untangle tree links rows =
    let
        parents : Dict PersonId (List PersonId)
        parents =
            indexBy .children .partners tree

        children : Dict PersonId (List PersonId)
        children =
            indexBy .partners .children tree

        sweep : Dict PersonId (List PersonId) -> List PersonId -> ( List (List PersonId), Dict PersonId Float ) -> ( List (List PersonId), Dict PersonId Float )
        sweep neighbours row ( done, placed ) =
            let
                groups : List (List PersonId)
                groups =
                    partnerGroups links row

                count : Float
                count =
                    toFloat (List.length groups)

                key : Int -> List PersonId -> Float
                key index group =
                    group
                        |> List.concatMap (lookup neighbours)
                        |> List.filterMap (\id -> Dict.get id placed)
                        |> average
                        |> Maybe.withDefault ((toFloat index + 0.5) / count)

                ordered : List PersonId
                ordered =
                    groups
                        |> List.indexedMap (\index group -> ( key index group, index, group ))
                        |> List.sortBy (\( k, index, _ ) -> ( k, index ))
                        |> List.concatMap (\( _, _, group ) -> group)

                size : Float
                size =
                    toFloat (List.length ordered)
            in
            -- Every row placed so far, not just the last: rows go by birth year,
            -- so parents can be several rows away.
            ( ordered :: done
            , ordered
                |> List.indexedMap (\index id -> ( id, (toFloat index + 0.5) / size ))
                |> List.foldl (\( id, at ) -> Dict.insert id at) placed
            )

        sweepDown : List (List PersonId) -> List (List PersonId)
        sweepDown =
            List.foldl (sweep parents) ( [], Dict.empty ) >> Tuple.first >> List.reverse

        sweepUp : List (List PersonId) -> List (List PersonId)
        sweepUp =
            List.foldr (sweep children) ( [], Dict.empty ) >> Tuple.first
    in
    List.foldl (\_ acc -> acc |> sweepUp |> sweepDown) rows (List.range 1 8)


partnerGroups : PartnerAndSiblingLookup -> List PersonId -> List (List PersonId)
partnerGroups links row =
    List.foldl
        (\id groups ->
            case groups of
                group :: rest ->
                    if List.any (arePartners links id) group then
                        (group ++ [ id ]) :: rest

                    else
                        [ id ] :: groups

                [] ->
                    [ [ id ] ]
        )
        []
        row
        |> List.reverse


rowsOf : Dict PersonId Int -> List PersonId -> List (List PersonId)
rowsOf gens order =
    let
        deepest : Int
        deepest =
            Dict.values gens |> List.maximum |> Maybe.withDefault 0
    in
    List.range 0 deepest
        |> List.map (\generation -> List.filter (\id -> generationOf gens id == generation) order)
        |> List.filter (not << List.isEmpty)



-- POSITIONS ACROSS


xPositions : Tree -> PartnerAndSiblingLookup -> (PersonId -> Float) -> List (List PersonId) -> Dict PersonId Float
xPositions tree links widthOf rows =
    let
        childOf : Dict PersonId (List Family)
        childOf =
            indexBy .children List.singleton tree

        partnerIn : Dict PersonId (List Family)
        partnerIn =
            indexBy .partners List.singleton tree

        start : Dict PersonId Float
        start =
            List.foldl (placeRow links widthOf (always Nothing)) Dict.empty rows

        wanted : Dict PersonId Float -> List ( PersonId, Float ) -> Maybe ( Float, Float )
        wanted xs members =
            let
                fromParents : List Float
                fromParents =
                    members
                        |> List.concatMap
                            (\( m, offset ) ->
                                lookup childOf m
                                    |> List.filterMap (descentLineStartX widthOf xs)
                                    |> List.map (\anchor -> anchor - offset - widthOf m / 2)
                            )

                fromChildren : List Float
                fromChildren =
                    members
                        |> List.concatMap (\( m, _ ) -> lookup partnerIn m)
                        |> List.filterMap
                            (\family ->
                                Maybe.map2 (-)
                                    (childrenCentre widthOf xs family)
                                    (descentLineStartX widthOf (Dict.fromList members) family)
                            )

                all : List Float
                all =
                    fromParents ++ fromChildren
            in
            average all |> Maybe.map (\mean -> ( mean, toFloat (List.length all) ))

        sweep : List (List PersonId) -> Dict PersonId Float -> Dict PersonId Float
        sweep order xs =
            List.foldl (\row acc -> placeRow links widthOf (wanted acc) row acc) xs order
    in
    List.foldl (\_ xs -> xs |> sweep rows |> sweep (List.reverse rows)) start (List.range 1 6)
        -- End going down, so children end up centred under their parents.
        |> sweep rows


{-| Weighted least squares on each group's wanted left edge, keeping order
and without overlaps.
-}
placeRow : PartnerAndSiblingLookup -> (PersonId -> Float) -> (List ( PersonId, Float ) -> Maybe ( Float, Float )) -> List PersonId -> Dict PersonId Float -> Dict PersonId Float
placeRow links widthOf wanted row xs =
    let
        groups : List (List ( PersonId, Float ))
        groups =
            partnerGroups links row
                |> List.map
                    (\group ->
                        List.foldl
                            (\id ( offset, acc ) -> ( offset + widthOf id + partnerGap, ( id, offset ) :: acc ))
                            ( 0, [] )
                            group
                            |> Tuple.second
                            |> List.reverse
                    )

        widthOfGroup : List ( PersonId, Float ) -> Float
        widthOfGroup members =
            members |> List.map (\( id, offset ) -> offset + widthOf id) |> List.maximum |> Maybe.withDefault 0

        firstOf : List ( PersonId, Float ) -> Maybe PersonId
        firstOf =
            List.head >> Maybe.map Tuple.first

        lastOf : List ( PersonId, Float ) -> Maybe PersonId
        lastOf =
            List.reverse >> firstOf

        packedLefts : List Float
        packedLefts =
            List.foldl
                (\group ( right, previous, acc ) ->
                    let
                        left : Float
                        left =
                            right + (Maybe.map2 (gapBetween links) previous (firstOf group) |> Maybe.withDefault 0)
                    in
                    ( left + widthOfGroup group, lastOf group, left :: acc )
                )
                ( 0, Nothing, [] )
                groups
                |> (\( _, _, acc ) -> List.reverse acc)

        targets : List ( Float, Float )
        targets =
            List.map2
                (\group offset ->
                    case wanted group of
                        Just ( left, weight ) ->
                            ( left - offset, weight )

                        Nothing ->
                            ( (group |> firstOf |> Maybe.andThen (\id -> Dict.get id xs) |> Maybe.withDefault offset) - offset, 0.01 )
                )
                groups
                packedLefts

        lefts : List Float
        lefts =
            List.map2 (+) (poolAdjacentViolators targets) packedLefts
    in
    List.map2 Tuple.pair groups lefts
        |> List.foldl (\( group, left ) acc -> List.foldl (\( id, offset ) -> Dict.insert id (left + offset)) acc group) xs


poolAdjacentViolators : List ( Float, Float ) -> List Float
poolAdjacentViolators wanted =
    List.foldl
        (\( value, weight ) pools -> merge { total = value * weight, weight = weight, count = 1 } pools)
        []
        wanted
        |> List.reverse
        |> List.concatMap (\p -> List.repeat p.count (p.total / p.weight))


type alias Pool =
    { total : Float
    , weight : Float
    , count : Int
    }


merge : Pool -> List Pool -> List Pool
merge next pools =
    case pools of
        top :: rest ->
            if top.total / top.weight > next.total / next.weight then
                merge { total = top.total + next.total, weight = top.weight + next.weight, count = top.count + next.count } rest

            else
                next :: pools

        [] ->
            [ next ]


type alias PartnerAndSiblingLookup =
    { partners : Dict PersonId (List PersonId)
    , siblings : Dict PersonId (List PersonId)
    }


linksOf : Tree -> PartnerAndSiblingLookup
linksOf tree =
    { partners = indexBy .partners .partners tree
    , siblings = indexBy .children .children tree
    }


related : Dict PersonId (List PersonId) -> PersonId -> PersonId -> Bool
related dict a b =
    List.member b (lookup dict a)


gapBetween : PartnerAndSiblingLookup -> PersonId -> PersonId -> Float
gapBetween links a b =
    if arePartners links a b then
        partnerGap

    else if related links.siblings a b then
        siblingGap

    else
        otherGap


arePartners : PartnerAndSiblingLookup -> PersonId -> PersonId -> Bool
arePartners links =
    related links.partners


descentLineStartX : (PersonId -> Float) -> Dict PersonId Float -> Family -> Maybe Float
descentLineStartX widthOf xs family =
    family.partners
        |> List.filterMap (\p -> Dict.get p xs |> Maybe.map (\x -> { x = x, width = widthOf p }))
        |> List.sortBy .x
        |> lineStartX


lineStartX : List { a | x : Float, width : Float } -> Maybe Float
lineStartX partnersByX =
    case partnersByX of
        [] ->
            Nothing

        [ only ] ->
            Just (only.x + only.width / 2)

        first :: second :: _ ->
            Just ((first.x + first.width + second.x) / 2)


childrenCentre : (PersonId -> Float) -> Dict PersonId Float -> Family -> Maybe Float
childrenCentre widthOf xs family =
    let
        placed : List ( PersonId, Float )
        placed =
            List.filterMap (\c -> Dict.get c xs |> Maybe.map (Tuple.pair c)) family.children
    in
    Maybe.map2 (\left right -> (left + right) / 2)
        (placed |> List.map Tuple.second |> List.minimum)
        (placed |> List.map (\( c, x ) -> x + widthOf c) |> List.maximum)


normalise : Dict PersonId Float -> Dict PersonId Float
normalise xs =
    let
        leftmost : Float
        leftmost =
            Dict.values xs |> List.minimum |> Maybe.withDefault 0
    in
    Dict.map (\_ x -> x - leftmost + margin) xs



-- LINES


{-| In each row, families whose sibling bars would overlap get their own
track, counted up from the children; the rest share track 0.
-}
barTracks : (PersonId -> Float) -> Dict PersonId Float -> Dict PersonId Int -> List Family -> Dict ( List PersonId, Int ) Int
barTracks widthOf xs rowOf families =
    let
        barsOf : Family -> List ( ( Int, Float ), ( Float, List PersonId ) )
        barsOf family =
            case descentLineStartX widthOf xs family of
                Just stem ->
                    family.children
                        |> List.filterMap (\c -> Maybe.map2 (\row x -> ( row, x + widthOf c / 2 )) (Dict.get c rowOf) (Dict.get c xs))
                        |> List.foldl (\( row, centre ) -> Dict.update row (Maybe.withDefault [ stem ] >> (::) centre >> Just)) Dict.empty
                        |> Dict.toList
                        |> List.filterMap
                            (\( row, ends ) ->
                                Maybe.map2 (\left right -> ( ( row, left ), ( right, family.partners ) ))
                                    (List.minimum ends)
                                    (List.maximum ends)
                            )

                Nothing ->
                    []

        lowestFree : Dict ( Int, Int ) Float -> Int -> Float -> Int -> Int
        lowestFree rightEnds row left track =
            case Dict.get ( row, track ) rightEnds of
                Just right ->
                    if right + barClearance > left then
                        lowestFree rightEnds row left (track + 1)

                    else
                        track

                Nothing ->
                    track
    in
    families
        |> List.concatMap barsOf
        |> List.sortBy Tuple.first
        |> List.foldl
            (\( ( row, left ), ( right, partners ) ) ( assigned, rightEnds ) ->
                let
                    track : Int
                    track =
                        lowestFree rightEnds row left 0
                in
                ( Dict.insert ( partners, row ) track assigned
                , Dict.insert ( row, track ) right rightEnds
                )
            )
            ( Dict.empty, Dict.empty )
        |> Tuple.first


connectorsFor : Dict PersonId Box -> (PersonId -> Int) -> Family -> List Connector
connectorsFor boxes trackOf family =
    familyLines family.partners
        (family.partners |> List.filterMap (\p -> Dict.get p boxes))
        (family.children
            |> List.filterMap
                (\c ->
                    Dict.get c boxes
                        |> Maybe.map (\child -> { people = [ c ], box = child, busY = child.y - childLineAboveCard - toFloat (trackOf c) * barSpacing })
                )
        )


{-| The marriage line between the partners, and a line from them down to
each child, running across at the child's `busY`.
-}
familyLines : List PersonId -> List Box -> List { people : List PersonId, box : Box, busY : Float } -> List Connector
familyLines family partnerBoxes children =
    let
        partners : List Box
        partners =
            List.sortBy .x partnerBoxes

        start : Maybe ( Float, Float )
        start =
            Maybe.map2
                (\x first ->
                    if List.length partners == 1 then
                        ( x, first.y + first.height )

                    else
                        ( x, first.y + marriageLineBelowCardTop )
                )
                (lineStartX partners)
                (List.head partners)

        marriage : List Connector
        marriage =
            case partners of
                first :: second :: _ ->
                    [ { family = family
                      , people = family
                      , segments = [ across (first.y + marriageLineBelowCardTop) (first.x + first.width) second.x ]
                      }
                    ]

                _ ->
                    []

        descent : List Connector
        descent =
            case start of
                Just ( x, y ) ->
                    List.map
                        (\child ->
                            let
                                childX : Float
                                childX =
                                    child.box.x + child.box.width / 2
                            in
                            { family = family
                            , people = family ++ child.people
                            , segments =
                                [ down x y child.busY
                                , across child.busY x childX
                                , down childX child.busY child.box.y
                                ]
                            }
                        )
                        children

                Nothing ->
                    []
    in
    marriage ++ descent


across : Float -> Float -> Float -> Segment
across y x1 x2 =
    { x = min x1 x2, y = y, length = abs (x2 - x1), horizontal = True }


down : Float -> Float -> Float -> Segment
down x y1 y2 =
    { x = x, y = min y1 y2, length = abs (y2 - y1), horizontal = False }
