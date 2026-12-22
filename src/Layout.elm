module Layout exposing
    ( Box
    , Connector
    , GenerationBand
    , Layout
    , Segment
    , SiblingBar
    , Size
    , descentStart
    , generationCount
    , generations
    , layout
    , lowestTracksKeepingClearance
    )

{-| Places everyone in rows by generation: partners joined side by side, children
centred under their parents, and lines for marriages and descent.

The layout only needs each card's size, so it can be tested without a
browser and used for both screen and print.

-}

import Dict exposing (Dict)
import Set exposing (Set)
import Tree exposing (Family, FamilyId, Person, PersonId, Tree)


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
    , connectors : List Connector
    , bands : List GenerationBand
    , parentsAlone : Set PersonId
    , width : Float
    , height : Float
    }


type alias GenerationBand =
    { top : Float
    , height : Float
    , typicalBirthYear : Maybe Int
    }


margin : Float
margin =
    32


gapBetweenPartnersNotJoined : Float
gapBetweenPartnersNotJoined =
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


marriageLineBelowRow : Float
marriageLineBelowRow =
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


generationCount : Tree -> Int
generationCount =
    separateFamiliesLargestFirst
        >> List.head
        >> Maybe.map (generations >> Dict.values >> Set.fromList >> Set.size)
        >> Maybe.withDefault 0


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
    , connectors = List.concatMap .connectors placed
    , bands = List.head parts |> Maybe.map .bands |> Maybe.withDefault []
    , parentsAlone = List.foldl (.parentsAlone >> Set.union) Set.empty placed
    , width = placed |> List.map .width |> List.maximum |> Maybe.withDefault 0
    , height = placed |> List.map .height |> List.maximum |> Maybe.withDefault 0
    }


moveBy : Float -> Float -> Layout -> Layout
moveBy dx dy part =
    { boxes = Dict.map (\_ b -> { b | x = b.x + dx, y = b.y + dy }) part.boxes
    , connectors = List.map (\c -> { c | segments = List.map (\s -> { s | x = s.x + dx, y = s.y + dy }) c.segments }) part.connectors
    , bands = List.map (\b -> { b | top = b.top + dy }) part.bands
    , parentsAlone = part.parentsAlone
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


type alias PlacedRow =
    { index : Int
    , people : List PersonId
    , top : Float
    , height : Float
    }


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
            rowsOf gens (visitOrder tree gens)
                |> List.map (partnerGroups links >> List.concatMap (remarriedBetweenTheirPartners links))
                |> untangle tree links

        parentsAlone : Set PersonId
        parentsAlone =
            tree.families |> List.map .partners |> List.filter (\partners -> List.length partners == 1) |> List.concat |> Set.fromList

        partnersAt : PartnersAt
        partnersAt positions family =
            family.partners
                |> List.filterMap (\p -> Dict.get p positions |> Maybe.map (\x -> { x = x, width = widthOf p, isParentAlone = Set.member p parentsAlone }))
                |> List.sortBy .x

        xs : Dict PersonId Float
        xs =
            xPositions tree links widthOf partnersAt rows |> normalise

        rowOf : Dict PersonId Int
        rowOf =
            rows
                |> List.indexedMap (\index row -> List.map (\id -> ( id, index )) row)
                |> List.concat
                |> Dict.fromList

        tracks : Dict ( FamilyId, Int ) Track
        tracks =
            let
                ( withMarriageLine, withoutMarriageLine ) =
                    List.partition (partnersAt xs >> marriageLineEnds >> (/=) Nothing) tree.families

                barsOf : List Family -> List SiblingBar
                barsOf =
                    List.concatMap (siblingBars widthOf (partnersAt xs) xs rowOf)
            in
            aboveOverlapping barClearance
                (barsOf withMarriageLine)
                (barsOf withoutMarriageLine)

        marriageTracks : Dict ( FamilyId, Int ) Track
        marriageTracks =
            tree.families
                |> List.filterMap (marriageBar (partnersAt xs) rowOf)
                |> lowestTracksKeepingClearance barClearance

        highestRaise : Dict ( FamilyId, Int ) Track -> Int -> Float
        highestRaise barTracks row =
            barTracks
                |> Dict.filter (\( _, barRow ) _ -> barRow == row)
                |> Dict.values
                |> List.maximum
                |> Maybe.withDefault 0
                |> raisedBy

        gapAbove : Int -> Float
        gapAbove row =
            rowGap + highestRaise tracks row + highestRaise marriageTracks (row - 1)

        raiseIn : Dict ( FamilyId, Int ) Track -> Family -> PersonId -> Float
        raiseIn barTracks family member =
            Dict.get member rowOf
                |> Maybe.andThen (\row -> Dict.get ( family.id, row ) barTracks)
                |> Maybe.withDefault 0
                |> raisedBy

        rowBottomAndTopOfNext : Int -> ( Float, Float )
        rowBottomAndTopOfNext index =
            let
                bottom : Float
                bottom =
                    placedRows |> List.filter (\row -> row.index == index) |> List.map (\row -> row.top + row.height) |> List.sum
            in
            ( bottom, bottom + gapAbove (index + 1) )

        barHeights : Family -> BarHeights
        barHeights family =
            { siblingRaise = raiseIn tracks family
            , marriageY =
                case lowestRow rowOf family.partners of
                    Just row ->
                        let
                            ( bottom, topOfNext ) =
                                rowBottomAndTopOfNext row
                        in
                        case Dict.get ( family.id, row + 1 ) tracks of
                            Just track ->
                                topOfNext - childLineAboveCard - raisedBy track

                            Nothing ->
                                bottom
                                    + marriageLineBelowRow
                                    + raisedBy (Dict.get ( family.id, row ) marriageTracks |> Maybe.withDefault 0)

                    Nothing ->
                        0
            }

        tallestPartnerHeight : Dict PersonId Float
        tallestPartnerHeight =
            rows
                |> List.concatMap (partnerGroups links)
                |> List.concatMap
                    (\group ->
                        let
                            tallest : Float
                            tallest =
                                group |> List.filterMap (\id -> Dict.get id sizes |> Maybe.map .height) |> List.maximum |> Maybe.withDefault 0
                        in
                        List.map (\id -> ( id, tallest )) group
                    )
                |> Dict.fromList

        placedRows : List PlacedRow
        placedRows =
            rows
                |> List.indexedMap Tuple.pair
                |> List.foldl
                    (\( index, people ) ( top, placed ) ->
                        let
                            height : Float
                            height =
                                people |> List.filterMap (\id -> Dict.get id sizes) |> List.map .height |> List.maximum |> Maybe.withDefault 0
                        in
                        ( top + height + gapAbove (index + 1), { index = index, people = people, top = top, height = height } :: placed )
                    )
                    ( margin, [] )
                |> Tuple.second
                |> List.reverse

        boxes : Dict PersonId Box
        boxes =
            placedRows
                |> List.concatMap
                    (\row ->
                        List.filterMap (\id -> Maybe.map3 (\x size height -> ( id, Box x row.top size.width height )) (Dict.get id xs) (Dict.get id sizes) (Dict.get id tallestPartnerHeight)) row.people
                    )
                |> Dict.fromList

        bands : List GenerationBand
        bands =
            List.map
                (\row ->
                    { top = row.top - gapAbove row.index / 2
                    , height = row.height + (gapAbove row.index + gapAbove (row.index + 1)) / 2
                    , typicalBirthYear = row.people |> List.filterMap (\id -> Tree.person id tree |> Maybe.andThen Tree.birthYear) |> median
                    }
                )
                placedRows

        all : List Box
        all =
            Dict.values boxes
    in
    { boxes = boxes
    , connectors = List.concatMap (\family -> connectorsFor { boxes = boxes, parentsAlone = parentsAlone } (barHeights family) family) tree.families
    , bands = bands
    , parentsAlone = parentsAlone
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
            Dict.values tree.people |> List.filterMap Tree.birthYear |> List.minimum |> Maybe.withDefault 0

        byBirth : Dict PersonId Int
        byBirth =
            Dict.map (\_ p -> Tree.birthYear p |> Maybe.map (\year -> (year - earliest) // typicalYearsBetweenParentAndChild) |> Maybe.withDefault 0) tree.people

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
                |> List.sortBy (\p -> ( generationOf gens p.id, Maybe.withDefault 9999 (Tree.birthYear p), p.id ))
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
            , Tree.person id tree |> Maybe.andThen Tree.birthYear |> Maybe.withDefault 9999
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


{-| Partners next to each other are drawn joined, so this walks from someone
with few partners along the marriages: first wife, husband, second wife. Only
someone's third partner and on ends up apart from them.
-}
remarriedBetweenTheirPartners : PartnerAndSiblingLookup -> List PersonId -> List PersonId
remarriedBetweenTheirPartners links group =
    let
        partnersOf : PersonId -> List PersonId
        partnersOf id =
            List.filter (\other -> other /= id && arePartners links id other) group

        fewestPartnersFirst : List PersonId -> List PersonId
        fewestPartnersFirst =
            List.sortBy (partnersOf >> List.length)

        walk : List PersonId -> List PersonId -> List PersonId
        walk stack walked =
            case stack of
                [] ->
                    List.reverse walked

                id :: rest ->
                    if List.member id walked then
                        walk rest walked

                    else
                        walk (fewestPartnersFirst (partnersOf id) ++ rest) (id :: walked)
    in
    walk (fewestPartnersFirst group) []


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


xPositions : Tree -> PartnerAndSiblingLookup -> (PersonId -> Float) -> PartnersAt -> List (List PersonId) -> Dict PersonId Float
xPositions tree links widthOf partnersAt rows =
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
                                    |> List.filterMap (partnersAt xs >> lineStartX)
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
                                    (partnersAt (Dict.fromList members) family |> lineStartX)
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
                            (\id placed ->
                                case placed of
                                    ( previous, offset ) :: _ ->
                                        ( id, offset + widthOf previous + gapBetween links previous id ) :: placed

                                    [] ->
                                        [ ( id, 0 ) ]
                            )
                            []
                            group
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
            -- Whole pixels, so that rounding errors never part or overlap joined cards.
            List.map2 (\shift packedLeft -> toFloat (round (shift + packedLeft))) (poolAdjacentViolators targets) packedLefts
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
        0

    else if List.any (arePartners links b) (lookup links.partners a) then
        gapBetweenPartnersNotJoined

    else if related links.siblings a b then
        siblingGap

    else
        otherGap


arePartners : PartnerAndSiblingLookup -> PersonId -> PersonId -> Bool
arePartners links =
    related links.partners


{-| A partner's card, as far as the lines from it need to know.
-}
type alias Partner =
    { x : Float
    , width : Float
    , isParentAlone : Bool
    }


{-| A family's partners from left to right, wherever everyone has been placed.
-}
type alias PartnersAt =
    Dict PersonId Float -> Family -> List Partner


lineStartX : List Partner -> Maybe Float
lineStartX partnersByX =
    case partnersByX of
        [] ->
            Nothing

        [ only ] ->
            Just (centreOf only)

        first :: second :: _ ->
            Just
                (if joined first second then
                    second.x

                 else if second.isParentAlone then
                    second.x + second.width / 4

                 else
                    centreOf second
                )


joined : Partner -> Partner -> Bool
joined left right =
    left.x + left.width == right.x


centreOf : Partner -> Float
centreOf partner =
    partner.x + partner.width / 2


{-| In line with the line to their own parents, unless children of theirs
alone hang there.
-}
marriageLineLeavesAt : Partner -> Float
marriageLineLeavesAt partner =
    if partner.isParentAlone then
        partner.x + partner.width * 3 / 4

    else
        centreOf partner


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


type alias SiblingBar =
    { family : FamilyId
    , row : Int
    , left : Float
    , right : Float
    }


{-| The bar above a family's children in the row below their parents also
carries the marriage line, so that the two run on as one.
-}
siblingBars : (PersonId -> Float) -> (Family -> List Partner) -> Dict PersonId Float -> Dict PersonId Int -> Family -> List SiblingBar
siblingBars widthOf partnersOf xs rowOf family =
    let
        partners : List Partner
        partners =
            partnersOf family
    in
    case lineStartX partners of
        Just stem ->
            let
                withMarriageLine : Int -> ( Float, Float ) -> ( Float, Float )
                withMarriageLine row ends =
                    case ( marriageLineEnds partners, lowestRow rowOf family.partners == Just (row - 1) ) of
                        ( Just ( left, right ), True ) ->
                            ends |> stretchTo left |> stretchTo right

                        _ ->
                            ends
            in
            family.children
                |> List.filterMap (\c -> Maybe.map2 (\row x -> ( row, x + widthOf c / 2 )) (Dict.get c rowOf) (Dict.get c xs))
                |> List.foldl (\( row, centre ) -> Dict.update row (Maybe.withDefault ( stem, stem ) >> stretchTo centre >> Just)) Dict.empty
                |> Dict.map withMarriageLine
                |> Dict.foldr (\row ( left, right ) bars -> SiblingBar family.id row left right :: bars) []

        Nothing ->
            []


{-| A line of its own for a marriage with no children in the row below.
-}
marriageBar : (Family -> List Partner) -> Dict PersonId Int -> Family -> Maybe SiblingBar
marriageBar partnersOf rowOf family =
    lowestRow rowOf family.partners
        |> Maybe.andThen
            (\row ->
                if List.any (\child -> Dict.get child rowOf == Just (row + 1)) family.children then
                    Nothing

                else
                    marriageLineEnds (partnersOf family)
                        |> Maybe.map (\( left, right ) -> SiblingBar family.id row left right)
            )


marriageLineEnds : List Partner -> Maybe ( Float, Float )
marriageLineEnds partners =
    case partners of
        first :: second :: _ ->
            if joined first second then
                Nothing

            else
                lineStartX partners
                    |> Maybe.map (\arrivesAt -> stretchTo arrivesAt ( marriageLineLeavesAt first, marriageLineLeavesAt first ))

        _ ->
            Nothing


lowestRow : Dict PersonId Int -> List PersonId -> Maybe Int
lowestRow rowOf =
    List.filterMap (\id -> Dict.get id rowOf) >> List.maximum


stretchTo : Float -> ( Float, Float ) -> ( Float, Float )
stretchTo x ( left, right ) =
    ( min left x, max right x )


type alias Track =
    Int


lowestTracksKeepingClearance : Float -> List SiblingBar -> Dict ( FamilyId, Int ) Track
lowestTracksKeepingClearance clearance bars =
    let
        lowestClearTrack : Dict ( Int, Track ) Float -> SiblingBar -> Track -> Track
        lowestClearTrack rightEnds bar track =
            case Dict.get ( bar.row, track ) rightEnds of
                Just right ->
                    if right + clearance > bar.left then
                        lowestClearTrack rightEnds bar (track + 1)

                    else
                        track

                Nothing ->
                    track
    in
    bars
        |> List.sortBy (\bar -> ( bar.row, bar.left ))
        |> List.foldl
            (\bar ( tracks, rightEnds ) ->
                let
                    track : Track
                    track =
                        lowestClearTrack rightEnds bar 0
                in
                ( Dict.insert ( bar.family, bar.row ) track tracks
                , Dict.insert ( bar.row, track ) bar.right rightEnds
                )
            )
            ( Dict.empty, Dict.empty )
        |> Tuple.first


{-| Bars that carry a marriage line go above all they overlap: the second
partner's line then ends there, instead of running down into a line to
someone else's child.
-}
aboveOverlapping : Float -> List SiblingBar -> List SiblingBar -> Dict ( FamilyId, Int ) Track
aboveOverlapping clearance withMarriageLine others =
    let
        lowest : Dict ( FamilyId, Int ) Track
        lowest =
            lowestTracksKeepingClearance clearance others

        overlaps : SiblingBar -> SiblingBar -> Bool
        overlaps a b =
            a.row == b.row && a.left <= b.right + clearance && b.left <= a.right + clearance

        placeAbove : SiblingBar -> List ( SiblingBar, Track ) -> List ( SiblingBar, Track )
        placeAbove bar placed =
            ( bar
            , placed
                |> List.filter (Tuple.first >> overlaps bar)
                |> List.map (Tuple.second >> (+) 1)
                |> List.maximum
                |> Maybe.withDefault 0
            )
                :: placed
    in
    withMarriageLine
        |> List.foldl placeAbove
            (List.map (\bar -> ( bar, Dict.get ( bar.family, bar.row ) lowest |> Maybe.withDefault 0 )) others)
        |> List.map (\( bar, track ) -> ( ( bar.family, bar.row ), track ))
        |> Dict.fromList


raisedBy : Track -> Float
raisedBy track =
    toFloat track * barSpacing


type alias BarHeights =
    { siblingRaise : PersonId -> Float
    , marriageY : Float
    }


{-| Where the line to a family's children leaves the cards of its partners:
below the edge where the two are joined, or below the later of two apart.
-}
descentStart : { a | boxes : Dict PersonId Box, parentsAlone : Set PersonId } -> Family -> Maybe ( Float, Float )
descentStart placed family =
    let
        partners : List ( Partner, Box )
        partners =
            partnerBoxes placed family
    in
    Maybe.map2 Tuple.pair
        (partners |> List.map Tuple.first |> lineStartX)
        (partners |> List.take 2 |> List.reverse |> List.head |> Maybe.map (\( _, box ) -> box.y + box.height))


partnerBoxes : { a | boxes : Dict PersonId Box, parentsAlone : Set PersonId } -> Family -> List ( Partner, Box )
partnerBoxes { boxes, parentsAlone } family =
    family.partners
        |> List.filterMap (\p -> Dict.get p boxes |> Maybe.map (\box -> ( { x = box.x, width = box.width, isParentAlone = Set.member p parentsAlone }, box )))
        |> List.sortBy (Tuple.second >> .x)


connectorsFor : { boxes : Dict PersonId Box, parentsAlone : Set PersonId } -> BarHeights -> Family -> List Connector
connectorsFor placed { siblingRaise, marriageY } family =
    let
        start : Maybe ( Float, Float )
        start =
            descentStart placed family

        marriage : List Connector
        marriage =
            case ( partnerBoxes placed family, start ) of
                ( ( first, firstBox ) :: ( second, _ ) :: _, Just ( x, y ) ) ->
                    if joined first second then
                        []

                    else
                        let
                            leavesAt : Float
                            leavesAt =
                                marriageLineLeavesAt first
                        in
                        [ { family = family.partners
                          , people = family.partners
                          , segments =
                                [ down leavesAt (firstBox.y + firstBox.height) marriageY
                                , across marriageY leavesAt x
                                , down x y marriageY
                                ]
                          }
                        ]

                _ ->
                    []

        descent : List Connector
        descent =
            case start of
                Just ( x, y ) ->
                    family.children
                        |> List.filterMap
                            (\c ->
                                Dict.get c placed.boxes
                                    |> Maybe.map
                                        (\child ->
                                            let
                                                busY : Float
                                                busY =
                                                    child.y - childLineAboveCard - siblingRaise c

                                                childX : Float
                                                childX =
                                                    child.x + child.width / 2
                                            in
                                            { family = family.partners
                                            , people = family.partners ++ [ c ]
                                            , segments =
                                                [ down x y busY
                                                , across busY x childX
                                                , down childX busY child.y
                                                ]
                                            }
                                        )
                            )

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
