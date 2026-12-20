module Layout exposing
    ( Box
    , Connector
    , GenerationBand
    , Layout
    , Segment
    , Size
    , generations
    , layout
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
-}
type alias Connector =
    { people : List PersonId
    , segments : List Segment
    }


type alias Layout =
    { boxes : Dict PersonId Box
    , connectors : List Connector
    , bands : List GenerationBand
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


partnerGap : Float
partnerGap =
    40


siblingGap : Float
siblingGap =
    24


otherGap : Float
otherGap =
    56


rowGap : Float
rowGap =
    72


marriageLineBelowCardTop : Float
marriageLineBelowCardTop =
    30


childLineAboveCard : Float
childLineAboveCard =
    28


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
    { boxes = List.foldl (\part acc -> Dict.union part.boxes acc) Dict.empty placed
    , connectors = List.concatMap .connectors placed
    , bands = placed |> List.reverse |> List.head |> Maybe.map .bands |> Maybe.withDefault []
    , width = placed |> List.map .width |> List.maximum |> Maybe.withDefault 0
    , height = placed |> List.map .height |> List.maximum |> Maybe.withDefault 0
    }


moveBy : Float -> Float -> Layout -> Layout
moveBy dx dy part =
    { boxes = Dict.map (\_ b -> { b | x = b.x + dx, y = b.y + dy }) part.boxes
    , connectors = List.map (\c -> { c | segments = List.map (\s -> { s | x = s.x + dx, y = s.y + dy }) c.segments }) part.connectors
    , bands = List.map (\b -> { b | top = b.top + dy }) part.bands
    , width = part.width + dx
    , height = part.height + dy
    }


separateFamiliesLargestFirst : Tree -> List Tree
separateFamiliesLargestFirst tree =
    let
        neighbours : Dict PersonId (List PersonId)
        neighbours =
            List.foldl
                (\family acc ->
                    let
                        members : List PersonId
                        members =
                            family.partners ++ family.children
                    in
                    List.foldl (\m -> Dict.update m (\old -> Just (members ++ Maybe.withDefault [] old))) acc members
                )
                Dict.empty
                tree.families

        reach : List PersonId -> Set PersonId -> Set PersonId
        reach stack seen =
            case stack of
                [] ->
                    seen

                id :: rest ->
                    if Set.member id seen then
                        reach rest seen

                    else
                        reach (Maybe.withDefault [] (Dict.get id neighbours) ++ rest) (Set.insert id seen)

        split : List PersonId -> Set PersonId -> List (Set PersonId) -> List (Set PersonId)
        split ids seen acc =
            case ids of
                [] ->
                    acc

                id :: rest ->
                    if Set.member id seen then
                        split rest seen acc

                    else
                        let
                            part : Set PersonId
                            part =
                                reach [ id ] Set.empty
                        in
                        split rest (Set.union part seen) (part :: acc)
    in
    split (Dict.keys tree.people) Set.empty []
        |> List.sortBy (\part -> ( negate (Set.size part), Set.toList part ))
        |> List.map
            (\part ->
                { tree
                    | people = Dict.filter (\id _ -> Set.member id part) tree.people
                    , families = List.filter (\family -> List.any (\p -> Set.member p part) (family.partners ++ family.children)) tree.families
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

        rowsWithTopAndHeight : List ( List PersonId, Float, Float )
        rowsWithTopAndHeight =
            rows
                |> List.foldl
                    (\row ( top, acc ) ->
                        let
                            height : Float
                            height =
                                row |> List.filterMap (\id -> Dict.get id sizes) |> List.map .height |> List.maximum |> Maybe.withDefault 0
                        in
                        ( top + height + rowGap, ( row, top, height ) :: acc )
                    )
                    ( margin, [] )
                |> Tuple.second
                |> List.reverse

        boxes : Dict PersonId Box
        boxes =
            List.foldl
                (\( row, top, _ ) acc ->
                    List.foldl
                        (\id inner ->
                            case ( Dict.get id xs, Dict.get id sizes ) of
                                ( Just x, Just size ) ->
                                    Dict.insert id (Box x top size.width size.height) inner

                                _ ->
                                    inner
                        )
                        acc
                        row
                )
                Dict.empty
                rowsWithTopAndHeight

        bands : List GenerationBand
        bands =
            List.map
                (\( row, top, height ) ->
                    { top = top - rowGap / 2
                    , height = height + rowGap
                    , typicalBirthYear = row |> List.filterMap (\id -> Tree.person id tree |> Maybe.andThen .born) |> median
                    }
                )
                rowsWithTopAndHeight

        all : List Box
        all =
            Dict.values boxes
    in
    { boxes = boxes
    , connectors = List.concatMap (connectorsFor boxes) tree.families
    , bands = bands
    , width = (all |> List.map (\b -> b.x + b.width) |> List.maximum |> Maybe.withDefault 0) + margin
    , height = (all |> List.map (\b -> b.y + b.height) |> List.maximum |> Maybe.withDefault 0) + margin
    }


median : List Int -> Maybe Int
median years =
    List.head (List.drop (List.length years // 2) (List.sort years))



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
        linked : (Family -> List PersonId) -> (Family -> List PersonId) -> Dict PersonId (List PersonId)
        linked from to =
            List.foldl
                (\family acc -> List.foldl (\id -> Dict.update id (\old -> Just (to family ++ Maybe.withDefault [] old))) acc (from family))
                Dict.empty
                tree.families

        parents : Dict PersonId (List PersonId)
        parents =
            linked .children .partners

        children : Dict PersonId (List PersonId)
        children =
            linked .partners .children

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
                    case group |> List.concatMap (\id -> Maybe.withDefault [] (Dict.get id neighbours)) |> List.filterMap (\id -> Dict.get id placed) of
                        [] ->
                            (toFloat index + 0.5) / count

                        places ->
                            List.sum places / toFloat (List.length places)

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
            ( ordered :: done
            , ordered |> List.indexedMap (\index id -> ( id, (toFloat index + 0.5) / size )) |> Dict.fromList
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
            List.foldl (\family acc -> List.foldl (\c -> Dict.update c (\old -> Just (family :: Maybe.withDefault [] old))) acc family.children) Dict.empty tree.families

        partnerIn : Dict PersonId (List Family)
        partnerIn =
            List.foldl (\family acc -> List.foldl (\p -> Dict.update p (\old -> Just (family :: Maybe.withDefault [] old))) acc family.partners) Dict.empty tree.families

        familiesFrom : Dict PersonId (List Family) -> PersonId -> List Family
        familiesFrom dict id =
            Maybe.withDefault [] (Dict.get id dict)

        start : Dict PersonId Float
        start =
            List.foldl (\row xs -> placeRow links widthOf (\_ _ -> Nothing) row xs) Dict.empty rows

        wanted : Dict PersonId Float -> List ( PersonId, Float ) -> Maybe ( Float, Float )
        wanted xs members =
            let
                offsetOf : PersonId -> Float
                offsetOf id =
                    members |> List.filter (\( m, _ ) -> m == id) |> List.head |> Maybe.map Tuple.second |> Maybe.withDefault 0

                fromParents : List Float
                fromParents =
                    members
                        |> List.concatMap
                            (\( m, offset ) ->
                                familiesFrom childOf m
                                    |> List.filterMap (descentLineStartX widthOf xs)
                                    |> List.map (\anchor -> anchor - offset - widthOf m / 2)
                            )

                fromChildren : List Float
                fromChildren =
                    members
                        |> List.concatMap (\( m, _ ) -> familiesFrom partnerIn m)
                        |> List.filterMap
                            (\family ->
                                let
                                    here : List PersonId
                                    here =
                                        members |> List.map Tuple.first |> List.filter (\m -> List.member m family.partners)
                                in
                                Maybe.map2 (\centre anchor -> centre - anchor)
                                    (childrenCentre widthOf xs family)
                                    (descentLineStartX widthOf (Dict.fromList (List.map (\m -> ( m, offsetOf m )) here)) { family | partners = here })
                            )

                all : List Float
                all =
                    fromParents ++ fromChildren
            in
            if List.isEmpty all then
                Nothing

            else
                Just ( List.sum all / toFloat (List.length all), toFloat (List.length all) )

        sweep : List (List PersonId) -> Dict PersonId Float -> Dict PersonId Float
        sweep order xs =
            List.foldl (\row acc -> placeRow links widthOf (\_ members -> wanted acc members) row acc) xs order
    in
    List.foldl (\_ xs -> xs |> sweep rows |> sweep (List.reverse rows)) start (List.range 1 6)
        -- End going down, so children end up centred under their parents.
        |> sweep rows


{-| Weighted least squares on each group's wanted left edge, keeping order
and without overlaps.
-}
placeRow : PartnerAndSiblingLookup -> (PersonId -> Float) -> (Float -> List ( PersonId, Float ) -> Maybe ( Float, Float )) -> List PersonId -> Dict PersonId Float -> Dict PersonId Float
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

        -- Each group's left edge if packed tight, from the left of the row.
        packed : List Float
        packed =
            List.map2 Tuple.pair groups (Nothing :: List.map Just groups)
                |> List.foldl
                    (\( group, previous ) ( left, acc ) ->
                        let
                            gap : Float
                            gap =
                                case Maybe.map2 (gapBetween links) (Maybe.andThen lastOf previous) (firstOf group) of
                                    Just g ->
                                        g

                                    Nothing ->
                                        0

                            here : Float
                            here =
                                left + gap
                        in
                        ( here + widthOfGroup group, here :: acc )
                    )
                    ( 0, [] )
                |> Tuple.second
                |> List.reverse

        targets : List ( Float, Float )
        targets =
            List.map2
                (\group offset ->
                    let
                        currentLeft : Float
                        currentLeft =
                            group |> firstOf |> Maybe.andThen (\id -> Dict.get id xs) |> Maybe.withDefault offset
                    in
                    case wanted currentLeft group of
                        Just ( left, weight ) ->
                            ( left - offset, weight )

                        Nothing ->
                            ( currentLeft - offset, 0.01 )
                )
                groups
                packed

        lefts : List Float
        lefts =
            List.map2 (+) (poolAdjacentViolators targets) packed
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
    { partners : Dict PersonId (Set PersonId)
    , siblings : Dict PersonId (Set PersonId)
    }


linksOf : Tree -> PartnerAndSiblingLookup
linksOf tree =
    let
        among : (Family -> List PersonId) -> Dict PersonId (Set PersonId)
        among members =
            List.foldl
                (\family acc ->
                    let
                        group : Set PersonId
                        group =
                            Set.fromList (members family)
                    in
                    Set.foldl (\id -> Dict.update id (Maybe.withDefault Set.empty >> Set.union (Set.remove id group) >> Just)) acc group
                )
                Dict.empty
                tree.families
    in
    { partners = among .partners
    , siblings = among .children
    }


related : Dict PersonId (Set PersonId) -> PersonId -> PersonId -> Bool
related dict a b =
    Dict.get a dict |> Maybe.map (Set.member b) |> Maybe.withDefault False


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
    case family.partners |> List.filterMap (\p -> Dict.get p xs |> Maybe.map (Tuple.pair p)) |> List.sortBy Tuple.second of
        [] ->
            Nothing

        [ ( only, x ) ] ->
            Just (x + widthOf only / 2)

        ( first, x ) :: ( _, nextX ) :: _ ->
            Just ((x + widthOf first + nextX) / 2)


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


connectorsFor : Dict PersonId Box -> Family -> List Connector
connectorsFor boxes family =
    let
        partners : List Box
        partners =
            family.partners |> List.filterMap (\p -> Dict.get p boxes) |> List.sortBy .x

        start : Maybe ( Float, Float )
        start =
            case partners of
                [] ->
                    Nothing

                [ only ] ->
                    Just ( only.x + only.width / 2, only.y + only.height )

                first :: second :: _ ->
                    Just ( (first.x + first.width + second.x) / 2, first.y + marriageLineBelowCardTop )

        marriage : List Connector
        marriage =
            case partners of
                first :: second :: _ ->
                    [ { people = family.partners
                      , segments = [ across (first.y + marriageLineBelowCardTop) (first.x + first.width) second.x ]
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
                                Dict.get c boxes
                                    |> Maybe.map
                                        (\child ->
                                            let
                                                busY : Float
                                                busY =
                                                    child.y - childLineAboveCard

                                                childX : Float
                                                childX =
                                                    child.x + child.width / 2
                                            in
                                            { people = family.partners ++ [ c ]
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
