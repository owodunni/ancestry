module Layout exposing
    ( Box
    , Connector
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
    , width : Float
    , height : Float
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


{-| How far below the top of a card the marriage line runs.
-}
marriageDrop : Float
marriageDrop =
    30


{-| How far above a child's card the line from their parents runs across.
-}
busRise : Float
busRise =
    28


layout : (Person -> Size) -> Tree -> Layout
layout sizeOf tree =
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

        rows : List (List PersonId)
        rows =
            rowsOf gens (visitOrder tree gens)

        pack : List ( PersonId, Float ) -> Dict PersonId Float -> Dict PersonId Float
        pack =
            packRow tree widthOf

        start : Dict PersonId Float
        start =
            List.foldl (\row placed -> pack (List.map (\id -> ( id, 0 )) row) placed) Dict.empty rows

        xs : Dict PersonId Float
        xs =
            start
                |> topDown tree widthOf pack rows
                |> bottomUp tree widthOf pack rows
                |> topDown tree widthOf pack rows
                |> normalise

        boxes : Dict PersonId Box
        boxes =
            rows
                |> List.foldl
                    (\row ( top, acc ) ->
                        let
                            height : Float
                            height =
                                row |> List.filterMap (\id -> Dict.get id sizes) |> List.map .height |> List.maximum |> Maybe.withDefault 0
                        in
                        ( top + height + rowGap
                        , List.foldl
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
                    )
                    ( margin, Dict.empty )
                |> Tuple.second

        all : List Box
        all =
            Dict.values boxes
    in
    { boxes = boxes
    , connectors = List.concatMap (connectorsFor boxes) tree.families
    , width = (all |> List.map (\b -> b.x + b.width) |> List.maximum |> Maybe.withDefault 0) + margin
    , height = (all |> List.map (\b -> b.y + b.height) |> List.maximum |> Maybe.withDefault 0) + margin
    }



-- GENERATIONS


{-| Each person's generation, counting down from 0 at the top. Partners
share a generation, and children are always below their parents.
-}
generations : Tree -> Dict PersonId Int
generations tree =
    relax (2 * Dict.size tree.people + 2) tree (Dict.map (\_ _ -> 0) tree.people)


relax : Int -> Tree -> Dict PersonId Int -> Dict PersonId Int
relax fuel tree gens =
    let
        next : Dict PersonId Int
        next =
            gens |> pushDown tree |> pullFounders tree
    in
    if fuel <= 0 || next == gens then
        next

    else
        relax (fuel - 1) tree next


generationOf : Dict PersonId Int -> PersonId -> Int
generationOf gens id =
    Dict.get id gens |> Maybe.withDefault 0


{-| Moves someone down to at least this generation.
-}
lower : Int -> PersonId -> Dict PersonId Int -> Dict PersonId Int
lower generation id =
    Dict.update id (Maybe.map (max generation))


pushDown : Tree -> Dict PersonId Int -> Dict PersonId Int
pushDown tree gens =
    List.foldl
        (\family acc ->
            case family.partners |> List.map (generationOf acc) |> List.maximum of
                Just generation ->
                    family.children
                        |> List.foldl (lower (generation + 1)) (List.foldl (lower generation) acc family.partners)

                Nothing ->
                    acc
        )
        gens
        tree.families


{-| Brings people with no known parents down to just above their children,
so someone who married into the family sits beside their partner.
-}
pullFounders : Tree -> Dict PersonId Int -> Dict PersonId Int
pullFounders tree gens =
    List.foldl
        (\family acc ->
            if List.all (\p -> List.isEmpty (Tree.parentsOf p tree)) family.partners then
                case family.children |> List.filterMap (\c -> Dict.get c acc) |> List.minimum of
                    Just highest ->
                        List.foldl (lower (highest - 1)) acc family.partners

                    Nothing ->
                        acc

            else
                acc
        )
        gens
        tree.families



-- ORDER WITHIN ROWS


{-| Everyone, in the order they should appear left to right within their
row: each person, then their partners, then their children's families.
-}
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
                        ++ (families |> List.concatMap .children |> siblingOrder tree)
                        ++ rest
                    )
                    (Set.insert id seen)
                    (id :: acc)


{-| Siblings by birth, but those with partners last, so a partner who
married in sits at the end of the row instead of splitting the siblings.
-}
siblingOrder : Tree -> List PersonId -> List PersonId
siblingOrder tree =
    List.sortBy
        (\id ->
            ( if List.any (\family -> List.length family.partners > 1) (Tree.familiesOf id tree) then
                1

              else
                0
            , Tree.person id tree |> Maybe.andThen .born |> Maybe.withDefault 9999
            )
        )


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


{-| Places a row left to right, each person as near as possible to where
they want to be without overlapping the one before.
-}
packRow : Tree -> (PersonId -> Float) -> List ( PersonId, Float ) -> Dict PersonId Float -> Dict PersonId Float
packRow tree widthOf wanted xs =
    List.foldl
        (\( id, want ) ( previous, acc ) ->
            let
                left : Float
                left =
                    case previous of
                        Nothing ->
                            want

                        Just ( previousId, previousRight ) ->
                            max want (previousRight + gapBetween tree previousId id)
            in
            ( Just ( id, left + widthOf id ), Dict.insert id left acc )
        )
        ( Nothing, xs )
        wanted
        |> Tuple.second


gapBetween : Tree -> PersonId -> PersonId -> Float
gapBetween tree a b =
    if arePartners tree a b then
        partnerGap

    else if List.any (\family -> List.member a family.children && List.member b family.children) tree.families then
        siblingGap

    else
        otherGap


arePartners : Tree -> PersonId -> PersonId -> Bool
arePartners tree a b =
    List.any (\family -> List.member b family.partners) (Tree.familiesOf a tree)


current : Dict PersonId Float -> PersonId -> Float
current xs id =
    Dict.get id xs |> Maybe.withDefault 0


{-| Centres each group of siblings under their parents, working down.
A partner who married in stays beside their partner.
-}
topDown : Tree -> (PersonId -> Float) -> (List ( PersonId, Float ) -> Dict PersonId Float -> Dict PersonId Float) -> List (List PersonId) -> Dict PersonId Float -> Dict PersonId Float
topDown tree widthOf pack rows start =
    List.foldl
        (\row xs ->
            let
                wanted : Int -> PersonId -> ( PersonId, Float )
                wanted index id =
                    let
                        previous : Maybe PersonId
                        previous =
                            List.head (List.drop (index - 1) row)
                    in
                    if index > 0 && Maybe.map (arePartners tree id) previous == Just True then
                        ( id, -1.0e9 )

                    else
                        case
                            tree.families
                                |> List.filter (\family -> List.member id family.children)
                                |> List.filterMap (\family -> anchorX widthOf xs family |> Maybe.map (Tuple.pair family))
                                |> List.head
                        of
                            Just ( family, centre ) ->
                                let
                                    siblings : List PersonId
                                    siblings =
                                        List.filter (\s -> List.member s family.children) row

                                    before : List PersonId
                                    before =
                                        takeWhile ((/=) id) siblings
                                in
                                ( id, centre - spanOf widthOf siblingGap siblings / 2 + offsetWithin widthOf siblingGap before )

                            Nothing ->
                                ( id, current xs id )
            in
            pack (List.indexedMap wanted row) xs
        )
        start
        rows


{-| Centres each set of partners over their children, working up.
-}
bottomUp : Tree -> (PersonId -> Float) -> (List ( PersonId, Float ) -> Dict PersonId Float -> Dict PersonId Float) -> List (List PersonId) -> Dict PersonId Float -> Dict PersonId Float
bottomUp tree widthOf pack rows start =
    List.foldr
        (\row xs ->
            let
                wanted : PersonId -> ( PersonId, Float )
                wanted id =
                    case
                        Tree.familiesOf id tree
                            |> List.filterMap (\family -> childrenCentre widthOf xs family |> Maybe.map (Tuple.pair family))
                            |> List.head
                    of
                        Just ( family, centre ) ->
                            let
                                partners : List PersonId
                                partners =
                                    List.filter (\p -> List.member p family.partners) row

                                before : List PersonId
                                before =
                                    takeWhile ((/=) id) partners
                            in
                            ( id, centre - spanOf widthOf partnerGap partners / 2 + offsetWithin widthOf partnerGap before )

                        Nothing ->
                            ( id, current xs id )
            in
            pack (List.map wanted row) xs
        )
        start
        rows


{-| How far into a group someone starts, given who comes before them.
-}
offsetWithin : (PersonId -> Float) -> Float -> List PersonId -> Float
offsetWithin widthOf gap before =
    if List.isEmpty before then
        0

    else
        spanOf widthOf gap before + gap


spanOf : (PersonId -> Float) -> Float -> List PersonId -> Float
spanOf widthOf gap ids =
    List.sum (List.map widthOf ids) + gap * toFloat (max 0 (List.length ids - 1))


takeWhile : (a -> Bool) -> List a -> List a
takeWhile keep items =
    takeWhileHelp keep items []


takeWhileHelp : (a -> Bool) -> List a -> List a -> List a
takeWhileHelp keep items acc =
    case items of
        first :: rest ->
            if keep first then
                takeWhileHelp keep rest (first :: acc)

            else
                List.reverse acc

        [] ->
            List.reverse acc


{-| Where a family's line of descent starts across: between two partners,
or under a single one.
-}
anchorX : (PersonId -> Float) -> Dict PersonId Float -> Family -> Maybe Float
anchorX widthOf xs family =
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
                    Just ( (first.x + first.width + second.x) / 2, first.y + marriageDrop )

        marriage : List Connector
        marriage =
            case partners of
                first :: second :: _ ->
                    [ { people = family.partners
                      , segments = [ across (first.y + marriageDrop) (first.x + first.width) second.x ]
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
                                                    child.y - busRise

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
