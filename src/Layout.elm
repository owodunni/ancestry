module Layout exposing (GenerationBand, Layout, Size, generationCount, layout, margin, median, rowGap, sizeAround)

{-| Places everyone in rows by generation: partners joined side by side, children
centred under their parents, and lines for marriages and descent.
-}

import Dict exposing (Dict)
import Layout.Generations as Generations
import Layout.Lines as Lines exposing (Box, Connector)
import Layout.Positions as Positions exposing (PartnersByX)
import Layout.Relatives as Relatives exposing (Relatives)
import Layout.Rows as Rows
import Set exposing (Set)
import Tree exposing (Family, Person, PersonId, Tree)


type alias Size =
    { width : Float
    , height : Float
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


rowGap : Float
rowGap =
    72


layout : (Person -> Size) -> Tree -> Layout
layout sizeOf tree =
    separateFamiliesLargestFirst tree
        |> List.map (layoutFamily sizeOf)
        |> packFamiliesOnShelves


generationCount : Tree -> Int
generationCount =
    separateFamiliesLargestFirst
        >> List.head
        >> Maybe.map (Generations.generations >> Dict.values >> Set.fromList >> Set.size)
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
    , connectors = List.map (\c -> { c | segments = List.map (\s -> { x1 = s.x1 + dx, y1 = s.y1 + dy, x2 = s.x2 + dx, y2 = s.y2 + dy }) c.segments }) part.connectors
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
            Relatives.indexBy members members tree

        reach : List PersonId -> Set PersonId -> Set PersonId
        reach stack seen =
            case stack of
                [] ->
                    seen

                id :: rest ->
                    if Set.member id seen then
                        reach rest seen

                    else
                        reach (Relatives.lookup neighbours id ++ rest) (Set.insert id seen)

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
            Generations.generations tree

        links : Relatives
        links =
            Relatives.inTree tree

        rows : List (List PersonId)
        rows =
            Rows.rowsOf gens (Rows.visitOrder tree gens)
                |> List.map (Relatives.partnerGroups links >> List.concatMap (Rows.remarriedBetweenTheirPartners links))
                |> Rows.orderByBarycentre tree links

        parentsAlone : Set PersonId
        parentsAlone =
            tree.families |> List.map .partners |> List.filter (\partners -> List.length partners == 1) |> List.concat |> Set.fromList

        partnersAt : PartnersByX
        partnersAt positions family =
            family.partners
                |> List.filterMap (\p -> Dict.get p positions |> Maybe.map (\x -> { x = x, width = widthOf p, isParentAlone = Set.member p parentsAlone }))
                |> List.sortBy .x

        xs : Dict PersonId Float
        xs =
            Positions.xPositions tree links widthOf partnersAt rows |> Positions.startingAt margin

        rowOf : Dict PersonId Int
        rowOf =
            rows
                |> List.indexedMap (\index row -> List.map (\id -> ( id, index )) row)
                |> List.concat
                |> Dict.fromList

        bars : Lines.Bars
        bars =
            Lines.barsClearOfEachOther { widthOf = widthOf, partnersOf = partnersAt xs, xs = xs, rowOf = rowOf } tree.families

        gapAbove : Int -> Float
        gapAbove row =
            rowGap + Lines.roomForBarsAbove row bars

        edgesAroundGapBelow : Int -> { bottom : Float, topOfNext : Float }
        edgesAroundGapBelow index =
            let
                bottom : Float
                bottom =
                    placedRows |> List.filter (\row -> row.index == index) |> List.map (\row -> row.top + row.height) |> List.sum
            in
            { bottom = bottom, topOfNext = bottom + gapAbove (index + 1) }

        tallestPartnerHeight : Dict PersonId Float
        tallestPartnerHeight =
            rows
                |> List.concatMap (Relatives.partnerGroups links)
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

        chartSize : Size
        chartSize =
            sizeAround (Dict.values boxes)
    in
    { boxes = boxes
    , connectors = List.concatMap (Lines.connectorsFor { boxes = boxes, parentsAlone = parentsAlone } edgesAroundGapBelow bars) tree.families
    , bands = bands
    , parentsAlone = parentsAlone
    , width = chartSize.width
    , height = chartSize.height
    }


sizeAround : List Box -> Size
sizeAround boxes =
    { width = (boxes |> List.map (\b -> b.x + b.width) |> List.maximum |> Maybe.withDefault 0) + margin
    , height = (boxes |> List.map (\b -> b.y + b.height) |> List.maximum |> Maybe.withDefault 0) + margin
    }


median : List Int -> Maybe Int
median years =
    List.head (List.drop (List.length years // 2) (List.sort years))
