module Layout.Rows exposing (average, orderByBarycentre, remarriedBetweenTheirPartners, rowsOf, visitOrder)

{-| Who stands in which row, and in what order.
-}

import Dict exposing (Dict)
import Layout.Generations as Generations
import Layout.Relatives as Relatives exposing (Relatives)
import Set exposing (Set)
import Tree exposing (Family, PersonId, Tree)


rowsOf : Dict PersonId Int -> List PersonId -> List (List PersonId)
rowsOf gens order =
    let
        deepest : Int
        deepest =
            Dict.values gens |> List.maximum |> Maybe.withDefault 0
    in
    List.range 0 deepest
        |> List.map (\generation -> List.filter (\id -> Generations.generationOf gens id == generation) order)
        |> List.filter (not << List.isEmpty)


visitOrder : Tree -> Dict PersonId Int -> List PersonId
visitOrder tree gens =
    let
        roots : List PersonId
        roots =
            Dict.values tree.people
                |> List.sortBy (\p -> ( Generations.generationOf gens p.id, Maybe.withDefault 9999 (Tree.birthYear p), p.id ))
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


{-| Partners next to each other are drawn joined, so this walks from someone
with few partners along the marriages: first wife, husband, second wife. Only
someone's third partner and on ends up apart from them.
-}
remarriedBetweenTheirPartners : Relatives -> List PersonId -> List PersonId
remarriedBetweenTheirPartners links group =
    let
        partnersOf : PersonId -> List PersonId
        partnersOf id =
            List.filter (\other -> other /= id && Relatives.arePartners links id other) group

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


{-| Barycentre ordering: each partner group moves to the average place of
its parents (sweeping down) or children (sweeping up).
-}
orderByBarycentre : Tree -> Relatives -> List (List PersonId) -> List (List PersonId)
orderByBarycentre tree links rows =
    let
        parents : Dict PersonId (List PersonId)
        parents =
            Relatives.indexBy .children .partners tree

        children : Dict PersonId (List PersonId)
        children =
            Relatives.indexBy .partners .children tree

        sweep : Dict PersonId (List PersonId) -> List PersonId -> ( List (List PersonId), Dict PersonId Float ) -> ( List (List PersonId), Dict PersonId Float )
        sweep neighbours row ( done, placed ) =
            let
                groups : List (List PersonId)
                groups =
                    Relatives.partnerGroups links row

                count : Float
                count =
                    toFloat (List.length groups)

                key : Int -> List PersonId -> Float
                key index group =
                    group
                        |> List.concatMap (Relatives.lookup neighbours)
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


average : List Float -> Maybe Float
average values =
    if List.isEmpty values then
        Nothing

    else
        Just (List.sum values / toFloat (List.length values))
