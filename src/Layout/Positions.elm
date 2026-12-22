module Layout.Positions exposing (PartnersByX, startingAt, xPositions)

{-| How far across each person stands.
-}

import Dict exposing (Dict)
import Layout.Lines as Lines exposing (PlacedPartner)
import Layout.Relatives as Relatives exposing (Relatives)
import Layout.Rows as Rows
import Tree exposing (Family, PersonId, Tree)


{-| A family's partners from left to right, wherever everyone has been placed.
-}
type alias PartnersByX =
    Dict PersonId Float -> Family -> List PlacedPartner


xPositions : Tree -> Relatives -> (PersonId -> Float) -> PartnersByX -> List (List PersonId) -> Dict PersonId Float
xPositions tree links widthOf partnersAt rows =
    let
        childOf : Dict PersonId (List Family)
        childOf =
            Relatives.indexBy .children List.singleton tree

        partnerIn : Dict PersonId (List Family)
        partnerIn =
            Relatives.indexBy .partners List.singleton tree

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
                                Relatives.lookup childOf m
                                    |> List.filterMap (partnersAt xs >> Lines.lineStartX)
                                    |> List.map (\anchor -> anchor - offset - widthOf m / 2)
                            )

                fromChildren : List Float
                fromChildren =
                    members
                        |> List.concatMap (\( m, _ ) -> Relatives.lookup partnerIn m)
                        |> List.filterMap
                            (\family ->
                                Maybe.map2 (-)
                                    (childrenCentre widthOf xs family)
                                    (partnersAt (Dict.fromList members) family |> Lines.lineStartX)
                            )

                all : List Float
                all =
                    fromParents ++ fromChildren
            in
            Rows.average all |> Maybe.map (\mean -> ( mean, toFloat (List.length all) ))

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
placeRow : Relatives -> (PersonId -> Float) -> (List ( PersonId, Float ) -> Maybe ( Float, Float )) -> List PersonId -> Dict PersonId Float -> Dict PersonId Float
placeRow links widthOf wanted row xs =
    let
        groups : List (List ( PersonId, Float ))
        groups =
            Relatives.partnerGroups links row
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


gapBetween : Relatives -> PersonId -> PersonId -> Float
gapBetween links a b =
    if Relatives.arePartners links a b then
        0

    else if List.any (Relatives.arePartners links b) (Relatives.lookup links.partners a) then
        gapBetweenPartnersNotJoined

    else if Relatives.related links.siblings a b then
        siblingGap

    else
        otherGap


gapBetweenPartnersNotJoined : Float
gapBetweenPartnersNotJoined =
    40


siblingGap : Float
siblingGap =
    24


otherGap : Float
otherGap =
    96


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


startingAt : Float -> Dict PersonId Float -> Dict PersonId Float
startingAt left xs =
    let
        leftmost : Float
        leftmost =
            Dict.values xs |> List.minimum |> Maybe.withDefault 0
    in
    Dict.map (\_ x -> x - leftmost + left) xs
