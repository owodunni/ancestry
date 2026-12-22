module Layout.Lines exposing (Bars, Box, Connector, PlacedPartner, Segment, SiblingBar, barsClearOfEachOther, connectorsFor, lineStartX, lineToChildrenStart, lowestTracksKeepingClearance, roomForBarsAbove)

{-| The lines for marriages and descent, each kept clear of the others.
-}

import Dict exposing (Dict)
import Set exposing (Set)
import Tree exposing (Family, FamilyId, PersonId)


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


type alias Box =
    { x : Float
    , y : Float
    , width : Float
    , height : Float
    }


{-| A partner's card, as far as the lines from it need to know.
-}
type alias PlacedPartner =
    { x : Float
    , width : Float
    , isParentAlone : Bool
    }


lineStartX : List PlacedPartner -> Maybe Float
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


joined : PlacedPartner -> PlacedPartner -> Bool
joined left right =
    left.x + left.width == right.x


centreOf : PlacedPartner -> Float
centreOf partner =
    partner.x + partner.width / 2


{-| In line with the line to their own parents, unless children of theirs
alone hang there.
-}
marriageLineLeavesAt : PlacedPartner -> Float
marriageLineLeavesAt partner =
    if partner.isParentAlone then
        partner.x + partner.width * 3 / 4

    else
        centreOf partner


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


type alias SiblingBar =
    { family : FamilyId
    , row : Int
    , left : Float
    , right : Float
    }


{-| The bar above a family's children in the row below their parents also
carries the marriage line, so that the two run on as one.
-}
siblingBars : (PersonId -> Float) -> (Family -> List PlacedPartner) -> Dict PersonId Float -> Dict PersonId Int -> Family -> List SiblingBar
siblingBars widthOf partnersOf xs rowOf family =
    let
        partners : List PlacedPartner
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
marriageBarWithNoChildrenBelow : (Family -> List PlacedPartner) -> Dict PersonId Int -> Family -> Maybe SiblingBar
marriageBarWithNoChildrenBelow partnersOf rowOf family =
    lowestRow rowOf family.partners
        |> Maybe.andThen
            (\row ->
                if List.any (\child -> Dict.get child rowOf == Just (row + 1)) family.children then
                    Nothing

                else
                    marriageLineEnds (partnersOf family)
                        |> Maybe.map (\( left, right ) -> SiblingBar family.id row left right)
            )


marriageLineEnds : List PlacedPartner -> Maybe ( Float, Float )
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


type alias Bars =
    { rowOf : Dict PersonId Int
    , siblings : Dict ( FamilyId, Int ) Track
    , marriages : Dict ( FamilyId, Int ) Track
    }


barsClearOfEachOther : { widthOf : PersonId -> Float, partnersOf : Family -> List PlacedPartner, xs : Dict PersonId Float, rowOf : Dict PersonId Int } -> List Family -> Bars
barsClearOfEachOther { widthOf, partnersOf, xs, rowOf } families =
    let
        ( withMarriageLine, withoutMarriageLine ) =
            List.partition (partnersOf >> marriageLineEnds >> (/=) Nothing) families

        barsOf : List Family -> List SiblingBar
        barsOf =
            List.concatMap (siblingBars widthOf partnersOf xs rowOf)
    in
    { rowOf = rowOf
    , siblings = aboveOverlapping barClearance (barsOf withMarriageLine) (barsOf withoutMarriageLine)
    , marriages =
        families
            |> List.filterMap (marriageBarWithNoChildrenBelow partnersOf rowOf)
            |> lowestTracksKeepingClearance barClearance
    }


roomForBarsAbove : Int -> Bars -> Float
roomForBarsAbove row { siblings, marriages } =
    let
        highestRaise : Int -> Dict ( FamilyId, Int ) Track -> Float
        highestRaise ofRow =
            Dict.filter (\( _, barRow ) _ -> barRow == ofRow) >> Dict.values >> List.maximum >> Maybe.withDefault 0 >> raisedBy
    in
    highestRaise row siblings + highestRaise (row - 1) marriages


siblingRaise : Bars -> Family -> PersonId -> Float
siblingRaise { rowOf, siblings } family child =
    Dict.get child rowOf
        |> Maybe.andThen (\row -> Dict.get ( family.id, row ) siblings)
        |> Maybe.withDefault 0
        |> raisedBy


marriageLineY : (Int -> { bottom : Float, topOfNext : Float }) -> Bars -> Family -> Float
marriageLineY edgesAroundGapBelow { rowOf, siblings, marriages } family =
    case lowestRow rowOf family.partners of
        Just row ->
            let
                { bottom, topOfNext } =
                    edgesAroundGapBelow row
            in
            case Dict.get ( family.id, row + 1 ) siblings of
                Just track ->
                    topOfNext - childLineAboveCard - raisedBy track

                Nothing ->
                    bottom + marriageLineBelowRow + raisedBy (Dict.get ( family.id, row ) marriages |> Maybe.withDefault 0)

        Nothing ->
            0


{-| Where the line to a family's children leaves the cards of its partners:
below the edge where the two are joined, or below the later of two apart.
-}
lineToChildrenStart : { a | boxes : Dict PersonId Box, parentsAlone : Set PersonId } -> Family -> Maybe ( Float, Float )
lineToChildrenStart placed family =
    let
        partners : List ( PlacedPartner, Box )
        partners =
            partnerBoxes placed family
    in
    Maybe.map2 Tuple.pair
        (partners |> List.map Tuple.first |> lineStartX)
        (partners |> List.take 2 |> List.reverse |> List.head |> Maybe.map (\( _, box ) -> box.y + box.height))


partnerBoxes : { a | boxes : Dict PersonId Box, parentsAlone : Set PersonId } -> Family -> List ( PlacedPartner, Box )
partnerBoxes { boxes, parentsAlone } family =
    family.partners
        |> List.filterMap (\p -> Dict.get p boxes |> Maybe.map (\box -> ( { x = box.x, width = box.width, isParentAlone = Set.member p parentsAlone }, box )))
        |> List.sortBy (Tuple.second >> .x)


connectorsFor : { boxes : Dict PersonId Box, parentsAlone : Set PersonId } -> (Int -> { bottom : Float, topOfNext : Float }) -> Bars -> Family -> List Connector
connectorsFor placed edgesAroundGapBelow bars family =
    let
        start : Maybe ( Float, Float )
        start =
            lineToChildrenStart placed family

        marriage : List Connector
        marriage =
            case ( partnerBoxes placed family, start ) of
                ( ( first, firstBox ) :: ( second, _ ) :: _, Just ( x, y ) ) ->
                    if joined first second then
                        []

                    else
                        let
                            marriageY : Float
                            marriageY =
                                marriageLineY edgesAroundGapBelow bars family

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
                                                    child.y - childLineAboveCard - siblingRaise bars family c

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
