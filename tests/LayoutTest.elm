module LayoutTest exposing (suite)

import Chart.Card
import Date
import Dict exposing (Dict)
import Expect
import Fuzz exposing (Fuzzer)
import Fuzzers
import Layout exposing (Layout)
import Layout.Generations as Generations
import Layout.Lines as Lines exposing (Box, Segment, SiblingBar)
import Sample
import Set
import Test exposing (Test)
import Tree exposing (Person, PersonId, Tree)


suite : Test
suite =
    Test.describe "Layout"
        [ Test.test "generations count down from the oldest, with partners side by side" <|
            \() ->
                Generations.generations Sample.tree
                    |> (\gens -> List.map (\id -> Dict.get id gens) [ "thomas", "maria", "ingrid", "raymond", "david", "lily" ])
                    |> Expect.equal [ Just 0, Just 0, Just 1, Just 2, Just 3, Just 4 ]
        , Test.test "nobody overlaps anybody" <|
            \() ->
                overlappingBoxes (sampleBoxes ())
                    |> Expect.equal []
        , Test.test "partners share a row and children sit below their parents" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    top : String -> Float
                    top id =
                        Dict.get id boxes |> Maybe.map .y |> Maybe.withDefault -1
                in
                Sample.tree.families
                    |> List.concatMap
                        (\family ->
                            List.map (\p -> ( "partners", Just (top p) == List.maximum (List.map top family.partners) )) family.partners
                                ++ List.concatMap (\c -> List.map (\p -> ( "child below parent", top c > top p )) family.partners) family.children
                        )
                    |> List.filter (not << Tuple.second)
                    |> Expect.equal []
        , Test.test "partners sit next to each other, their cards joined" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    gap : String -> String -> Maybe Float
                    gap a b =
                        Maybe.map2 (\left right -> right.x - (left.x + left.width)) (Dict.get a boxes) (Dict.get b boxes)
                in
                List.map (\( a, b ) -> gap a b) [ ( "thomas", "ellen" ), ( "albert", "ingrid" ), ( "margaret", "raymond" ), ( "grace", "david" ) ]
                    |> Expect.equal (List.repeat 4 (Just 0))
        , Test.test "everyone in the tree gets a place, inside the chart" <|
            \() ->
                layoutOf Sample.tree
                    |> Expect.all
                        [ outsideChart >> Expect.equal []
                        , .boxes >> Dict.keys >> Expect.equal (Dict.keys Sample.tree.people)
                        ]
        , Test.test "people born later sit lower, even in lines that are not joined" <|
            \() ->
                let
                    tree : Tree
                    tree =
                        { name = "Two lines"
                        , about = Tree.unknownAbout
                        , people = Dict.fromList (List.map (\( id, born ) -> ( id, bornIn born id )) [ ( "old", 1700 ), ( "oldChild", 1730 ), ( "new", 1900 ), ( "newChild", 1930 ) ])
                        , families =
                            [ Sample.familyWithUnknownMarriage "f1" [ "old" ] [ "oldChild" ]
                            , Sample.familyWithUnknownMarriage "f2" [ "new" ] [ "newChild" ]
                            ]
                        }
                in
                Generations.generations tree
                    |> (\gens -> Maybe.map2 (<) (Dict.get "oldChild" gens) (Dict.get "new" gens))
                    |> Expect.equal (Just True)
        , Test.test "a family not joined to the rest sits below it" <|
            \() ->
                let
                    tree : Tree
                    tree =
                        { name = "Hartleys and a stranger"
                        , about = Tree.unknownAbout
                        , people = Dict.insert "stranger" (bornIn 1900 "stranger") Sample.tree.people
                        , families = Sample.tree.families
                        }

                    result : Layout
                    result =
                        layoutOf tree
                in
                Maybe.map2 (\stranger lowestHartley -> stranger.y > lowestHartley)
                    (Dict.get "stranger" result.boxes)
                    (Dict.remove "stranger" result.boxes |> Dict.values |> List.map (\b -> b.y + b.height) |> List.maximum)
                    |> Expect.equal (Just True)
        , Test.test "siblings sit together, with only their partners between them" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    between : String -> String -> List String
                    between a b =
                        Maybe.map2
                            (\boxA boxB ->
                                boxes
                                    |> Dict.filter (\_ box -> box.y == boxA.y && box.x > min boxA.x boxB.x && box.x < max boxA.x boxB.x)
                                    |> Dict.keys
                            )
                            (Dict.get a boxes)
                            (Dict.get b boxes)
                            |> Maybe.withDefault []
                in
                [ between "william" "albert", between "samuel" "grace" ]
                    |> Expect.equal [ [ "rose" ], [] ]
        , Test.test "an only child sits centred under their parents" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        sampleBoxes ()

                    centre : String -> Float
                    centre id =
                        Dict.get id boxes |> Maybe.map (\b -> b.x + b.width / 2) |> Maybe.withDefault 0

                    rightOf : String -> Float
                    rightOf id =
                        Dict.get id boxes |> Maybe.map (\b -> b.x + b.width) |> Maybe.withDefault 0

                    leftOf : String -> Float
                    leftOf id =
                        Dict.get id boxes |> Maybe.map .x |> Maybe.withDefault 0
                in
                centre "lily"
                    |> Expect.within (Expect.Absolute 1) ((rightOf "grace" + leftOf "david") / 2)
        , Test.test "a child born generations after their siblings still sits under their parents" <|
            \() ->
                let
                    boxes : Dict String Box
                    boxes =
                        Layout.layout (\_ -> { width = 100, height = 50 }) intermarriedVillage |> .boxes

                    centre : String -> Float
                    centre id =
                        Dict.get id boxes |> Maybe.map (\box -> box.x + box.width / 2) |> Maybe.withDefault 0

                    nearestCouple : String -> Maybe String
                    nearestCouple late =
                        villageHouses
                            |> List.sortBy (\house -> abs ((centre (house ++ "Father") + centre (house ++ "Mother")) / 2 - centre late))
                            |> List.head
                in
                villageHouses
                    |> List.filter (\house -> nearestCouple (house ++ "Late") /= Just house)
                    |> Expect.equal []
        , Test.test "families whose sibling bars would overlap draw them at different heights" <|
            \() ->
                Layout.layout (\_ -> { width = 100, height = 50 }) intermarriedVillage
                    |> overlappingBars
                    |> Expect.equal []
        , Test.test "a parent with several families gives each its own bar height" <|
            \() ->
                layoutOf parentOfThreeFamilies
                    |> overlappingBars
                    |> Expect.equal []
        , Test.test "someone who remarried stands between their partners, with each half sibling below their own parents" <|
            \() ->
                inRowOrder (Layout.layout (\_ -> { width = 100, height = 50 }) (marriedTo [ "ann", "beth" ]))
                    |> Expect.equal [ [ "ann", "henry", "beth" ], [ "annsChild", "bethsChild" ] ]
        , Test.test "a third partner stands apart, joined by a line below the cards that their children hang from" <|
            \() ->
                let
                    result : Layout
                    result =
                        Layout.layout (\_ -> { width = 100, height = 50 }) (marriedTo [ "ann", "beth", "cath" ])

                    lineEnds : List ( Float, Float )
                    lineEnds =
                        result.connectors
                            |> List.filter (\connector -> List.length connector.people == 2)
                            |> List.concatMap .segments
                            |> List.filter .horizontal
                            |> List.map (\segment -> ( segment.x, segment.x + segment.length ))

                    left : String -> Float
                    left id =
                        Dict.get id result.boxes |> Maybe.map .x |> Maybe.withDefault 0
                in
                Expect.all
                    [ inRowOrder >> List.head >> Expect.equal (Just [ "ann", "henry", "beth", "cath" ])
                    , \_ -> lineEnds |> Expect.equal [ ( left "henry" + 50, left "cath" + 50 ) ]
                    , \_ -> Dict.get "cath" result.boxes |> Maybe.map (\cath -> cath.x - left "beth" - 100) |> Expect.equal (Just 40)
                    ]
                    result
        , Test.test "a third partner's marriage line runs straight on into the line to their children" <|
            \() ->
                (Layout.layout (\_ -> { width = 100, height = 50 }) (marriedTo [ "ann", "beth", "cath" ])).connectors
                    |> List.filter (\connector -> List.member "cath" connector.family)
                    |> List.concatMap .segments
                    |> List.filter .horizontal
                    |> List.map .y
                    |> (\heights -> ( List.length heights, Set.size (Set.fromList heights) ))
                    |> Expect.equal ( 2, 1 )
        , Test.test "a third partner's marriage line runs above the lines to the other half siblings" <|
            \() ->
                let
                    barHeight : String -> Maybe Float
                    barHeight partner =
                        (Layout.layout (\_ -> { width = 100, height = 50 }) (marriedTo [ "ann", "beth", "cath" ])).connectors
                            |> List.filter (\connector -> List.member (childOf partner) connector.people)
                            |> List.concatMap .segments
                            |> List.filter .horizontal
                            |> List.head
                            |> Maybe.map .y
                in
                Maybe.map2 (<) (barHeight "cath") (barHeight "beth")
                    |> Expect.equal (Just True)
        , Test.test "a line to a third partner leaves room for children of someone alone" <|
            \() ->
                let
                    henrys : Tree
                    henrys =
                        marriedTo [ "ann", "beth", "cath" ]

                    result : Layout
                    result =
                        Layout.layout (\_ -> { width = 100, height = 50 })
                            { henrys
                                | people = Dict.insert "alone" (birthUnknown "alone") henrys.people
                                , families = Sample.familyWithUnknownMarriage "alone" [ "henry" ] [ "alone" ] :: henrys.families
                            }

                    leavesHenryAt : List PersonId -> List Float
                    leavesHenryAt family =
                        List.map2 (\stem henry -> stem.x - henry.x)
                            (result.connectors |> List.filter (\connector -> connector.family == family) |> List.concatMap (.segments >> List.take 1) |> List.take 1)
                            (Dict.get "henry" result.boxes |> Maybe.map List.singleton |> Maybe.withDefault [])
                in
                [ leavesHenryAt [ "henry" ], leavesHenryAt [ "henry", "cath" ] ]
                    |> Expect.equal [ [ 50 ], [ 75 ] ]
        , Test.test "joined partners are as tall as the taller of them" <|
            \() ->
                Layout.layout
                    (\p ->
                        { width = 100
                        , height =
                            if p.id == "ann" then
                                90

                            else
                                50
                        }
                    )
                    (marriedTo [ "ann", "beth" ])
                    |> .boxes
                    |> (\boxes -> List.map (\id -> Dict.get id boxes |> Maybe.map .height) [ "ann", "henry", "beth", "annsChild" ])
                    |> Expect.equal [ Just 90, Just 90, Just 90, Just 50 ]
        , Test.test "the sample's sibling bars never overlap" <|
            \() ->
                layoutOf Sample.tree
                    |> overlappingBars
                    |> Expect.equal []
        , Test.test "parents that list each other as children still finish" <|
            \() ->
                Generations.generations loop
                    |> Dict.size
                    |> Expect.equal 2
        , Test.test "an empty tree lays out to nothing" <|
            \() ->
                Layout.layout (\_ -> { width = 100, height = 50 }) { name = "", about = Tree.unknownAbout, people = Dict.empty, families = [] }
                    |> .boxes
                    |> Expect.equal Dict.empty
        , Test.describe "in any tree"
            [ Test.fuzz Fuzzers.tree "there is a band for each generation of the largest family" <|
                \tree ->
                    List.length (layoutOf tree).bands |> Expect.equal (Layout.generationCount tree)
            , Test.fuzz Fuzzers.tree "everyone gets a place, inside the chart" <|
                \tree ->
                    layoutOf tree
                        |> Expect.all
                            [ outsideChart >> Expect.equal []
                            , .boxes >> Dict.keys >> Expect.equal (Dict.keys tree.people)
                            ]
            , Test.fuzz Fuzzers.tree "nobody overlaps anybody" <|
                \tree ->
                    overlappingBoxes (layoutOf tree).boxes
                        |> Expect.equal []
            , Test.fuzz Fuzzers.treeWithOneMarriageEach "children sit below their parents" <|
                \tree ->
                    let
                        boxes : Dict String Box
                        boxes =
                            (layoutOf tree).boxes

                        top : String -> Float
                        top id =
                            Dict.get id boxes |> Maybe.map .y |> Maybe.withDefault -1
                    in
                    parentChildPairs tree
                        |> List.filter (\( parent, child ) -> top child <= top parent)
                        |> Expect.equal []
            , Test.fuzz Fuzzers.tree "sibling bars never overlap" <|
                \tree ->
                    layoutOf tree
                        |> overlappingBars
                        |> Expect.equal []
            , Test.fuzz Fuzzers.tree "sibling bars never cross a card" <|
                \tree ->
                    let
                        result : Layout
                        result =
                            layoutOf tree

                        crosses : Segment -> Box -> Bool
                        crosses bar box =
                            box.y < bar.y && bar.y < box.y + box.height && box.x < bar.x + bar.length && bar.x < box.x + box.width
                    in
                    siblingBarSegments result
                        |> List.filter (\( _, bar ) -> List.any (crosses bar) (Dict.values result.boxes))
                        |> Expect.equal []
            ]
        , Test.describe "stacking any sibling bars"
            [ Test.fuzz siblingBarsAndClearance "gives every bar a track" <|
                \( bars, clearance ) ->
                    stacked clearance bars
                        |> List.length
                        |> Expect.equal (List.length bars)
            , Test.fuzz siblingBarsAndClearance "keeps the clearance between bars on one track" <|
                \( bars, clearance ) ->
                    let
                        stack : List ( SiblingBar, Int )
                        stack =
                            stacked clearance bars
                    in
                    stack
                        |> List.concatMap (\( a, track ) -> List.filter (\( b, other ) -> a.family < b.family && track == other && tooClose clearance a b) stack)
                        |> Expect.equal []
            , Test.fuzz siblingBarsAndClearance "raises a bar only past one it would come too close to" <|
                \( bars, clearance ) ->
                    let
                        stack : List ( SiblingBar, Int )
                        stack =
                            stacked clearance bars
                    in
                    stack
                        |> List.filter (\( a, track ) -> track > 0 && not (List.any (\( b, other ) -> other == track - 1 && tooClose clearance a b) stack))
                        |> Expect.equal []
            ]
        ]


sampleBoxes : () -> Dict String Box
sampleBoxes () =
    (layoutOf Sample.tree).boxes


layoutOf : Tree -> Layout
layoutOf tree =
    Layout.layout (Chart.Card.sizeOf tree) tree


outsideChart : Layout -> List PersonId
outsideChart result =
    Dict.filter (\_ b -> b.x < 0 || b.y < 0 || b.x + b.width > result.width || b.y + b.height > result.height) result.boxes
        |> Dict.keys


siblingBarsAndClearance : Fuzzer ( List SiblingBar, Float )
siblingBarsAndClearance =
    Fuzz.pair
        (Fuzz.list (Fuzz.triple (Fuzz.intRange 0 2) (Fuzz.floatRange 0 500) (Fuzz.floatRange 0 200))
            |> Fuzz.map (List.indexedMap (\index ( row, left, width ) -> SiblingBar (String.fromInt index) row left (left + width)))
        )
        (Fuzz.floatRange 1 40)


stacked : Float -> List SiblingBar -> List ( SiblingBar, Int )
stacked clearance bars =
    let
        tracks : Dict ( String, Int ) Int
        tracks =
            Lines.lowestTracksKeepingClearance clearance bars
    in
    List.filterMap (\bar -> Dict.get ( bar.family, bar.row ) tracks |> Maybe.map (Tuple.pair bar)) bars


tooClose : Float -> SiblingBar -> SiblingBar -> Bool
tooClose clearance a b =
    a.row == b.row && a.left < b.right + clearance && b.left < a.right + clearance


parentChildPairs : Tree -> List ( PersonId, PersonId )
parentChildPairs tree =
    List.concatMap (\family -> List.concatMap (\child -> List.map (\parent -> ( parent, child )) family.partners) family.children) tree.families


siblingBarSegments : Layout -> List ( List PersonId, Segment )
siblingBarSegments result =
    List.concatMap
        (\connector ->
            case connector.segments of
                [ _, bar, _ ] ->
                    [ ( connector.family, bar ) ]

                _ ->
                    []
        )
        result.connectors


{-| Pairs of families whose sibling bars share a height and some width.
-}
overlappingBars : Layout -> List ( List PersonId, List PersonId )
overlappingBars result =
    let
        overlap : ( List PersonId, Segment ) -> ( List PersonId, Segment ) -> Bool
        overlap ( familyA, a ) ( familyB, b ) =
            familyA < familyB && a.y == b.y && a.x <= b.x + b.length && b.x <= a.x + a.length

        bars : List ( List PersonId, Segment )
        bars =
            siblingBarSegments result
    in
    List.concatMap (\a -> List.filter (overlap a) bars |> List.map (\b -> ( Tuple.first a, Tuple.first b ))) bars


overlappingBoxes : Dict PersonId Box -> List ( PersonId, PersonId )
overlappingBoxes boxes =
    let
        overlap : ( PersonId, Box ) -> ( PersonId, Box ) -> Bool
        overlap ( idA, a ) ( idB, b ) =
            idA < idB && a.x < b.x + b.width && b.x < a.x + a.width && a.y < b.y + b.height && b.y < a.y + a.height
    in
    Dict.toList boxes
        |> (\all -> List.concatMap (\a -> List.filter (overlap a) all |> List.map (\b -> ( Tuple.first a, Tuple.first b ))) all)


bornIn : Int -> String -> Person
bornIn year id =
    let
        person : Person
        person =
            birthUnknown id
    in
    { person | born = Just (Date.fromYear year) }


birthUnknown : String -> Person
birthUnknown id =
    let
        unnamed : Person
        unnamed =
            Tree.unnamed id
    in
    { unnamed | given = id, surname = "Line", birthSurname = "Line" }


loop : Tree
loop =
    { name = "Loop"
    , about = Tree.unknownAbout
    , people = Dict.fromList [ ( "a", birthUnknown "a" ), ( "b", birthUnknown "b" ) ]
    , families =
        [ Sample.familyWithUnknownMarriage "f3" [ "a" ] [ "b" ]
        , Sample.familyWithUnknownMarriage "f4" [ "b" ] [ "a" ]
        ]
    }


{-| Henry's partners, each with one child of his.
-}
marriedTo : List String -> Tree
marriedTo partners =
    { name = "Henry's family"
    , about = Tree.unknownAbout
    , people =
        ("henry" :: partners ++ List.map childOf partners)
            |> List.map (\id -> ( id, birthUnknown id ))
            |> Dict.fromList
    , families = List.map (\partner -> Sample.familyWithUnknownMarriage partner [ "henry", partner ] [ childOf partner ]) partners
    }


childOf : String -> String
childOf parent =
    parent ++ "sChild"


inRowOrder : Layout -> List (List PersonId)
inRowOrder result =
    let
        rowTops : List Float
        rowTops =
            Dict.values result.boxes |> List.map .y |> List.sort |> List.foldr addUnlessFirst []

        addUnlessFirst : Float -> List Float -> List Float
        addUnlessFirst top tops =
            if List.head tops == Just top then
                tops

            else
                top :: tops
    in
    List.map
        (\top ->
            Dict.toList result.boxes
                |> List.filter (\( _, box ) -> box.y == top)
                |> List.sortBy (Tuple.second >> .x)
                |> List.map Tuple.first
        )
        rowTops


villageHouses : List String
villageHouses =
    [ "a", "b", "c", "d", "e", "f" ]


{-| Houses whose eldest children marry into the next house and have a
child, and whose youngest child is born so late that they share that
grandchild's row, two rows below their parents.
-}
intermarriedVillage : Tree
intermarriedVillage =
    let
        house : Int -> String -> List ( String, Int )
        house index name =
            [ ( name ++ "Father", 1800 + index ), ( name ++ "Mother", 1800 + index ), ( name ++ "Eldest", 1830 + index ), ( name ++ "Late", 1875 ) ]

        pairs : List ( String, String )
        pairs =
            List.map2 Tuple.pair villageHouses (List.drop 1 villageHouses)
    in
    { name = "Village"
    , about = Tree.unknownAbout
    , people =
        (List.concat (List.indexedMap house villageHouses)
            ++ List.map (\( left, right ) -> ( left ++ right ++ "Child", 1862 )) pairs
        )
            |> List.map (\( id, born ) -> ( id, bornIn born id ))
            |> Dict.fromList
    , families =
        List.map (\name -> Sample.familyWithUnknownMarriage name [ name ++ "Father", name ++ "Mother" ] [ name ++ "Eldest", name ++ "Late" ]) villageHouses
            ++ List.map (\( left, right ) -> Sample.familyWithUnknownMarriage (left ++ right) [ left ++ "Eldest", right ++ "Eldest" ] [ left ++ right ++ "Child" ]) pairs
    }


parentOfThreeFamilies : Tree
parentOfThreeFamilies =
    { name = "Three families"
    , about = Tree.unknownAbout
    , people =
        Dict.fromList (( "partner", bornIn 1500 "partner" ) :: List.map (\id -> ( id, birthUnknown id )) [ "parent", "a1", "a2", "b1", "c1" ])
    , families =
        [ Sample.familyWithUnknownMarriage "alone" [ "parent" ] [ "a1", "a2" ]
        , Sample.familyWithUnknownMarriage "together" [ "parent", "partner" ] [ "c1" ]
        , Sample.familyWithUnknownMarriage "aloneAgain" [ "parent" ] [ "b1" ]
        ]
    }
