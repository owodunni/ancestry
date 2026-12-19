module Knowledge exposing
    ( Fact
    , Level(..)
    , details
    , facts
    , knownCount
    , level
    )

{-| How much we know about a person, and so how prominently to draw them.

Most family trees are about ordinary people, so prominence comes from how
well documented someone is, not from titles. Anyone can also be featured
by hand.

-}

import Tree exposing (Death(..), Person, Tree)


type alias Fact =
    { label : String
    , value : String
    , known : Bool
    }


type Level
    = Featured
    | Full
    | Middle
    | Sparse


{-| Everything we look for: the details, and whether there is a photo
and a story.
-}
facts : Tree -> Person -> List Fact
facts tree p =
    details tree p
        ++ [ Fact "Photo"
                (if p.hasPhoto then
                    "Yes"

                 else
                    "None yet"
                )
                p.hasPhoto
           , Fact "Story" (Maybe.withDefault "None yet" (Maybe.map (always "Written") p.story)) (p.story /= Nothing)
           ]


{-| The written record of a life: dates, places, work, marriage and
sources. Marriage only counts for people who married; death year and place
count as known for the living.
-}
details : Tree -> Person -> List Fact
details tree p =
    let
        fromMaybe : String -> Maybe String -> Fact
        fromMaybe label value =
            case value of
                Just v ->
                    Fact label v True

                Nothing ->
                    Fact label "Unknown" False

        ( deathYear, deathPlace ) =
            case p.death of
                Living ->
                    ( Fact "Death year" "Living" True, Fact "Place of death" "Living" True )

                Died died ->
                    ( fromMaybe "Death year" (Maybe.map String.fromInt died.year)
                    , fromMaybe "Place of death" died.place
                    )

        marriage : List Fact
        marriage =
            case Tree.familiesOf p.id tree |> List.filter (\family -> List.length family.partners > 1) of
                [] ->
                    []

                families ->
                    [ families
                        |> List.filterMap .married
                        |> List.map String.fromInt
                        |> (\years ->
                                if List.length years == List.length families then
                                    Fact "Marriage year" (String.join ", " years) True

                                else
                                    Fact "Marriage year" "Unknown" False
                           )
                    ]
    in
    [ fromMaybe "Birth year" (Maybe.map String.fromInt p.born)
    , fromMaybe "Birthplace" p.birthPlace
    , deathYear
    , deathPlace
    , fromMaybe "Occupation" p.occupation
    ]
        ++ marriage
        ++ [ Fact "Sources" (String.fromInt p.sources) (p.sources >= 2) ]


knownCount : List Fact -> Int
knownCount =
    List.length << List.filter .known


{-| How prominently to draw someone, counting the feature checkbox.
-}
level : Tree -> Person -> Level
level tree p =
    if p.featured then
        Featured

    else
        documentedLevel tree p


{-| How prominently to draw someone from what we know alone: a full card
for those with a photo or story and at least 70% of facts known, a middle
card for at least half, and a small one otherwise.
-}
documentedLevel : Tree -> Person -> Level
documentedLevel tree p =
    let
        all : List Fact
        all =
            facts tree p

        known : Int
        known =
            knownCount all

        total : Int
        total =
            List.length all
    in
    if (p.hasPhoto || p.story /= Nothing) && known * 10 >= total * 7 then
        Full

    else if known * 2 >= total then
        Middle

    else
        Sparse
