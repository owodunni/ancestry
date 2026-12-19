module Knowledge exposing
    ( Fact
    , Level(..)
    , factsExceptPhotoAndStory
    , factsIncludingPhotoAndStory
    , featuredOrLevelFromFactsKnown
    , knownCount
    )

{-| How much we know about a person, and so how prominently to draw them.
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


factsIncludingPhotoAndStory : Tree -> Person -> List Fact
factsIncludingPhotoAndStory tree p =
    factsExceptPhotoAndStory tree p
        ++ [ Fact "Photo"
                (if p.photoUrl == Nothing then
                    "None yet"

                 else
                    "Yes"
                )
                (p.photoUrl /= Nothing)
           , Fact "Story" (Maybe.withDefault "None yet" (Maybe.map (always "Written") p.story)) (p.story /= Nothing)
           ]


factsExceptPhotoAndStory : Tree -> Person -> List Fact
factsExceptPhotoAndStory tree p =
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

        marriageYearIfMarried : List Fact
        marriageYearIfMarried =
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
        ++ marriageYearIfMarried
        ++ [ Fact "Sources" (String.fromInt p.sources) (p.sources >= 2) ]


knownCount : List Fact -> Int
knownCount =
    List.length << List.filter .known


featuredOrLevelFromFactsKnown : Tree -> Person -> Level
featuredOrLevelFromFactsKnown tree p =
    if p.featured then
        Featured

    else
        levelFromFactsKnown tree p


levelFromFactsKnown : Tree -> Person -> Level
levelFromFactsKnown tree p =
    let
        all : List Fact
        all =
            factsIncludingPhotoAndStory tree p

        shareKnown : Float
        shareKnown =
            toFloat (knownCount all) / toFloat (List.length all)

        hasPhotoOrStory : Bool
        hasPhotoOrStory =
            p.photoUrl /= Nothing || p.story /= Nothing
    in
    if hasPhotoOrStory && shareKnown >= 0.7 then
        Full

    else if shareKnown >= 0.5 then
        Middle

    else
        Sparse
