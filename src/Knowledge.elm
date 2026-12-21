module Knowledge exposing
    ( Fact
    , Level(..)
    , factsExceptPhotoAndStory
    , factsIncludingPhotoAndStory
    , factsNotCountedAsKnowledge
    , featuredOrLevelFromFactsKnown
    , knownCount
    , whenKnown
    )

{-| How much we know about a person, and so how prominently to draw them.
-}

import Date exposing (Date)
import PersonDetail
import Tree exposing (Death(..), Divorce(..), Event, Family, Person, Tree)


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

        ( deathDate, deathPlace ) =
            case p.death of
                Living ->
                    ( Fact "Death date" "Living" True, Fact "Place of death" "Living" True )

                Died { death } ->
                    ( fromMaybe "Death date" (Maybe.map Date.toText death.date)
                    , fromMaybe "Place of death" death.place
                    )

        marriageDateIfMarried : List Fact
        marriageDateIfMarried =
            case marriagesOf p tree of
                [] ->
                    []

                families ->
                    [ families
                        |> List.filterMap (.marriage >> .date)
                        |> List.map Date.toText
                        |> (\dates ->
                                if List.length dates == List.length families then
                                    Fact "Marriage date" (String.join ", " dates) True

                                else
                                    Fact "Marriage date" "Unknown" False
                           )
                    ]
    in
    [ fromMaybe "Birth date" (Maybe.map Date.toText p.born)
    , fromMaybe "Birthplace" p.birthPlace
    , deathDate
    , deathPlace
    , fromMaybe "Occupation" p.occupation
    ]
        ++ marriageDateIfMarried
        ++ [ Fact "Sources" (String.fromInt p.sources) (p.sources >= 2) ]


marriagesOf : Person -> Tree -> List Family
marriagesOf p tree =
    Tree.familiesOf p.id tree |> List.filter (\family -> List.length family.partners > 1)


whenKnown : String -> Maybe String -> List Fact
whenKnown label value =
    case value of
        Just known ->
            [ Fact label known True ]

        Nothing ->
            []


{-| Few records tell these, so not knowing them is not held against anyone.
-}
factsNotCountedAsKnowledge : Tree -> Person -> List Fact
factsNotCountedAsKnowledge tree p =
    let
        dateAndPlace : Event -> Maybe String
        dateAndPlace event =
            Tree.joinKnown ", " [ Maybe.map Date.toText event.date, event.place ]

        burial : Event
        burial =
            case p.death of
                Died deathAndBurial ->
                    deathAndBurial.burial

                Living ->
                    Tree.unknownEvent

        ofMarriage : Family -> List Fact
        ofMarriage { marriage } =
            whenKnown "Place of marriage" marriage.place
                ++ whenKnown "Marriage note" marriage.note
                ++ (case marriage.divorce of
                        NotDivorced ->
                            []

                        Divorced date ->
                            [ Fact "Divorced" (divorceText date) True ]
                   )
    in
    whenKnown "Goes by" p.callName
        ++ whenKnown "Sex" (Maybe.map PersonDetail.sexLabel p.sex)
        ++ whenKnown "Christened" (dateAndPlace p.christening)
        ++ whenKnown "Buried" (dateAndPlace burial)
        ++ List.concatMap ofMarriage (marriagesOf p tree)


divorceText : Maybe Date -> String
divorceText =
    Maybe.map Date.toText >> Maybe.withDefault "Yes"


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
