module PersonDetail exposing (Detail(..), label, parseYear, set, setLiving, shown)

{-| The details of a person that can be edited one at a time, as text.
-}

import Tree exposing (Death(..), DeathFacts, Person)


type Detail
    = Given
    | Surname
    | BirthSurname
    | Born
    | BirthPlace
    | DeathYear
    | DeathPlace
    | Occupation
    | PhotoUrl
    | Story
    | Sources


label : Detail -> String
label detail =
    case detail of
        Given ->
            "Given names"

        Surname ->
            "Surname"

        BirthSurname ->
            "Surname at birth"

        Born ->
            "Birth year"

        BirthPlace ->
            "Birthplace"

        DeathYear ->
            "Death year"

        DeathPlace ->
            "Place of death"

        Occupation ->
            "Occupation"

        PhotoUrl ->
            "Photo URL"

        Story ->
            "Story"

        Sources ->
            "Sources"


shown : Detail -> Person -> String
shown detail p =
    let
        died : DeathFacts
        died =
            case p.death of
                Died facts ->
                    facts

                Living ->
                    Tree.unknownDeath
    in
    case detail of
        Given ->
            p.given

        Surname ->
            p.surname

        BirthSurname ->
            p.birthSurname

        Born ->
            year p.born

        BirthPlace ->
            text p.birthPlace

        DeathYear ->
            year died.year

        DeathPlace ->
            text died.place

        Occupation ->
            text p.occupation

        PhotoUrl ->
            text p.photoUrl

        Story ->
            text p.story

        Sources ->
            String.fromInt p.sources


{-| A number that does not read as one leaves the detail as it was.
-}
set : Detail -> String -> Person -> Person
set detail typed p =
    let
        trimmed : String
        trimmed =
            String.trim typed

        known : Maybe String
        known =
            if String.isEmpty trimmed then
                Nothing

            else
                Just trimmed

        updateDeath : (DeathFacts -> DeathFacts) -> Death
        updateDeath change =
            case p.death of
                Died facts ->
                    Died (change facts)

                Living ->
                    if known == Nothing then
                        Living

                    else
                        Died (change Tree.unknownDeath)
    in
    case detail of
        Given ->
            { p | given = trimmed }

        Surname ->
            { p | surname = trimmed }

        BirthSurname ->
            { p | birthSurname = trimmed }

        Born ->
            { p | born = parseYear typed p.born }

        BirthPlace ->
            { p | birthPlace = known }

        DeathYear ->
            { p | death = updateDeath (\facts -> { facts | year = parseYear typed facts.year }) }

        DeathPlace ->
            { p | death = updateDeath (\facts -> { facts | place = known }) }

        Occupation ->
            { p | occupation = known }

        PhotoUrl ->
            { p | photoUrl = known }

        Story ->
            { p | story = known }

        Sources ->
            { p | sources = String.toInt trimmed |> Maybe.map (max 0) |> Maybe.withDefault p.sources }


setLiving : Bool -> Person -> Person
setLiving living p =
    if living then
        { p | death = Living }

    else
        case p.death of
            Living ->
                { p | death = Died Tree.unknownDeath }

            Died _ ->
                p


year : Maybe Int -> String
year =
    Maybe.map String.fromInt >> Maybe.withDefault ""


text : Maybe String -> String
text =
    Maybe.withDefault ""


parseYear : String -> Maybe Int -> Maybe Int
parseYear typed old =
    if String.isEmpty (String.trim typed) then
        Nothing

    else
        String.toInt (String.trim typed) |> Maybe.map Just |> Maybe.withDefault old
