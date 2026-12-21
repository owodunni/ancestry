module PersonDetail exposing (Detail(..), label, set, setLiving, shown)

{-| The details of a person that can be edited one at a time, as text.
-}

import Date exposing (Date)
import Tree exposing (Death(..), Event, Person)


type Detail
    = Given
    | CallName
    | Surname
    | BirthSurname
    | Born
    | BirthPlace
    | ChristeningDate
    | ChristeningPlace
    | DeathDate
    | DeathPlace
    | BurialDate
    | BurialPlace
    | Occupation
    | Story
    | Sources
    | SourceNotes


label : Detail -> String
label detail =
    case detail of
        Given ->
            "Given names"

        CallName ->
            "Goes by"

        Surname ->
            "Surname"

        BirthSurname ->
            "Surname at birth"

        Born ->
            "Birth date"

        BirthPlace ->
            "Birthplace"

        ChristeningDate ->
            "Christening date"

        ChristeningPlace ->
            "Place of christening"

        DeathDate ->
            "Death date"

        DeathPlace ->
            "Place of death"

        BurialDate ->
            "Burial date"

        BurialPlace ->
            "Place of burial"

        Occupation ->
            "Occupation"

        Story ->
            "Story"

        Sources ->
            "Sources"

        SourceNotes ->
            "Source notes"


shown : Detail -> Person -> String
shown detail p =
    let
        died : Event
        died =
            case p.death of
                Died facts ->
                    facts

                Living ->
                    Tree.unknownEvent
    in
    case detail of
        Given ->
            p.given

        CallName ->
            text p.callName

        Surname ->
            p.surname

        BirthSurname ->
            p.birthSurname

        Born ->
            date p.born

        BirthPlace ->
            text p.birthPlace

        ChristeningDate ->
            date p.christening.date

        ChristeningPlace ->
            text p.christening.place

        DeathDate ->
            date died.date

        DeathPlace ->
            text died.place

        BurialDate ->
            date p.burial.date

        BurialPlace ->
            text p.burial.place

        Occupation ->
            text p.occupation

        Story ->
            text p.story

        Sources ->
            String.fromInt p.sources

        SourceNotes ->
            text p.sourceNotes


{-| A count of sources that does not read as a number leaves it as it was.
-}
set : Detail -> String -> Person -> Person
set detail typed p =
    let
        trimmed : String
        trimmed =
            String.trim typed

        known : Maybe String
        known =
            Tree.knownText typed

        christening : Event
        christening =
            p.christening

        burial : Event
        burial =
            p.burial

        updateDeath : (Event -> Event) -> Death
        updateDeath change =
            case p.death of
                Died facts ->
                    Died (change facts)

                Living ->
                    if known == Nothing then
                        Living

                    else
                        Died (change Tree.unknownEvent)
    in
    case detail of
        Given ->
            { p | given = trimmed }

        CallName ->
            { p | callName = known }

        Surname ->
            { p | surname = trimmed }

        BirthSurname ->
            { p | birthSurname = trimmed }

        Born ->
            { p | born = Date.fromText typed }

        BirthPlace ->
            { p | birthPlace = known }

        ChristeningDate ->
            { p | christening = { christening | date = Date.fromText typed } }

        ChristeningPlace ->
            { p | christening = { christening | place = known } }

        DeathDate ->
            { p | death = updateDeath (\facts -> { facts | date = Date.fromText typed }) }

        DeathPlace ->
            { p | death = updateDeath (\facts -> { facts | place = known }) }

        BurialDate ->
            { p | burial = { burial | date = Date.fromText typed } }

        BurialPlace ->
            { p | burial = { burial | place = known } }

        Occupation ->
            { p | occupation = known }

        Story ->
            { p | story = known }

        Sources ->
            { p | sources = String.toInt trimmed |> Maybe.map (max 0) |> Maybe.withDefault p.sources }

        SourceNotes ->
            { p | sourceNotes = known }


setLiving : Bool -> Person -> Person
setLiving living p =
    if living then
        { p | death = Living, burial = Tree.unknownEvent }

    else
        case p.death of
            Living ->
                { p | death = Died Tree.unknownEvent }

            Died _ ->
                p


date : Maybe Date -> String
date =
    Maybe.map Date.toText >> Maybe.withDefault ""


text : Maybe String -> String
text =
    Maybe.withDefault ""
