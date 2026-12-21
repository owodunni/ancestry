module PersonDetail exposing (Detail(..), label, set, setLiving, sexLabel, shown)

{-| The details of a person that can be edited one at a time, as text.
-}

import Date exposing (Date)
import Tree exposing (Death(..), DeathAndBurial, Event, Person, Sex(..))


type Detail
    = Given
    | CallName
    | Surname
    | BirthSurname
    | BirthDate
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

        BirthDate ->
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
        { death, burial } =
            case p.death of
                Died deathAndBurial ->
                    deathAndBurial

                Living ->
                    Tree.unknownDeathAndBurial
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

        BirthDate ->
            date p.born

        BirthPlace ->
            text p.birthPlace

        ChristeningDate ->
            date p.christening.date

        ChristeningPlace ->
            text p.christening.place

        DeathDate ->
            date death.date

        DeathPlace ->
            text death.place

        BurialDate ->
            date burial.date

        BurialPlace ->
            text burial.place

        Occupation ->
            text p.occupation

        Story ->
            text p.story

        Sources ->
            String.fromInt p.sources

        SourceNotes ->
            text p.sourceNotes


set : Detail -> String -> Person -> Person
set detail typed p =
    let
        trimmed : String
        trimmed =
            String.trim typed

        known : Maybe String
        known =
            Tree.trimmedUnlessBlank typed

        christening : Event
        christening =
            p.christening

        onceDied : (DeathAndBurial -> DeathAndBurial) -> Person
        onceDied change =
            case p.death of
                Died deathAndBurial ->
                    { p | death = Died (change deathAndBurial) }

                Living ->
                    if known == Nothing then
                        p

                    else
                        { p | death = Died (change Tree.unknownDeathAndBurial) }

        changeDeath : (Event -> Event) -> Person
        changeDeath change =
            onceDied (\facts -> { facts | death = change facts.death })

        changeBurial : (Event -> Event) -> Person
        changeBurial change =
            onceDied (\facts -> { facts | burial = change facts.burial })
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

        BirthDate ->
            { p | born = Date.fromText typed }

        BirthPlace ->
            { p | birthPlace = known }

        ChristeningDate ->
            { p | christening = { christening | date = Date.fromText typed } }

        ChristeningPlace ->
            { p | christening = { christening | place = known } }

        DeathDate ->
            changeDeath (\death -> { death | date = Date.fromText typed })

        DeathPlace ->
            changeDeath (\death -> { death | place = known })

        BurialDate ->
            changeBurial (\burial -> { burial | date = Date.fromText typed })

        BurialPlace ->
            changeBurial (\burial -> { burial | place = known })

        Occupation ->
            { p | occupation = known }

        Story ->
            { p | story = known }

        Sources ->
            { p | sources = sourceCount typed |> Maybe.withDefault p.sources }

        SourceNotes ->
            { p | sourceNotes = known }


sourceCount : String -> Maybe Int
sourceCount =
    String.trim >> String.toInt >> Maybe.map (max 0)


setLiving : Bool -> Person -> Person
setLiving living p =
    if living then
        { p | death = Living }

    else
        case p.death of
            Living ->
                { p | death = Died Tree.unknownDeathAndBurial }

            Died _ ->
                p


date : Maybe Date -> String
date =
    Maybe.map Date.toText >> Maybe.withDefault ""


text : Maybe String -> String
text =
    Maybe.withDefault ""


sexLabel : Sex -> String
sexLabel sex =
    case sex of
        Female ->
            "Female"

        Male ->
            "Male"

        OtherSex ->
            "Other"
