module PersonDetail exposing (Detail(..), field, setLiving, sexLabel)

import Date exposing (Date)
import Field exposing (Field)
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


field : Detail -> Field Person
field detail =
    case detail of
        Given ->
            Field.required "Given names" .given (\text p -> { p | given = text })

        CallName ->
            Field.optional "Goes by" .callName (\known p -> { p | callName = known })

        Surname ->
            Field.required "Surname" .surname (\text p -> { p | surname = text })

        BirthSurname ->
            Field.required "Surname at birth" .birthSurname (\text p -> { p | birthSurname = text })

        BirthDate ->
            Field.dated "Birth date" .born (\date p -> { p | born = date })

        BirthPlace ->
            Field.optional "Birthplace" .birthPlace (\known p -> { p | birthPlace = known })

        ChristeningDate ->
            Field.dated "Christening date" (.christening >> .date) (\date -> changeChristening (setDate date))

        ChristeningPlace ->
            Field.optional "Place of christening" (.christening >> .place) (\known -> changeChristening (setPlace known))

        DeathDate ->
            Field.dated "Death date" (deathAndBurial >> .death >> .date) (\date -> changeDeath date (setDate date))

        DeathPlace ->
            Field.optional "Place of death" (deathAndBurial >> .death >> .place) (\known -> changeDeath known (setPlace known))

        BurialDate ->
            Field.dated "Burial date" (deathAndBurial >> .burial >> .date) (\date -> changeBurial date (setDate date))

        BurialPlace ->
            Field.optional "Place of burial" (deathAndBurial >> .burial >> .place) (\known -> changeBurial known (setPlace known))

        Occupation ->
            Field.optional "Occupation" .occupation (\known p -> { p | occupation = known })

        Story ->
            Field.optional "Story" .story (\known p -> { p | story = known })

        Sources ->
            Field.required "Sources" (.sources >> String.fromInt) (\text p -> { p | sources = String.toInt text |> Maybe.map (max 0) |> Maybe.withDefault p.sources })

        SourceNotes ->
            Field.optional "Source notes" .sourceNotes (\known p -> { p | sourceNotes = known })


setDate : Maybe Date -> Event -> Event
setDate date event =
    { event | date = date }


setPlace : Maybe String -> Event -> Event
setPlace place event =
    { event | place = place }


changeChristening : (Event -> Event) -> Person -> Person
changeChristening change p =
    { p | christening = change p.christening }


deathAndBurial : Person -> DeathAndBurial
deathAndBurial p =
    case p.death of
        Died facts ->
            facts

        Living ->
            Tree.unknownDeathAndBurial


changeDeath : Maybe known -> (Event -> Event) -> Person -> Person
changeDeath known change =
    diedIfKnown known (\facts -> { facts | death = change facts.death })


changeBurial : Maybe known -> (Event -> Event) -> Person -> Person
changeBurial known change =
    diedIfKnown known (\facts -> { facts | burial = change facts.burial })


diedIfKnown : Maybe known -> (DeathAndBurial -> DeathAndBurial) -> Person -> Person
diedIfKnown known change p =
    if p.death == Living && known == Nothing then
        p

    else
        { p | death = Died (change (deathAndBurial p)) }


setLiving : Bool -> Person -> Person
setLiving living p =
    { p
        | death =
            if living then
                Living

            else
                Died (deathAndBurial p)
    }


sexLabel : Sex -> String
sexLabel sex =
    case sex of
        Female ->
            "Female"

        Male ->
            "Male"

        OtherSex ->
            "Other"
