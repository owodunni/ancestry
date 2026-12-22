module Tree exposing
    ( About
    , Death(..)
    , DeathAndBurial
    , Divorce(..)
    , Event
    , Family
    , FamilyId
    , Lineage(..)
    , Marriage
    , Person
    , PersonId
    , Sex(..)
    , Tangles
    , Tree
    , ancestorsOf
    , birthFamily
    , birthYear
    , descendantsOf
    , directLine
    , familiesOf
    , firstKnown
    , focus
    , fullName
    , joinKnown
    , joinsSomeone
    , keepOnly
    , lifespan
    , parentsOf
    , person
    , relativesOf
    , surnames
    , tangles
    , trimmedUnlessBlank
    , unknownAbout
    , unknownDeathAndBurial
    , unknownEvent
    , unknownMarriage
    , unnamed
    , wellFormed
    , yearOrUnknown
    )

{-| A family tree: people, and the families that join them.

A family is one or two partners and their children. A person whose
parents are not known simply has no family listing them as a child.

-}

import Date exposing (Date)
import Dict exposing (Dict)
import Set exposing (Set)


{-| Identifies one person in the tree. Names are not unique, so people are
looked up by this instead.
-}
type alias PersonId =
    String


type alias Person =
    { id : PersonId
    , given : String
    , callName : Maybe String
    , surname : String
    , birthSurname : String
    , sex : Maybe Sex
    , born : Maybe Date
    , birthPlace : Maybe String
    , christening : Event
    , death : Death
    , occupation : Maybe String
    , photoUrl : Maybe String
    , story : Maybe String
    , sources : Int
    , sourceNotes : Maybe String
    , featured : Bool
    , unreadGedcom : Maybe String
    }


type Sex
    = Female
    | Male
    | OtherSex


type Death
    = Living
    | Died DeathAndBurial


type alias DeathAndBurial =
    { death : Event
    , burial : Event
    }


unknownDeathAndBurial : DeathAndBurial
unknownDeathAndBurial =
    { death = unknownEvent, burial = unknownEvent }


type alias Event =
    { date : Maybe Date
    , place : Maybe String
    }


unknownEvent : Event
unknownEvent =
    { date = Nothing, place = Nothing }


unnamed : PersonId -> Person
unnamed id =
    { id = id
    , given = ""
    , callName = Nothing
    , surname = ""
    , birthSurname = ""
    , sex = Nothing
    , born = Nothing
    , birthPlace = Nothing
    , christening = unknownEvent
    , death = Living
    , occupation = Nothing
    , photoUrl = Nothing
    , story = Nothing
    , sources = 0
    , sourceNotes = Nothing
    , featured = False
    , unreadGedcom = Nothing
    }


fullName : Person -> String
fullName p =
    case String.trim (p.given ++ " " ++ p.surname) of
        "" ->
            "Unnamed"

        name ->
            name


{-| Children were christened soon after birth, so the christening tells the
year when the birth does not.
-}
birthYear : Person -> Maybe Int
birthYear p =
    yearOfFirstKnown [ p.born, p.christening.date ]


deathYear : Person -> Maybe Int
deathYear p =
    case p.death of
        Living ->
            Nothing

        Died { death, burial } ->
            yearOfFirstKnown [ death.date, burial.date ]


lifespan : Person -> String
lifespan p =
    case p.death of
        Living ->
            "born " ++ yearOrUnknown (birthYear p)

        Died _ ->
            yearOrUnknown (birthYear p) ++ " – " ++ yearOrUnknown (deathYear p)


yearOrUnknown : Maybe Int -> String
yearOrUnknown =
    Maybe.map String.fromInt >> Maybe.withDefault "?"


yearOfFirstKnown : List (Maybe Date) -> Maybe Int
yearOfFirstKnown =
    List.map (Maybe.andThen Date.year) >> firstKnown


firstKnown : List (Maybe a) -> Maybe a
firstKnown =
    List.filterMap identity >> List.head


type alias FamilyId =
    String


type alias Family =
    { id : FamilyId
    , partners : List PersonId
    , marriage : Marriage
    , children : List PersonId
    , unreadGedcom : Maybe String
    }


type alias Marriage =
    { date : Maybe Date
    , place : Maybe String
    , note : Maybe String
    , divorce : Divorce
    }


type Divorce
    = NotDivorced
    | Divorced (Maybe Date)


unknownMarriage : Marriage
unknownMarriage =
    { date = Nothing, place = Nothing, note = Nothing, divorce = NotDivorced }


type alias Tree =
    { name : String
    , about : About
    , people : Dict PersonId Person
    , families : List Family
    }


type alias About =
    { description : Maybe String
    , author : Maybe String
    , address : Maybe String
    , phone : Maybe String
    , email : Maybe String
    , madeWith : Maybe String
    , exportedOn : Maybe String
    , originalFile : Maybe String
    , unreadGedcom : Maybe String
    }


unknownAbout : About
unknownAbout =
    { description = Nothing
    , author = Nothing
    , address = Nothing
    , phone = Nothing
    , email = Nothing
    , madeWith = Nothing
    , exportedOn = Nothing
    , originalFile = Nothing
    , unreadGedcom = Nothing
    }


joinKnown : String -> List (Maybe String) -> Maybe String
joinKnown separator =
    List.filterMap identity >> String.join separator >> trimmedUnlessBlank


trimmedUnlessBlank : String -> Maybe String
trimmedUnlessBlank text =
    if String.isEmpty (String.trim text) then
        Nothing

    else
        Just (String.trim text)


person : PersonId -> Tree -> Maybe Person
person id tree =
    Dict.get id tree.people


{-| The families in which this person is a partner.
-}
familiesOf : PersonId -> Tree -> List Family
familiesOf id tree =
    List.filter (\family -> List.member id family.partners) tree.families


birthFamily : PersonId -> Tree -> Maybe Family
birthFamily id tree =
    List.filter (\family -> List.member id family.children) tree.families
        |> List.head


parentsOf : PersonId -> Tree -> List PersonId
parentsOf id tree =
    birthFamily id tree |> Maybe.map .partners |> Maybe.withDefault []


{-| A family needs a partner, and someone to join them to.
-}
joinsSomeone : Family -> Bool
joinsSomeone family =
    not (List.isEmpty family.partners) && List.length family.partners + List.length family.children >= 2


{-| Every surname in the tree, birth names included, in alphabetical order.
-}
surnames : Tree -> List String
surnames tree =
    tree.people
        |> Dict.values
        |> List.concatMap (\p -> [ p.surname, p.birthSurname ])
        |> Set.fromList
        |> Set.toList


{-| The person and everyone they descend from or who descends from them.
-}
directLine : PersonId -> Tree -> Set PersonId
directLine id tree =
    Set.union (ancestorsOf id tree) (descendantsOf id tree)


type Lineage
    = Ancestors
    | Descendants
    | Both


{-| Only the person and their ancestors, descendants or both. Descendants
keep their partners, so that children still hang from a couple.
-}
focus : Lineage -> PersonId -> Tree -> Tree
focus lineage id tree =
    let
        descendants : Set PersonId
        descendants =
            descendantsOf id tree

        descendantsAndPartners : Set PersonId
        descendantsAndPartners =
            tree.families
                |> List.filter (.partners >> List.any (\partner -> Set.member partner descendants))
                |> List.concatMap .partners
                |> List.foldl Set.insert descendants

        kept : Set PersonId
        kept =
            case lineage of
                Ancestors ->
                    ancestorsOf id tree

                Descendants ->
                    descendantsAndPartners

                Both ->
                    Set.union (ancestorsOf id tree) descendantsAndPartners
    in
    keepOnly (\member -> Set.member member kept) tree


{-| Only these people, and the families that still join any of them. A parent
alone keeps their family without its children, as it still shapes the lines
from their card.
-}
keepOnly : (PersonId -> Bool) -> Tree -> Tree
keepOnly kept tree =
    let
        keep : List PersonId -> List PersonId
        keep =
            List.filter kept
    in
    { tree
        | people = Dict.filter (\member _ -> kept member) tree.people
        , families =
            tree.families
                |> List.filter
                    (\family ->
                        List.length (keep (family.partners ++ family.children)) > 1 || (List.length family.partners == 1 && List.all kept family.partners)
                    )
                |> List.map (\family -> { family | partners = keep family.partners, children = keep family.children })
    }


ancestorsOf : PersonId -> Tree -> Set PersonId
ancestorsOf =
    reach .children .partners


descendantsOf : PersonId -> Tree -> Set PersonId
descendantsOf =
    reach .partners .children


{-| Everyone joined to the person by any chain of families, by blood or by
marriage. The person is included.
-}
relativesOf : PersonId -> Tree -> Set PersonId
relativesOf =
    let
        members : Family -> List PersonId
        members family =
            family.partners ++ family.children
    in
    reach members members


{-| Everyone reached from the person by stepping, again and again, from a
family's `from` members to its `to` members. The person is included.
-}
reach : (Family -> List PersonId) -> (Family -> List PersonId) -> PersonId -> Tree -> Set PersonId
reach from to start tree =
    let
        go : List PersonId -> Set PersonId -> Set PersonId
        go frontier seen =
            case frontier of
                [] ->
                    seen

                id :: rest ->
                    let
                        next : List PersonId
                        next =
                            tree.families
                                |> List.filter (from >> List.member id)
                                |> List.concatMap to
                                |> List.filter (\other -> not (Set.member other seen))
                    in
                    go (next ++ rest) (List.foldl Set.insert seen next)
    in
    go [ start ] (Set.singleton start)


{-| As a real family is: everyone in a family is in the tree, each child is
born into one family only, nobody is their own ancestor, and nobody marries
someone in their own direct line.
-}
wellFormed : Tree -> Bool
wellFormed tree =
    let
        members : List PersonId
        members =
            List.concatMap (\family -> family.partners ++ family.children) tree.families

        children : List PersonId
        children =
            List.concatMap .children tree.families

        distinctPartners : Family -> Bool
        distinctPartners family =
            Set.size (Set.fromList family.partners) == List.length family.partners
    in
    List.all (\id -> Dict.member id tree.people) members
        && (Set.size (Set.fromList children) == List.length children)
        && List.all distinctPartners tree.families
        && (tangles tree == { marriedInOwnLine = Set.empty, inLoops = Set.empty })


{-| `inLoops`: people who are their own ancestor or descend from someone who
is. Their families are not judged, since their line has no end.
-}
type alias Tangles =
    { marriedInOwnLine : Set FamilyId
    , inLoops : Set PersonId
    }


tangles : Tree -> Tangles
tangles tree =
    let
        { ancestors, inLoops } =
            ancestry tree

        isAncestorOf : PersonId -> PersonId -> Bool
        isAncestorOf elder younger =
            Dict.get younger ancestors |> Maybe.map (Set.member elder) |> Maybe.withDefault False

        tangled : Family -> Bool
        tangled family =
            List.any
                (\partner ->
                    List.any (\other -> isAncestorOf partner other || isAncestorOf other partner) family.partners
                )
                family.partners
    in
    { marriedInOwnLine =
        tree.families
            |> List.filter tangled
            |> List.map .id
            |> Set.fromList
    , inLoops = inLoops
    }


{-| Worked out a generation at a time from those whose parents are already
done; those never done are in loops.
-}
ancestry : Tree -> { ancestors : Dict PersonId (Set PersonId), inLoops : Set PersonId }
ancestry tree =
    let
        parents : Dict PersonId (List PersonId)
        parents =
            List.foldl
                (\family byChild ->
                    List.foldl (\child -> Dict.update child (\known -> Just (family.partners ++ Maybe.withDefault [] known))) byChild family.children
                )
                (Dict.map (\_ _ -> []) tree.people)
                tree.families

        go : Dict PersonId (List PersonId) -> Dict PersonId (Set PersonId) -> { ancestors : Dict PersonId (Set PersonId), inLoops : Set PersonId }
        go waiting done =
            let
                ( ready, stillWaiting ) =
                    Dict.partition (\_ ofChild -> List.all (\parent -> Dict.member parent done) ofChild) waiting
            in
            if Dict.isEmpty ready then
                { ancestors = done, inLoops = Set.fromList (Dict.keys waiting) }

            else
                go stillWaiting
                    (Dict.foldl
                        (\child ofChild ->
                            Dict.insert child
                                (List.foldl
                                    (\parent -> Set.insert parent >> Set.union (Dict.get parent done |> Maybe.withDefault Set.empty))
                                    Set.empty
                                    ofChild
                                )
                        )
                        done
                        ready
                    )
    in
    go parents Dict.empty
