module Tree exposing
    ( Death(..)
    , Family
    , FamilyId
    , Lineage(..)
    , Person
    , PersonId
    , Tree
    , birthFamily
    , directLine
    , familiesOf
    , focus
    , person
    , surnames
    )

{-| A family tree: people, and the families that join them.

A family is one or two partners and their children. A person whose
parents are not known simply has no family listing them as a child.

-}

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
    , surname : String
    , birthSurname : String
    , born : Maybe Int
    , birthPlace : Maybe String
    , death : Death
    , occupation : Maybe String
    , photoUrl : Maybe String
    , story : Maybe String
    , sources : Int
    , featured : Bool
    }


type Death
    = Living
    | Died { year : Maybe Int, place : Maybe String }


type alias FamilyId =
    String


type alias Family =
    { id : FamilyId
    , partners : List PersonId
    , married : Maybe Int
    , children : List PersonId
    }


type alias Tree =
    { name : String
    , people : Dict PersonId Person
    , families : List Family
    }


person : PersonId -> Tree -> Maybe Person
person id tree =
    Dict.get id tree.people


{-| The families in which this person is a partner.
-}
familiesOf : PersonId -> Tree -> List Family
familiesOf id tree =
    List.filter (\family -> List.member id family.partners) tree.families


{-| The family this person was born into, if their parents are known.
-}
birthFamily : PersonId -> Tree -> Maybe Family
birthFamily id tree =
    List.filter (\family -> List.member id family.children) tree.families
        |> List.head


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

        keep : List PersonId -> List PersonId
        keep =
            List.filter (\member -> Set.member member kept)
    in
    { tree
        | people = Dict.filter (\member _ -> Set.member member kept) tree.people
        , families =
            tree.families
                |> List.map (\family -> { family | partners = keep family.partners, children = keep family.children })
                |> List.filter (\family -> List.length family.partners + List.length family.children > 1)
    }


ancestorsOf : PersonId -> Tree -> Set PersonId
ancestorsOf =
    reach .children .partners


descendantsOf : PersonId -> Tree -> Set PersonId
descendantsOf =
    reach .partners .children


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
