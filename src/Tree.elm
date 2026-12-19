module Tree exposing
    ( Death(..)
    , Family
    , Person
    , PersonId
    , Tree
    , familiesOf
    , parentsOf
    , person
    , setFeatured
    , surnames
    )

{-| A family tree: people, and the families that join them.

A family is one or two partners and their children. A person whose
parents are not known simply has no family listing them as a child.

-}

import Dict exposing (Dict)
import Set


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


type alias Family =
    { partners : List PersonId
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


parentsOf : PersonId -> Tree -> List PersonId
parentsOf id tree =
    tree.families
        |> List.filter (\family -> List.member id family.children)
        |> List.concatMap .partners


{-| Every surname in the tree, birth names included, in alphabetical order.
-}
surnames : Tree -> List String
surnames tree =
    tree.people
        |> Dict.values
        |> List.concatMap (\p -> [ p.surname, p.birthSurname ])
        |> Set.fromList
        |> Set.toList


setFeatured : PersonId -> Bool -> Tree -> Tree
setFeatured id featured tree =
    { tree | people = Dict.update id (Maybe.map (\p -> { p | featured = featured })) tree.people }
