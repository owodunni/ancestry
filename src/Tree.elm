module Tree exposing
    ( Death(..)
    , Family
    , Person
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


type alias Person =
    { id : String
    , given : String
    , surname : String
    , birthSurname : String
    , born : Maybe Int
    , birthPlace : Maybe String
    , death : Death
    , occupation : Maybe String
    , hasPhoto : Bool
    , story : Maybe String
    , sources : Int
    , featured : Bool
    }


type Death
    = Living
    | Died { year : Maybe Int, place : Maybe String }


type alias Family =
    { partners : List String
    , married : Maybe Int
    , children : List String
    }


{-| `home` is the person the tree is about, usually whoever made it.
-}
type alias Tree =
    { home : String
    , people : Dict String Person
    , families : List Family
    }


person : String -> Tree -> Maybe Person
person id tree =
    Dict.get id tree.people


{-| The families in which this person is a partner.
-}
familiesOf : String -> Tree -> List Family
familiesOf id tree =
    List.filter (\family -> List.member id family.partners) tree.families


parentsOf : String -> Tree -> List String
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


setFeatured : String -> Bool -> Tree -> Tree
setFeatured id featured tree =
    { tree | people = Dict.update id (Maybe.map (\p -> { p | featured = featured })) tree.people }
