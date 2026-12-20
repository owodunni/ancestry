module Document exposing
    ( ChildPlace
    , Document
    , Nonce
    , Partnership
    , Versioned
    , fromTree
    , nonce
    , reconcile
    , toTree
    , updatePerson
    )

{-| A family tree stored so that two copies can always be combined without
asking anyone, the way Excalidraw stores a drawing.

The tree is split into small elements, each under its own id: a person, a
family (its partners and marriage), and each child's place in a family.
Every change to an element raises its version. Two copies are reconciled
element by element: the higher version wins, and a random nonce decides
between two different changes made from the same version. Nothing is merged
field by field, so copies that have seen the same changes end up the same,
whatever order the changes arrived in.

Elements are never removed, only marked deleted, so that a deletion outranks
an older copy of the element instead of being undone by it.

-}

import Dict exposing (Dict)
import Random
import Tree exposing (FamilyId, Person, PersonId, Tree)


type alias Document =
    { name : Versioned String
    , people : Dict PersonId (Versioned Person)
    , families : Dict FamilyId (Versioned Partnership)
    , children : Dict ( FamilyId, PersonId ) (Versioned ChildPlace)
    }


type alias Versioned a =
    { version : Int
    , nonce : Nonce
    , deleted : Bool
    , value : a
    }


{-| Random, so that two different changes made from the same version are
told apart the same way on every copy.
-}
type alias Nonce =
    Int


{-| A family without its children. Each child has an element of their own,
so that two people adding a child to the same family at once both keep
theirs.
-}
type alias Partnership =
    { partners : List PersonId
    , married : Maybe Int
    }


{-| Where a child comes among their siblings when birth years do not settle
it.
-}
type alias ChildPlace =
    { order : Int
    }


nonce : Random.Generator Nonce
nonce =
    Random.int Random.minInt Random.maxInt


fromTree : Random.Seed -> Tree -> ( Document, Random.Seed )
fromTree seed tree =
    let
        ( name, afterName ) =
            created tree.name seed

        ( people, afterPeople ) =
            createdAll (Dict.toList tree.people) afterName

        ( families, afterFamilies ) =
            createdAll
                (List.map (\family -> ( family.id, { partners = family.partners, married = family.married } )) tree.families)
                afterPeople

        ( children, afterChildren ) =
            createdAll
                (List.concatMap
                    (\family -> List.indexedMap (\order child -> ( ( family.id, child ), { order = order } )) family.children)
                    tree.families
                )
                afterFamilies
    in
    ( { name = name, people = people, families = families, children = children }, afterChildren )


created : a -> Random.Seed -> ( Versioned a, Random.Seed )
created value seed =
    Random.step nonce seed
        |> Tuple.mapFirst (\n -> { version = 1, nonce = n, deleted = False, value = value })


createdAll : List ( comparable, a ) -> Random.Seed -> ( Dict comparable (Versioned a), Random.Seed )
createdAll entries seed =
    List.foldl
        (\( key, value ) ( dict, before ) ->
            created value before |> Tuple.mapFirst (\element -> Dict.insert key element dict)
        )
        ( Dict.empty, seed )
        entries


{-| The tree as the chart draws it: deleted elements left out, and so is any
link to a deleted person.
-}
toTree : Document -> Tree
toTree document =
    let
        people : Dict PersonId Person
        people =
            live document.people

        childrenByFamily : Dict FamilyId (List PersonId)
        childrenByFamily =
            live document.children
                |> Dict.toList
                |> List.filter (\( ( _, child ), _ ) -> Dict.member child people)
                |> List.sortBy (\( _, place ) -> place.order)
                |> List.foldr
                    (\( ( family, child ), _ ) -> Dict.update family (Maybe.withDefault [] >> (::) child >> Just))
                    Dict.empty
    in
    { name = document.name.value
    , people = people
    , families =
        live document.families
            |> Dict.toList
            |> List.map
                (\( id, partnership ) ->
                    { id = id
                    , partners = List.filter (\p -> Dict.member p people) partnership.partners
                    , married = partnership.married
                    , children = Dict.get id childrenByFamily |> Maybe.withDefault []
                    }
                )
    }


live : Dict comparable (Versioned a) -> Dict comparable a
live elements =
    elements
        |> Dict.filter (\_ element -> not element.deleted)
        |> Dict.map (\_ element -> element.value)


updatePerson : Nonce -> PersonId -> (Person -> Person) -> Document -> Document
updatePerson n id change document =
    { document | people = Dict.update id (Maybe.map (revised n change)) document.people }


revised : Nonce -> (a -> a) -> Versioned a -> Versioned a
revised n change element =
    { element | version = element.version + 1, nonce = n, value = change element.value }


{-| Both copies combined: every element from either, and where both have it,
the later change. The order of the arguments does not matter, unless two
different changes from the same version drew the same nonce: a chance of one
in four billion, which Excalidraw accepts too.
-}
reconcile : Document -> Document -> Document
reconcile ours theirs =
    { name = later ours.name theirs.name
    , people = reconcileElements ours.people theirs.people
    , families = reconcileElements ours.families theirs.families
    , children = reconcileElements ours.children theirs.children
    }


reconcileElements : Dict comparable (Versioned a) -> Dict comparable (Versioned a) -> Dict comparable (Versioned a)
reconcileElements ours theirs =
    Dict.merge Dict.insert
        (\key a b -> Dict.insert key (later a b))
        Dict.insert
        ours
        theirs
        Dict.empty


later : Versioned a -> Versioned a -> Versioned a
later a b =
    if ( b.version, b.nonce ) > ( a.version, a.nonce ) then
        b

    else
        a
