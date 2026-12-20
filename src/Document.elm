module Document exposing
    ( ChildPlace
    , Document
    , Partnership
    , TieBreaker
    , Versioned
    , childrenByFamily
    , fromTree
    , imported
    , randomTieBreaker
    , reconcile
    , toTree
    , updatePerson
    )

{-| A tree that two copies can always be reconciled into, as in Excalidraw:
the newer version of each element wins, and deleted elements are kept so
that a deletion outranks older copies.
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
    , tieBreaker : TieBreaker
    , deleted : Bool
    , value : a
    }


type alias TieBreaker =
    Int


type alias Partnership =
    { partners : List PersonId
    , married : Maybe Int
    }


type alias ChildPlace =
    { order : Int
    }


randomTieBreaker : Random.Generator TieBreaker
randomTieBreaker =
    Random.int Random.minInt Random.maxInt


fromTree : Tree -> Document
fromTree tree =
    { name = imported tree.name
    , people = Dict.map (\_ p -> imported p) tree.people
    , families =
        tree.families
            |> List.map (\family -> ( family.id, imported { partners = family.partners, married = family.married } ))
            |> Dict.fromList
    , children =
        tree.families
            |> List.concatMap
                (\family -> List.indexedMap (\order child -> ( ( family.id, child ), imported { order = order } )) family.children)
            |> Dict.fromList
    }


{-| The same for every import, so two imports of one file are identical.
-}
imported : a -> Versioned a
imported value =
    { version = 1, tieBreaker = 0, deleted = False, value = value }


toTree : Document -> Tree
toTree document =
    let
        people : Dict PersonId Person
        people =
            live document.people

        children : Dict FamilyId (List ( PersonId, Versioned ChildPlace ))
        children =
            childrenByFamily document

        liveChildren : List ( PersonId, Versioned ChildPlace ) -> List PersonId
        liveChildren =
            List.filterMap
                (\( child, place ) ->
                    if place.deleted || not (Dict.member child people) then
                        Nothing

                    else
                        Just child
                )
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
                    , children = Dict.get id children |> Maybe.withDefault [] |> liveChildren
                    }
                )
    }


childrenByFamily : Document -> Dict FamilyId (List ( PersonId, Versioned ChildPlace ))
childrenByFamily document =
    document.children
        |> Dict.toList
        |> List.sortBy (\( _, place ) -> place.value.order)
        |> List.foldr
            (\( ( family, child ), place ) -> Dict.update family (Maybe.withDefault [] >> (::) ( child, place ) >> Just))
            Dict.empty


live : Dict comparable (Versioned a) -> Dict comparable a
live elements =
    elements
        |> Dict.filter (\_ element -> not element.deleted)
        |> Dict.map (\_ element -> element.value)


updatePerson : TieBreaker -> PersonId -> (Person -> Person) -> Document -> Document
updatePerson tieBreaker id change document =
    { document | people = Dict.update id (Maybe.map (revised tieBreaker change)) document.people }


revised : TieBreaker -> (a -> a) -> Versioned a -> Versioned a
revised tieBreaker change element =
    { element | version = element.version + 1, tieBreaker = tieBreaker, value = change element.value }


reconcile : Document -> Document -> Document
reconcile ours theirs =
    { name = newer ours.name theirs.name
    , people = reconcileElements ours.people theirs.people
    , families = reconcileElements ours.families theirs.families
    , children = reconcileElements ours.children theirs.children
    }


reconcileElements : Dict comparable (Versioned a) -> Dict comparable (Versioned a) -> Dict comparable (Versioned a)
reconcileElements ours theirs =
    Dict.merge Dict.insert
        (\key a b -> Dict.insert key (newer a b))
        Dict.insert
        ours
        theirs
        Dict.empty


{-| Equal tie-breakers on different changes (1 in 4 billion) make the result
depend on argument order; Excalidraw accepts the same.
-}
newer : Versioned a -> Versioned a -> Versioned a
newer a b =
    if ( b.version, b.tieBreaker ) > ( a.version, a.tieBreaker ) then
        b

    else
        a
