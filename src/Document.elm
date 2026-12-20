module Document exposing
    ( Change
    , ChildPlace
    , Document
    , Partnership
    , TieBreaker
    , Versioned
    , childrenByFamily
    , fromTree
    , imported
    , randomTieBreaker
    , reconcile
    , restore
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
    if versionOf b > versionOf a then
        b

    else
        a


{-| Restoring `from` to `to` turns `to` back into `from`.
-}
type alias Change =
    { from : Document
    , to : Document
    }


{-| Writes back, as new versions, every element that differs between `from`
and `to`, so undo reverts only that change and still wins over older copies.
Elements changed since `from`, by us or another copy, are skipped as in
Excalidraw. Returns the change that restores what was written.
-}
restore : TieBreaker -> Change -> Document -> ( Document, Change )
restore tieBreaker change document =
    let
        restoreIn : (Document -> Dict comparable (Versioned a)) -> Restored comparable a
        restoreIn field =
            restoreElements tieBreaker (field change.from) (field change.to) (field document)

        name : Restored Int String
        name =
            restoreIn (.name >> Dict.singleton 0)

        people : Restored PersonId Person
        people =
            restoreIn .people

        families : Restored FamilyId Partnership
        families =
            restoreIn .families

        children : Restored ( FamilyId, PersonId ) ChildPlace
        children =
            restoreIn .children

        nameIn : Dict Int (Versioned String) -> Versioned String
        nameIn =
            Dict.get 0 >> Maybe.withDefault document.name
    in
    ( { name = nameIn name.document, people = people.document, families = families.document, children = children.document }
    , { from = { name = nameIn name.from, people = people.from, families = families.from, children = children.from }
      , to = { name = nameIn name.to, people = people.to, families = families.to, children = children.to }
      }
    )


type alias Restored comparable a =
    { document : Dict comparable (Versioned a)
    , from : Dict comparable (Versioned a)
    , to : Dict comparable (Versioned a)
    }


restoreElements : TieBreaker -> Dict comparable (Versioned a) -> Dict comparable (Versioned a) -> Dict comparable (Versioned a) -> Restored comparable a
restoreElements tieBreaker from to current =
    let
        restoreTo : comparable -> Maybe (Versioned a) -> Versioned a -> Restored comparable a -> Restored comparable a
        restoreTo key expected target restored =
            let
                element : Maybe (Versioned a)
                element =
                    Dict.get key restored.document
            in
            if Maybe.map versionOf element == Maybe.map versionOf expected then
                let
                    rewritten : Versioned a
                    rewritten =
                        rewrittenAs tieBreaker target (Maybe.withDefault target element)
                in
                { document = Dict.insert key rewritten restored.document
                , from = Dict.insert key rewritten restored.from
                , to = Dict.update key (always expected) restored.to
                }

            else
                restored
    in
    Dict.merge
        (\key added -> restoreTo key (Just added) { added | deleted = True })
        (\key a b ->
            if versionOf a == versionOf b then
                identity

            else
                restoreTo key (Just a) b
        )
        (\key added -> restoreTo key Nothing added)
        from
        to
        { document = current, from = Dict.empty, to = Dict.empty }


rewrittenAs : TieBreaker -> Versioned a -> Versioned a -> Versioned a
rewrittenAs tieBreaker target element =
    revised tieBreaker (always target.value) { element | deleted = target.deleted }


versionOf : Versioned a -> ( Int, TieBreaker )
versionOf element =
    ( element.version, element.tieBreaker )
