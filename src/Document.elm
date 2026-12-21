module Document exposing
    ( Change
    , ChildPlace
    , Document
    , NewIds
    , Partnership
    , Relative(..)
    , TieBreaker
    , Versioned
    , addRelative
    , childrenByFamily
    , deletePerson
    , fromTree
    , imported
    , newIds
    , randomTieBreaker
    , reconcile
    , revertUnlessChangedSince
    , toTree
    , unlink
    , updateFamily
    , updatePerson
    )

{-| A tree that two copies can always be reconciled into, as in Excalidraw:
the newer version of each element wins, and deleted elements are kept so
that a deletion outranks older copies.
-}

import Dict exposing (Dict)
import Random
import Tree exposing (Death(..), Family, FamilyId, Person, PersonId, Tree)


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


updateFamily : TieBreaker -> FamilyId -> (Partnership -> Partnership) -> Document -> Document
updateFamily tieBreaker id change document =
    { document | families = Dict.update id (Maybe.map (revised tieBreaker change)) document.families }


revised : TieBreaker -> (a -> a) -> Versioned a -> Versioned a
revised tieBreaker change element =
    { element | version = element.version + 1, tieBreaker = tieBreaker, value = change element.value }



-- ADDING AND REMOVING


type Relative
    = Parent
    | Spouse
    | Sibling
      -- Nothing starts a family with the person as its only parent.
    | Child (Maybe FamilyId)


{-| Ids for a new person and, should they need one, a new family. Random, so
that people added in two copies at once never share an id.
-}
type alias NewIds =
    { person : PersonId
    , family : FamilyId
    }


newIds : Random.Generator NewIds
newIds =
    let
        randomId : String -> Random.Generator String
        randomId prefix =
            Random.map2 (\high low -> prefix ++ hex high ++ hex low)
                (Random.int 0 Random.maxInt)
                (Random.int 0 Random.maxInt)
    in
    Random.map2 NewIds (randomId "p") (randomId "f")


hex : Int -> String
hex n =
    let
        digit : Int -> String
        digit d =
            String.slice d (d + 1) "0123456789abcdef"

        go : Int -> String -> String
        go rest digits =
            if String.length digits == 8 then
                digits

            else
                go (rest // 16) (digit (modBy 16 rest) ++ digits)
    in
    go n ""


{-| A new, unnamed relative of the person, or Nothing if there is no room
for one: a third parent, or a sibling of someone whose parents are unknown.
-}
addRelative : NewIds -> TieBreaker -> Relative -> PersonId -> Document -> Maybe Document
addRelative ids tieBreaker relative id document =
    let
        tree : Tree
        tree =
            toTree document

        withRelative : Person -> Document
        withRelative anchor =
            let
                livingIfAnchorIs : Death
                livingIfAnchorIs =
                    if anchor.death == Living && relative /= Parent then
                        Living

                    else
                        Died { year = Nothing, place = Nothing }

                surname : String
                surname =
                    case relative of
                        Spouse ->
                            ""

                        Child _ ->
                            anchor.surname

                        _ ->
                            anchor.birthSurname
            in
            { document
                | people =
                    Dict.insert ids.person
                        (created tieBreaker
                            { id = ids.person
                            , given = ""
                            , surname = surname
                            , birthSurname = surname
                            , born = Nothing
                            , birthPlace = Nothing
                            , death = livingIfAnchorIs
                            , occupation = Nothing
                            , photoUrl = Nothing
                            , story = Nothing
                            , sources = 0
                            , featured = False
                            }
                        )
                        document.people
            }

        newFamily : List PersonId -> List PersonId -> Document -> Document
        newFamily partners children doc =
            { doc
                | families = Dict.insert ids.family (created tieBreaker { partners = partners, married = Nothing }) doc.families
                , children =
                    List.indexedMap (\order child -> ( ( ids.family, child ), created tieBreaker { order = order } )) children
                        |> List.foldl (\( key, place ) -> Dict.insert key place) doc.children
            }

        addPartner : FamilyId -> Document -> Document
        addPartner family =
            updateFamily tieBreaker family (\partnership -> { partnership | partners = partnership.partners ++ [ ids.person ] })

        addChild : FamilyId -> Document -> Document
        addChild family doc =
            let
                nextOrder : Int
                nextOrder =
                    Dict.get family (childrenByFamily doc)
                        |> Maybe.withDefault []
                        |> List.map (\( _, place ) -> place.value.order + 1)
                        |> List.maximum
                        |> Maybe.withDefault 0
            in
            { doc | children = Dict.insert ( family, ids.person ) (created tieBreaker { order = nextOrder }) doc.children }

        partnerIn : FamilyId -> Maybe Family
        partnerIn family =
            Tree.familiesOf id tree |> List.filter (\f -> f.id == family) |> List.head
    in
    Tree.person id tree
        |> Maybe.andThen
            (\anchor ->
                case relative of
                    Spouse ->
                        case Tree.familiesOf id tree |> List.filter (\family -> family.partners == [ id ]) of
                            withoutPartner :: _ ->
                                Just (addPartner withoutPartner.id (withRelative anchor))

                            [] ->
                                Just (newFamily [ id, ids.person ] [] (withRelative anchor))

                    Parent ->
                        case Tree.birthFamily id tree of
                            Just family ->
                                if List.length family.partners < 2 then
                                    Just (addPartner family.id (withRelative anchor))

                                else
                                    Nothing

                            Nothing ->
                                Just (newFamily [ ids.person ] [ id ] (withRelative anchor))

                    Sibling ->
                        Tree.birthFamily id tree
                            |> Maybe.map (\family -> addChild family.id (withRelative anchor))

                    Child (Just family) ->
                        partnerIn family
                            |> Maybe.map (\_ -> addChild family (withRelative anchor))

                    Child Nothing ->
                        Just (newFamily [ id ] [ ids.person ] (withRelative anchor))
            )


created : TieBreaker -> a -> Versioned a
created tieBreaker value =
    { version = 1, tieBreaker = tieBreaker, deleted = False, value = value }


{-| Takes the person out, and with them any family of theirs left with
nobody to join.
-}
deletePerson : TieBreaker -> PersonId -> Document -> Document
deletePerson tieBreaker id document =
    let
        theirFamilies : List FamilyId
        theirFamilies =
            toTree document
                |> .families
                |> List.filter (\family -> List.member id (family.partners ++ family.children))
                |> List.map .id
    in
    { document | people = Dict.update id (Maybe.map (revised tieBreaker identity >> markDeleted)) document.people }
        |> dissolveIfEmpty tieBreaker theirFamilies


{-| Takes the person out of the family, as a partner or as a child, leaving
them in the tree.
-}
unlink : TieBreaker -> FamilyId -> PersonId -> Document -> Document
unlink tieBreaker family id document =
    let
        withoutPartner : Document
        withoutPartner =
            case Dict.get family document.families of
                Just partnership ->
                    if List.member id partnership.value.partners then
                        updateFamily tieBreaker family (\p -> { p | partners = List.filter ((/=) id) p.partners }) document

                    else
                        document

                Nothing ->
                    document
    in
    { withoutPartner | children = Dict.update ( family, id ) (Maybe.map (revised tieBreaker identity >> markDeleted)) withoutPartner.children }
        |> dissolveIfEmpty tieBreaker [ family ]


{-| A family needs a partner, and someone to join them to.
-}
dissolveIfEmpty : TieBreaker -> List FamilyId -> Document -> Document
dissolveIfEmpty tieBreaker families document =
    let
        empty : List FamilyId
        empty =
            toTree document
                |> .families
                |> List.filter
                    (\family ->
                        List.member family.id families
                            && (List.isEmpty family.partners || List.length family.partners + List.length family.children < 2)
                    )
                |> List.map .id
    in
    { document
        | families =
            List.foldl (\family -> Dict.update family (Maybe.map (revised tieBreaker identity >> markDeleted))) document.families empty
    }


markDeleted : Versioned a -> Versioned a
markDeleted element =
    { element | deleted = True }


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


type alias Change =
    { before : Document
    , after : Document
    }


revertUnlessChangedSince : TieBreaker -> Change -> Document -> ( Document, Change )
revertUnlessChangedSince tieBreaker change document =
    let
        revertIn : (Document -> Dict comparable (Versioned a)) -> Reverted comparable a
        revertIn field =
            revertElements tieBreaker (field change.after) (field change.before) (field document)

        name : Reverted Int String
        name =
            revertIn (.name >> Dict.singleton 0)

        people : Reverted PersonId Person
        people =
            revertIn .people

        families : Reverted FamilyId Partnership
        families =
            revertIn .families

        children : Reverted ( FamilyId, PersonId ) ChildPlace
        children =
            revertIn .children

        nameOrUnchanged : Dict Int (Versioned String) -> Versioned String
        nameOrUnchanged =
            Dict.get 0 >> Maybe.withDefault document.name
    in
    ( { name = nameOrUnchanged name.document, people = people.document, families = families.document, children = children.document }
    , { before = { name = nameOrUnchanged name.before, people = people.before, families = families.before, children = children.before }
      , after = { name = nameOrUnchanged name.after, people = people.after, families = families.after, children = children.after }
      }
    )


type alias Reverted comparable a =
    { document : Dict comparable (Versioned a)
    , before : Dict comparable (Versioned a)
    , after : Dict comparable (Versioned a)
    }


revertElements : TieBreaker -> Dict comparable (Versioned a) -> Dict comparable (Versioned a) -> Dict comparable (Versioned a) -> Reverted comparable a
revertElements tieBreaker after before currentElements =
    let
        revertTo : comparable -> Maybe (Versioned a) -> Versioned a -> Reverted comparable a -> Reverted comparable a
        revertTo key expectedCurrent original reverted =
            let
                current : Maybe (Versioned a)
                current =
                    Dict.get key reverted.document
            in
            if Maybe.map versionOf current == Maybe.map versionOf expectedCurrent then
                let
                    rewritten : Versioned a
                    rewritten =
                        { original | version = (Maybe.withDefault original current).version + 1, tieBreaker = tieBreaker }
                in
                { document = Dict.insert key rewritten reverted.document
                , before = Dict.update key (always expectedCurrent) reverted.before
                , after = Dict.insert key rewritten reverted.after
                }

            else
                reverted
    in
    Dict.merge
        (\key added -> revertTo key (Just added) { added | deleted = True })
        (\key changed original ->
            if versionOf changed == versionOf original then
                identity

            else
                revertTo key (Just changed) original
        )
        (\key removed -> revertTo key Nothing removed)
        after
        before
        { document = currentElements, before = Dict.empty, after = Dict.empty }


versionOf : Versioned a -> ( Int, TieBreaker )
versionOf element =
    ( element.version, element.tieBreaker )
