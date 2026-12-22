module Document exposing
    ( Change
    , ChildPlace
    , Document
    , LinkProblem(..)
    , Partnership
    , RandomIds
    , Relative(..)
    , TieBreaker
    , Versioned
    , addPerson
    , addRelative
    , carryForward
    , childrenByFamily
    , deletePerson
    , empty
    , fromTree
    , imported
    , isParent
    , isRelated
    , link
    , randomIds
    , randomTieBreaker
    , reconcile
    , rename
    , revertUnlessChangedSince
    , toTree
    , unlink
    , updateAbout
    , updateFamily
    , updatePerson
    )

{-| A tree that two copies can always be reconciled into, as in Excalidraw:
the newer version of each element wins, and deleted elements are kept so
that a deletion outranks older copies.
-}

import Dict exposing (Dict)
import Random
import Set
import Tree exposing (About, Death(..), Family, FamilyId, Marriage, Person, PersonId, Tree)


type alias Document =
    { name : Versioned String
    , about : Versioned About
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
    , marriage : Marriage
    , unreadGedcom : Maybe String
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
    , about = imported tree.about
    , people = Dict.map (\_ p -> imported p) tree.people
    , families =
        tree.families
            |> List.map (\family -> ( family.id, imported { partners = family.partners, marriage = family.marriage, unreadGedcom = family.unreadGedcom } ))
            |> Dict.fromList
    , children =
        tree.families
            |> List.concatMap
                (\family -> List.indexedMap (\order child -> ( ( family.id, child ), imported { order = order } )) family.children)
            |> Dict.fromList
    }


empty : String -> Document
empty name =
    fromTree { name = name, about = Tree.unknownAbout, people = Dict.empty, families = [] }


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
    , about = document.about.value
    , people = people
    , families =
        live document.families
            |> Dict.toList
            |> List.map
                (\( id, partnership ) ->
                    { id = id
                    , partners = List.filter (\p -> Dict.member p people) partnership.partners
                    , marriage = partnership.marriage
                    , children = Dict.get id children |> Maybe.withDefault [] |> liveChildren
                    , unreadGedcom = partnership.unreadGedcom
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


rename : TieBreaker -> String -> Document -> Document
rename tieBreaker name document =
    case Tree.trimmedUnlessBlank name of
        Just newName ->
            { document | name = revised tieBreaker (\_ -> newName) document.name }

        Nothing ->
            document


updateAbout : TieBreaker -> (About -> About) -> Document -> Document
updateAbout tieBreaker change document =
    { document | about = revised tieBreaker change document.about }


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
    | ParentOfOnlyThem
    | Spouse
    | Sibling
    | HalfSiblingThrough PersonId
    | ChildIn FamilyId
    | ChildOfThemAlone


type alias RandomIds =
    { person : PersonId
    , family : FamilyId
    }


randomIds : Random.Generator RandomIds
randomIds =
    let
        randomId : String -> Random.Generator String
        randomId prefix =
            Random.map2 (\high low -> prefix ++ String.padLeft 8 '0' (hex "" high) ++ String.padLeft 8 '0' (hex "" low))
                (Random.int 0 Random.maxInt)
                (Random.int 0 Random.maxInt)
    in
    Random.map2 RandomIds (randomId "p") (randomId "f")


hex : String -> Int -> String
hex digits n =
    let
        withLast : String
        withLast =
            String.slice (modBy 16 n) (modBy 16 n + 1) "0123456789abcdef" ++ digits
    in
    if n < 16 then
        withLast

    else
        hex withLast (n // 16)


addRelative : RandomIds -> TieBreaker -> Relative -> PersonId -> Document -> Result LinkProblem Document
addRelative ids tieBreaker relative id document =
    let
        withRelative : Person -> Document
        withRelative anchor =
            let
                presumedDeath : Death
                presumedDeath =
                    if anchor.death == Living && not (isParent relative) then
                        Living

                    else
                        Died Tree.unknownDeathAndBurial

                surname : String
                surname =
                    case relative of
                        Spouse ->
                            ""

                        ChildIn _ ->
                            anchor.surname

                        ChildOfThemAlone ->
                            anchor.surname

                        _ ->
                            anchor.birthSurname
            in
            { document | people = Dict.insert ids.person (created tieBreaker (newPerson ids.person surname presumedDeath)) document.people }
    in
    Dict.get id (live document.people)
        |> Result.fromMaybe NotInTree
        |> Result.andThen (\anchor -> link tieBreaker ids.family relative id ids.person (withRelative anchor))


addPerson : TieBreaker -> PersonId -> Document -> Document
addPerson tieBreaker id document =
    { document | people = Dict.insert id (created tieBreaker (newPerson id "" Living)) document.people }


newPerson : PersonId -> String -> Death -> Person
newPerson id surname death =
    let
        blank : Person
        blank =
            Tree.unnamed id
    in
    { blank | surname = surname, birthSurname = surname, death = death }


type LinkProblem
    = SamePerson
    | NotInTree
    | AlreadyRelated
    | HasTwoParents
    | HasParents
    | NoParentsKnown
    | NotTheirFamily
    | NotTheirParent
    | TanglesTheLine


{-| A parent who has one family takes the person into it as a child; a spouse
joins a family the person heads alone, or one the spouse does. Either falls
back to a family of their own if joining would tangle the line, say by
making someone the parent of their own spouse.

A parent of only them, not of the siblings they share a known parent with,
moves them out to a family of that parent and the new one: the siblings
become half siblings.

-}
link : TieBreaker -> FamilyId -> Relative -> PersonId -> PersonId -> Document -> Result LinkProblem Document
link tieBreaker newFamily relative id other document =
    let
        tree : Tree
        tree =
            toTree document

        startFamily : List PersonId -> List PersonId -> Document
        startFamily partners children =
            { document
                | families = Dict.insert newFamily (created tieBreaker { partners = partners, marriage = Tree.unknownMarriage, unreadGedcom = Nothing }) document.families
                , children =
                    List.indexedMap (\order child -> ( ( newFamily, child ), created tieBreaker { order = order } )) children
                        |> List.foldl (\( key, place ) -> Dict.insert key place) document.children
            }

        addPartner : PersonId -> FamilyId -> Document
        addPartner partner family =
            updateFamily tieBreaker family (\partnership -> { partnership | partners = partnership.partners ++ [ partner ] }) document

        addChild : PersonId -> FamilyId -> Document
        addChild child family =
            let
                nextOrder : Int
                nextOrder =
                    Dict.get family (childrenByFamily document)
                        |> Maybe.withDefault []
                        |> List.map (\( _, place ) -> place.value.order + 1)
                        |> List.maximum
                        |> Maybe.withDefault 0
            in
            -- A child taken out and put back again revises the old place, so that it outranks the taking out.
            { document
                | children =
                    Dict.update ( family, child )
                        (\place ->
                            case place of
                                Just old ->
                                    Just (revised tieBreaker (\_ -> { order = nextOrder }) { old | deleted = False })

                                Nothing ->
                                    Just (created tieBreaker { order = nextOrder })
                        )
                        document.children
            }

        withoutChild : PersonId -> FamilyId -> Document -> Document
        withoutChild child family base =
            { base | children = Dict.update ( family, child ) (Maybe.map (deletedBy tieBreaker)) base.children }

        familyOf : List PersonId -> Maybe Family
        familyOf partners =
            List.filter (\family -> List.sort family.partners == List.sort partners) tree.families |> List.head

        childOf : List PersonId -> PersonId -> Document
        childOf parents child =
            case familyOf parents of
                Just family ->
                    addChild child family.id

                Nothing ->
                    startFamily parents [ child ]

        headedAlone : PersonId -> Maybe Family
        headedAlone partner =
            familyOf [ partner ]

        before : Tree.Tangles
        before =
            Tree.tangles tree

        untangles : Document -> Bool
        untangles after =
            let
                afterwards : Tree.Tangles
                afterwards =
                    Tree.tangles (toTree after)
            in
            Set.isEmpty (Set.diff afterwards.marriedInOwnLine before.marriedInOwnLine)
                && Set.isEmpty (Set.diff afterwards.inLoops before.inLoops)

        firstUntangled : List Document -> Result LinkProblem Document
        firstUntangled candidates =
            List.filter untangles candidates
                |> List.head
                |> Result.fromMaybe TanglesTheLine
    in
    if id == other then
        Err SamePerson

    else if not (Dict.member id tree.people && Dict.member other tree.people) then
        Err NotInTree

    else if isRelated relative id other tree then
        Err AlreadyRelated

    else
        let
            candidatesBestFirst : Result LinkProblem (List Document)
            candidatesBestFirst =
                case relative of
                    Spouse ->
                        Ok
                            (List.filterMap identity
                                [ headedAlone id |> Maybe.map (.id >> addPartner other)
                                , headedAlone other |> Maybe.map (.id >> addPartner id)
                                , Just (startFamily [ id, other ] [])
                                ]
                            )

                    Parent ->
                        case ( Tree.birthFamily id tree, Tree.familiesAsPartner other tree ) of
                            ( Just family, _ ) ->
                                if List.length family.partners < 2 then
                                    Ok [ addPartner other family.id ]

                                else
                                    Err HasTwoParents

                            ( Nothing, [ family ] ) ->
                                Ok [ addChild id family.id, startFamily [ other ] [ id ] ]

                            ( Nothing, _ ) ->
                                Ok [ startFamily [ other ] [ id ] ]

                    ParentOfOnlyThem ->
                        case Tree.birthFamily id tree of
                            Just family ->
                                case ( family.partners, family.children ) of
                                    ( [ knownParent ], _ :: _ :: _ ) ->
                                        Ok [ childOf [ knownParent, other ] id |> withoutChild id family.id ]

                                    ( [ _ ], _ ) ->
                                        Ok [ addPartner other family.id ]

                                    _ ->
                                        Err HasTwoParents

                            Nothing ->
                                Ok [ startFamily [ other ] [ id ] ]

                    Sibling ->
                        case ( Tree.birthFamily id tree, Tree.birthFamily other tree ) of
                            ( Just family, Nothing ) ->
                                Ok [ addChild other family.id ]

                            ( Nothing, Just family ) ->
                                Ok [ addChild id family.id ]

                            ( Just _, Just _ ) ->
                                Err HasParents

                            ( Nothing, Nothing ) ->
                                Err NoParentsKnown

                    HalfSiblingThrough parent ->
                        if not (List.member parent (Tree.parentsOf id tree)) then
                            Err NotTheirParent

                        else if Tree.birthFamily other tree /= Nothing then
                            Err HasParents

                        else
                            Ok [ childOf [ parent ] other ]

                    ChildIn family ->
                        if Tree.birthFamily other tree /= Nothing then
                            Err HasParents

                        else if List.any (\f -> f.id == family) (Tree.familiesAsPartner id tree) then
                            Ok [ addChild other family ]

                        else
                            Err NotTheirFamily

                    ChildOfThemAlone ->
                        if Tree.birthFamily other tree /= Nothing then
                            Err HasParents

                        else
                            Ok [ childOf [ id ] other ]
        in
        Result.andThen firstUntangled candidatesBestFirst


isRelated : Relative -> PersonId -> PersonId -> Tree -> Bool
isRelated relative id other tree =
    let
        together : (Family -> List PersonId) -> (Family -> List PersonId) -> Bool
        together first second =
            List.any (\family -> List.member id (first family) && List.member other (second family)) tree.families
    in
    case relative of
        Parent ->
            together .children .partners

        ParentOfOnlyThem ->
            together .children .partners

        Spouse ->
            together .partners .partners

        Sibling ->
            together .children .children

        HalfSiblingThrough parent ->
            List.all (\child -> List.member parent (Tree.parentsOf child tree)) [ id, other ]

        ChildIn _ ->
            together .partners .children

        ChildOfThemAlone ->
            together .partners .children


isParent : Relative -> Bool
isParent relative =
    List.member relative [ Parent, ParentOfOnlyThem ]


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
    { document | people = Dict.update id (Maybe.map (deletedBy tieBreaker)) document.people }
        |> dissolveFamiliesJoiningNobody tieBreaker theirFamilies


unlink : TieBreaker -> FamilyId -> PersonId -> Document -> Document
unlink tieBreaker family id document =
    let
        withoutPartner : Document
        withoutPartner =
            if Maybe.map (.value >> .partners >> List.member id) (Dict.get family document.families) == Just True then
                updateFamily tieBreaker family (\p -> { p | partners = List.filter ((/=) id) p.partners }) document

            else
                document
    in
    { withoutPartner | children = Dict.update ( family, id ) (Maybe.map (deletedBy tieBreaker)) withoutPartner.children }
        |> dissolveFamiliesJoiningNobody tieBreaker [ family ]


dissolveFamiliesJoiningNobody : TieBreaker -> List FamilyId -> Document -> Document
dissolveFamiliesJoiningNobody tieBreaker families document =
    let
        joiningNobody : List FamilyId
        joiningNobody =
            toTree document
                |> .families
                |> List.filter (\family -> List.member family.id families && not (Tree.joinsSomeone family))
                |> List.map .id
    in
    { document | families = List.foldl (\family -> Dict.update family (Maybe.map (deletedBy tieBreaker))) document.families joiningNobody }


created : TieBreaker -> a -> Versioned a
created tieBreaker value =
    { version = 1, tieBreaker = tieBreaker, deleted = False, value = value }


deletedBy : TieBreaker -> Versioned a -> Versioned a
deletedBy tieBreaker element =
    revised tieBreaker identity { element | deleted = True }


reconcile : Document -> Document -> Document
reconcile ours theirs =
    { name = newer ours.name theirs.name
    , about = newer ours.about theirs.about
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

        revertOne : (Document -> Versioned a) -> { document : Versioned a, before : Versioned a, after : Versioned a }
        revertOne field =
            let
                reverted : Reverted Int a
                reverted =
                    revertIn (field >> Dict.singleton 0)

                orUnchanged : Dict Int (Versioned a) -> Versioned a
                orUnchanged =
                    Dict.get 0 >> Maybe.withDefault (field document)
            in
            { document = orUnchanged reverted.document, before = orUnchanged reverted.before, after = orUnchanged reverted.after }

        name : { document : Versioned String, before : Versioned String, after : Versioned String }
        name =
            revertOne .name

        people : Reverted PersonId Person
        people =
            revertIn .people

        families : Reverted FamilyId Partnership
        families =
            revertIn .families

        children : Reverted ( FamilyId, PersonId ) ChildPlace
        children =
            revertIn .children

        about : { document : Versioned About, before : Versioned About, after : Versioned About }
        about =
            revertOne .about
    in
    ( { name = name.document
      , about = about.document
      , people = people.document
      , families = families.document
      , children = children.document
      }
    , { before =
            { name = name.before
            , about = about.before
            , people = people.before
            , families = families.before
            , children = children.before
            }
      , after =
            { name = name.after
            , about = about.after
            , people = people.after
            , families = families.after
            , children = children.after
            }
      }
    )


{-| After `undone` was reverted by writing `reverse`, tells another step
that still has an element as `undone` found it that it now has the version
`reverse` wrote, on both sides of the step, so that our own undo is not
taken for someone else's change.
-}
carryForward : Change -> Change -> Change -> Change
carryForward undone reverse change =
    { before = carryInto undone reverse change.before
    , after = carryInto undone reverse change.after
    }


carryInto : Change -> Change -> Document -> Document
carryInto undone reverse document =
    let
        carry : (Document -> Dict comparable (Versioned a)) -> Dict comparable (Versioned a)
        carry field =
            Dict.foldl
                (\key rewritten elements ->
                    case ( Dict.get key elements, Dict.get key (field undone.before) ) of
                        ( Just held, Just found ) ->
                            if versionOf held == versionOf found then
                                Dict.insert key rewritten elements

                            else
                                elements

                        _ ->
                            elements
                )
                (field document)
                (field reverse.after)

        carryOne : (Document -> Versioned a) -> Versioned a
        carryOne field =
            if versionOf (field reverse.after) /= versionOf (field reverse.before) && versionOf (field document) == versionOf (field undone.before) then
                field reverse.after

            else
                field document
    in
    { people = carry .people
    , families = carry .families
    , children = carry .children
    , name = carryOne .name
    , about = carryOne .about
    }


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
