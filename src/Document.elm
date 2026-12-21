module Document exposing
    ( Change
    , ChildPlace
    , Document
    , LinkProblem(..)
    , NewIds
    , Partnership
    , Relative(..)
    , TieBreaker
    , Versioned
    , addPerson
    , addRelative
    , carryForward
    , childrenByFamily
    , deletePerson
    , emptyTree
    , fromTree
    , imported
    , isRelated
    , link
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
import Set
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


{-| A tree with nobody in it yet.
-}
emptyTree : String -> Document
emptyTree name =
    fromTree { name = name, people = Dict.empty, families = [] }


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
            { document | people = Dict.insert ids.person (created tieBreaker (unnamed ids.person surname livingIfAnchorIs)) document.people }
    in
    Dict.get id (live document.people)
        |> Maybe.andThen (\anchor -> link tieBreaker ids.family relative id ids.person (withRelative anchor) |> Result.toMaybe)


{-| Someone new with no relatives yet, such as the first person in a tree.
-}
addPerson : TieBreaker -> PersonId -> Document -> Document
addPerson tieBreaker id document =
    { document | people = Dict.insert id (created tieBreaker (unnamed id "" Living)) document.people }


unnamed : PersonId -> String -> Death -> Person
unnamed id surname death =
    { id = id
    , given = ""
    , surname = surname
    , birthSurname = surname
    , born = Nothing
    , birthPlace = Nothing
    , death = death
    , occupation = Nothing
    , photoUrl = Nothing
    , story = Nothing
    , sources = 0
    , featured = False
    }


{-| Why two people cannot be linked as asked.
-}
type LinkProblem
    = SamePerson
    | NotInTree
    | AlreadyRelated
    | HasTwoParents
    | HasParents
    | NoParentsKnown
    | NotTheirFamily
    | TanglesTheLine


{-| Makes `other` the person's parent, spouse, sibling or child, keeping the
tree as a real family is (`Tree.wellFormed`). A new family, if one is
needed, gets `newFamily` as its id.

A parent who has one family takes the person into it as a child; a spouse
joins a family the person heads alone, or one the spouse does. Either falls
back to a family of their own if joining would tangle the line, say by
making someone the parent of their own spouse.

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
                | families = Dict.insert newFamily (created tieBreaker { partners = partners, married = Nothing }) document.families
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

        headedAlone : PersonId -> Maybe Family
        headedAlone partner =
            Tree.familiesOf partner tree |> List.filter (\family -> family.partners == [ partner ]) |> List.head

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
            Set.isEmpty (Set.diff afterwards.families before.families)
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
            -- Ways to make the link, best first; the first that leaves the line untangled wins.
            linked : Result LinkProblem (List Document)
            linked =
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
                        case ( Tree.birthFamily id tree, Tree.familiesOf other tree ) of
                            ( Just family, _ ) ->
                                if List.length family.partners < 2 then
                                    Ok [ addPartner other family.id ]

                                else
                                    Err HasTwoParents

                            ( Nothing, [ family ] ) ->
                                Ok [ addChild id family.id, startFamily [ other ] [ id ] ]

                            ( Nothing, _ ) ->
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

                    Child family ->
                        if Tree.birthFamily other tree /= Nothing then
                            Err HasParents

                        else
                            case family of
                                Just theirs ->
                                    if List.any (\f -> f.id == theirs) (Tree.familiesOf id tree) then
                                        Ok [ addChild other theirs ]

                                    else
                                        Err NotTheirFamily

                                Nothing ->
                                    Ok [ startFamily [ id ] [ other ] ]
        in
        Result.andThen firstUntangled linked


{-| Whether `other` is already the person's parent, spouse, sibling or
child, in any family.
-}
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

        Spouse ->
            together .partners .partners

        Sibling ->
            together .children .children

        Child _ ->
            together .partners .children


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
    in
    { people = carry .people
    , families = carry .families
    , children = carry .children
    , name =
        if versionOf reverse.after.name /= versionOf reverse.before.name && versionOf document.name == versionOf undone.before.name then
            reverse.after.name

        else
            document.name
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
