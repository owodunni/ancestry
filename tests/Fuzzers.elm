module Fuzzers exposing (Edit, FamilyEdit, applyEdits, applyFamilyEdit, date, editedDocument, edits, familyEdits, nthWrappingAround, someoneAndWayToRelate, tree, treeWithOneMarriageEach, treeWithSomeone, treeWithTwo, twoAndWayToRelate)

{-| Random family trees and documents for property tests.

Trees are always well formed, the way a real file is: every family member
is in the tree, nobody is their own ancestor or marries one, and each child
is born into at most one family. Cousins and other relatives may marry.

-}

import Date exposing (Date)
import Dict exposing (Dict)
import Document exposing (Document, Relative(..), Versioned)
import Fuzz exposing (Fuzzer)
import Set exposing (Set)
import Tree exposing (About, Death(..), Divorce(..), Event, Family, Marriage, Person, PersonId, Sex(..), Tree)


tree : Fuzzer Tree
tree =
    Fuzz.intRange 1 14
        |> Fuzz.andThen
            (\count ->
                Fuzz.map4
                    (\name about people families ->
                        { name = name
                        , about = about
                        , people = Dict.fromList (List.map (\p -> ( p.id, p )) people)
                        , families = bornIntoOneFamilyOnly families |> withoutMarryingAncestors
                        }
                    )
                    Fuzz.string
                    aboutTree
                    (Fuzz.sequence (List.map person (List.range 0 (count - 1))))
                    (Fuzz.listOfLengthBetween 0 count (familyWithChildrenListedAfterPartners count)
                        |> Fuzz.map (List.indexedMap (\index f -> { f | id = "f" ++ String.fromInt index }))
                    )
            )


{-| As the layout expects until it handles several marriages.
-}
treeWithOneMarriageEach : Fuzzer Tree
treeWithOneMarriageEach =
    Fuzz.map
        (\t ->
            { t
                | families =
                    filterMapGivenEarlier .partners
                        (\married f ->
                            if List.any (\partner -> Set.member partner married) f.partners then
                                Nothing

                            else
                                Just f
                        )
                        t.families
            }
        )
        tree


{-| A tree and one of the people in it.
-}
treeWithSomeone : Fuzzer ( Tree, PersonId )
treeWithSomeone =
    tree
        |> Fuzz.andThen (\t -> Fuzz.map (Tuple.pair t) (Fuzz.oneOfValues (Dict.keys t.people)))


{-| A tree and two of the people in it, sometimes the same one.
-}
treeWithTwo : Fuzzer ( Tree, PersonId, PersonId )
treeWithTwo =
    tree
        |> Fuzz.andThen
            (\t ->
                Fuzz.map2 (\a b -> ( t, a, b ))
                    (Fuzz.oneOfValues (Dict.keys t.people))
                    (Fuzz.oneOfValues (Dict.keys t.people))
            )


personId : Int -> PersonId
personId index =
    "p" ++ String.fromInt index


person : Int -> Fuzzer Person
person index =
    Fuzz.map (Person (personId index)) Fuzz.string
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap Fuzz.string
        |> Fuzz.andMap Fuzz.string
        |> Fuzz.andMap (Fuzz.maybe (Fuzz.oneOfValues [ Female, Male, OtherSex ]))
        |> Fuzz.andMap (Fuzz.maybe date)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap event
        |> Fuzz.andMap (Fuzz.oneOf [ Fuzz.constant Living, Fuzz.map Died event ])
        |> Fuzz.andMap event
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.intRange 0 20)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap Fuzz.bool
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)


{-| Mostly a year or a day, sometimes any words at all.
-}
date : Fuzzer Date
date =
    Fuzz.oneOf
        [ Fuzz.map Date.fromYear year
        , Fuzz.map2 (\words y -> Date.fromText (words ++ " " ++ String.fromInt y) |> Maybe.withDefault (Date.fromYear y))
            (Fuzz.oneOfValues [ "16 May", "about", "between 1400 and", "23 ..." ])
            year
        , Fuzz.map (Date.fromText >> Maybe.withDefault (Date.fromYear 1900)) Fuzz.string
        ]


year : Fuzzer Int
year =
    Fuzz.intRange 1500 2025


event : Fuzzer Event
event =
    Fuzz.map2 Event (Fuzz.maybe date) (Fuzz.maybe Fuzz.string)


marriage : Fuzzer Marriage
marriage =
    Fuzz.map4 Marriage
        (Fuzz.maybe date)
        (Fuzz.maybe Fuzz.string)
        (Fuzz.maybe Fuzz.string)
        (Fuzz.oneOf [ Fuzz.constant NotDivorced, Fuzz.map Divorced (Fuzz.maybe date) ])


aboutTree : Fuzzer About
aboutTree =
    Fuzz.map About (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)


familyWithChildrenListedAfterPartners : Int -> Fuzzer Family
familyWithChildrenListedAfterPartners count =
    let
        index : Fuzzer Int
        index =
            Fuzz.intRange 0 (count - 1)
    in
    Fuzz.map4
        (\partners married childPicks otherRecords ->
            let
                eldest : Int
                eldest =
                    List.maximum partners |> Maybe.withDefault 0
            in
            { id = ""
            , partners = List.map personId (unique partners)
            , marriage = married
            , otherRecords = otherRecords
            , children = List.filter (\pick -> pick > eldest) childPicks |> unique |> List.map personId
            }
        )
        (Fuzz.listOfLengthBetween 1 2 index)
        marriage
        (Fuzz.listOfLengthBetween 0 4 index)
        (Fuzz.maybe Fuzz.string)


unique : List comparable -> List comparable
unique =
    Set.fromList >> Set.toList


bornIntoOneFamilyOnly : List Family -> List Family
bornIntoOneFamilyOnly =
    filterMapGivenEarlier .children (\born f -> Just { f | children = List.filter (\c -> not (Set.member c born)) f.children })


{-| Decides on each family knowing the ids `used` by the families kept before it.
-}
filterMapGivenEarlier : (Family -> List PersonId) -> (Set PersonId -> Family -> Maybe Family) -> List Family -> List Family
filterMapGivenEarlier used decide families =
    List.foldl
        (\f ( kept, seen ) ->
            case decide seen f of
                Just keep ->
                    ( keep :: kept, List.foldl Set.insert seen (used keep) )

                Nothing ->
                    ( kept, seen )
        )
        ( [], Set.empty )
        families
        |> Tuple.first
        |> List.reverse


withoutMarryingAncestors : List Family -> List Family
withoutMarryingAncestors =
    List.foldl
        (\f kept ->
            let
                withIt : List Family
                withIt =
                    kept ++ [ f ]

                isAncestorOrDescendant : PersonId -> PersonId -> Bool
                isAncestorOrDescendant other partner =
                    other /= partner && Set.member other (Tree.directLine partner { name = "", about = Tree.unknownAbout, people = Dict.empty, families = withIt })

                marriesAncestor : Family -> Bool
                marriesAncestor { partners } =
                    List.any (\partner -> List.any (\other -> isAncestorOrDescendant other partner) partners) partners
            in
            if List.any marriesAncestor withIt then
                kept

            else
                withIt
        )
        []


{-| The tie-breaker decides the whole change, so equal versions and
tie-breakers mean equal elements, as with real random tie-breakers.
-}
type Edit
    = Rename Int
    | EditAbout Int
    | EditPerson Int Int
    | EditFamily Int Int
    | MoveChild Int Int


edits : Fuzzer (List Edit)
edits =
    Fuzz.list
        (Fuzz.map2 (\kind ( target, tieBreaker ) -> kind target tieBreaker)
            (Fuzz.oneOfValues [ \_ t -> Rename t, \_ t -> EditAbout t, EditPerson, EditFamily, MoveChild ])
            (Fuzz.pair (Fuzz.intRange 0 20) Fuzz.int)
        )


applyEdits : List Edit -> Document -> Document
applyEdits changes doc =
    List.foldl applyEdit doc changes


applyEdit : Edit -> Document -> Document
applyEdit edit doc =
    case edit of
        Rename tieBreaker ->
            { doc | name = revise tieBreaker False (\_ -> "Tree " ++ String.fromInt tieBreaker) doc.name }

        EditAbout tieBreaker ->
            { doc | about = revise tieBreaker False (\about -> { about | author = Just ("Author " ++ String.fromInt tieBreaker) }) doc.about }

        EditPerson target tieBreaker ->
            { doc
                | people =
                    updateNthKeyWrappingAround target (revise tieBreaker (modBy 4 tieBreaker == 0) (\p -> { p | given = "Given " ++ String.fromInt tieBreaker })) doc.people
            }

        EditFamily target tieBreaker ->
            { doc
                | families =
                    updateNthKeyWrappingAround target (revise tieBreaker (modBy 5 tieBreaker == 0) (\f -> { f | otherRecords = Just (String.fromInt tieBreaker) })) doc.families
            }

        MoveChild target tieBreaker ->
            { doc | children = updateNthKeyWrappingAround target (revise tieBreaker False (\_ -> { order = tieBreaker })) doc.children }


revise : Int -> Bool -> (a -> a) -> Versioned a -> Versioned a
revise tieBreaker deleted change element =
    { version = element.version + 1, tieBreaker = tieBreaker, deleted = deleted, value = change element.value }


nthWrappingAround : Int -> List a -> Maybe a
nthWrappingAround n items =
    List.drop (modBy (max 1 (List.length items)) n) items |> List.head


waysToRelate : PersonId -> Tree -> List Relative
waysToRelate id t =
    Parent
        :: ParentOfOnlyThem
        :: Spouse
        :: Sibling
        :: Child Nothing
        :: List.map (.id >> Just >> Child) (Tree.familiesOf id t)
        ++ List.map HalfSibling (Tree.parentsOf id t)


someoneAndWayToRelate : Fuzzer ( ( Tree, PersonId ), Relative )
someoneAndWayToRelate =
    treeWithSomeone |> Fuzz.andThen (\( t, id ) -> Fuzz.oneOfValues (waysToRelate id t) |> Fuzz.map (Tuple.pair ( t, id )))


twoAndWayToRelate : Fuzzer ( ( Tree, PersonId, PersonId ), Relative )
twoAndWayToRelate =
    treeWithTwo |> Fuzz.andThen (\( t, id, other ) -> Fuzz.oneOfValues (waysToRelate id t) |> Fuzz.map (Tuple.pair ( t, id, other )))


updateNthKeyWrappingAround : Int -> (v -> v) -> Dict comparable v -> Dict comparable v
updateNthKeyWrappingAround n change elements =
    case List.drop (modBy (max 1 (Dict.size elements)) n) (Dict.keys elements) of
        key :: _ ->
            Dict.update key (Maybe.map change) elements

        [] ->
            elements


editedDocument : Fuzzer Document
editedDocument =
    Fuzz.map2 (\t changes -> applyEdits changes (Document.fromTree t)) tree edits


{-| What a person does to a family from the editor, picking people and
families by position so that any sequence applies to any tree.
-}
type FamilyEdit
    = AddRelative Int Int
    | Link Int Int Int
    | Unlink Int Int
    | Delete Int


familyEdits : Fuzzer (List FamilyEdit)
familyEdits =
    let
        pick : Fuzzer Int
        pick =
            Fuzz.intRange 0 20
    in
    Fuzz.listOfLengthBetween 0
        12
        (Fuzz.oneOf
            [ Fuzz.map2 AddRelative pick pick
            , Fuzz.map3 Link pick pick pick
            , Fuzz.map2 Unlink pick pick
            , Fuzz.map Delete pick
            ]
        )


{-| An edit the tree has no room for changes nothing.
-}
applyFamilyEdit : Int -> FamilyEdit -> Document -> Document
applyFamilyEdit step edit document =
    let
        current : Tree
        current =
            Document.toTree document

        personAt : Int -> Maybe PersonId
        personAt n =
            nthWrappingAround n (Dict.keys current.people)

        relativeAt : Int -> PersonId -> Relative
        relativeAt n id =
            nthWrappingAround n (waysToRelate id current)
                |> Maybe.withDefault Spouse

        ids : Document.RandomIds
        ids =
            { person = "new-p" ++ String.fromInt step, family = "new-f" ++ String.fromInt step }

        orUnchanged : Maybe Document -> Document
        orUnchanged =
            Maybe.withDefault document
    in
    case edit of
        AddRelative kind who ->
            personAt who
                |> Maybe.andThen (\id -> Document.addRelative ids step (relativeAt kind id) id document |> Result.toMaybe)
                |> orUnchanged

        Link kind who whom ->
            Maybe.map2 (\id other -> Document.link step ids.family (relativeAt kind id) id other document |> Result.toMaybe) (personAt who) (personAt whom)
                |> Maybe.andThen identity
                |> orUnchanged

        Unlink family member ->
            nthWrappingAround family current.families
                |> Maybe.andThen (\f -> nthWrappingAround member (f.partners ++ f.children) |> Maybe.map (\id -> Document.unlink step f.id id document))
                |> orUnchanged

        Delete who ->
            personAt who
                |> Maybe.map (\id -> Document.deletePerson step id document)
                |> orUnchanged
