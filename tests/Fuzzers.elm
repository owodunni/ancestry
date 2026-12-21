module Fuzzers exposing (Edit, applyEdits, document, edits, tree, treeWithOneMarriageEach, treeWithSomeone)

{-| Random family trees and documents for property tests.

Trees are always well formed, the way a real file is: every family member
is in the tree, nobody is their own ancestor or marries one, and each child
is born into at most one family. Cousins and other relatives may marry.

-}

import Dict exposing (Dict)
import Document exposing (Document, Versioned)
import Fuzz exposing (Fuzzer)
import Set
import Tree exposing (Death(..), Family, Person, PersonId, Tree)


tree : Fuzzer Tree
tree =
    Fuzz.intRange 1 14
        |> Fuzz.andThen
            (\count ->
                Fuzz.map3
                    (\name people families ->
                        { name = name
                        , people = Dict.fromList (List.map (\p -> ( p.id, p )) people)
                        , families = bornIntoOneFamilyOnly families |> withoutMarryingAncestors
                        }
                    )
                    Fuzz.string
                    (Fuzz.sequence (List.map person (List.range 0 (count - 1))))
                    (Fuzz.listOfLengthBetween 0 count (family count)
                        |> Fuzz.map (List.indexedMap (\index f -> { f | id = "f" ++ String.fromInt index }))
                    )
            )


{-| A tree where nobody is a partner in more than one family, as the layout
expects until it handles several marriages.
-}
treeWithOneMarriageEach : Fuzzer Tree
treeWithOneMarriageEach =
    Fuzz.map
        (\t ->
            { t
                | families =
                    List.foldl
                        (\f ( kept, married ) ->
                            if List.any (\partner -> Set.member partner married) f.partners then
                                ( kept, married )

                            else
                                ( f :: kept, List.foldl Set.insert married f.partners )
                        )
                        ( [], Set.empty )
                        t.families
                        |> Tuple.first
                        |> List.reverse
            }
        )
        tree


{-| A tree and one of the people in it.
-}
treeWithSomeone : Fuzzer ( Tree, PersonId )
treeWithSomeone =
    tree
        |> Fuzz.andThen (\t -> Fuzz.map (Tuple.pair t) (Fuzz.oneOfValues (Dict.keys t.people)))


personId : Int -> PersonId
personId index =
    "p" ++ String.fromInt index


person : Int -> Fuzzer Person
person index =
    Fuzz.constant
        (\given surname birthSurname born birthPlace death occupation photoUrl story sources featured ->
            { id = personId index
            , given = given
            , surname = surname
            , birthSurname = birthSurname
            , born = born
            , birthPlace = birthPlace
            , death = death
            , occupation = occupation
            , photoUrl = photoUrl
            , story = story
            , sources = sources
            , featured = featured
            }
        )
        |> Fuzz.andMap Fuzz.string
        |> Fuzz.andMap Fuzz.string
        |> Fuzz.andMap Fuzz.string
        |> Fuzz.andMap (Fuzz.maybe year)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap deathOrLiving
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.maybe Fuzz.string)
        |> Fuzz.andMap (Fuzz.intRange 0 20)
        |> Fuzz.andMap Fuzz.bool


year : Fuzzer Int
year =
    Fuzz.intRange 1500 2025


deathOrLiving : Fuzzer Death
deathOrLiving =
    Fuzz.oneOf
        [ Fuzz.constant Living
        , Fuzz.map2 (\y place -> Died { year = y, place = place }) (Fuzz.maybe year) (Fuzz.maybe Fuzz.string)
        ]


{-| One or two partners and children who all come later in the list than
the partners, so that nobody can be their own ancestor. The id is set by
`tree`.
-}
family : Int -> Fuzzer Family
family count =
    Fuzz.map4
        (\first second married childPicks ->
            let
                partners : List Int
                partners =
                    Set.toList (Set.fromList (first :: List.filterMap identity [ second ]))

                eldest : Int
                eldest =
                    List.maximum partners |> Maybe.withDefault 0
            in
            { id = ""
            , partners = List.map personId partners
            , married = married
            , children =
                childPicks
                    |> List.filter (\pick -> pick > eldest)
                    |> Set.fromList
                    |> Set.toList
                    |> List.map personId
            }
        )
        (Fuzz.intRange 0 (count - 1))
        (Fuzz.maybe (Fuzz.intRange 0 (count - 1)))
        (Fuzz.maybe year)
        (Fuzz.listOfLengthBetween 0 4 (Fuzz.intRange 0 (count - 1)))


bornIntoOneFamilyOnly : List Family -> List Family
bornIntoOneFamilyOnly families =
    List.foldl
        (\f ( kept, born ) ->
            let
                children : List PersonId
                children =
                    List.filter (\c -> not (Set.member c born)) f.children
            in
            ( { f | children = children } :: kept, List.foldl Set.insert born children )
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

                asTree : Tree
                asTree =
                    { name = "", people = Dict.empty, families = withIt }

                marriesAncestor : Family -> Bool
                marriesAncestor { partners } =
                    List.any (\partner -> List.any (\other -> other /= partner && Set.member other (Tree.directLine partner asTree)) partners) partners
            in
            if List.any marriesAncestor withIt then
                kept

            else
                withIt
        )
        []


{-| A change one copy of a document makes. Everything about the change
follows from its tie-breaker, so two copies that reach the same version with
the same tie-breaker hold the same element, as they would with real random
tie-breakers.
-}
type Edit
    = Rename Int
    | EditPerson Int Int
    | EditFamily Int Int
    | MoveChild Int Int


edits : Fuzzer (List Edit)
edits =
    Fuzz.list
        (Fuzz.map2 (\kind ( target, tieBreaker ) -> kind target tieBreaker)
            (Fuzz.oneOfValues [ \_ t -> Rename t, EditPerson, EditFamily, MoveChild ])
            (Fuzz.pair (Fuzz.intRange 0 20) Fuzz.int)
        )


applyEdits : List Edit -> Document -> Document
applyEdits changes doc =
    List.foldl applyEdit doc changes


applyEdit : Edit -> Document -> Document
applyEdit edit doc =
    case edit of
        Rename tieBreaker ->
            { doc | name = revise tieBreaker (\_ -> "Tree " ++ String.fromInt tieBreaker) doc.name }

        EditPerson target tieBreaker ->
            { doc
                | people =
                    updateNth target
                        (revise tieBreaker (\p -> { p | given = "Given " ++ String.fromInt tieBreaker })
                            >> (\element -> { element | deleted = modBy 4 tieBreaker == 0 })
                        )
                        doc.people
            }

        EditFamily target tieBreaker ->
            { doc
                | families =
                    updateNth target
                        (revise tieBreaker (\f -> { f | married = Just tieBreaker })
                            >> (\element -> { element | deleted = modBy 5 tieBreaker == 0 })
                        )
                        doc.families
            }

        MoveChild target tieBreaker ->
            { doc | children = updateNth target (revise tieBreaker (\_ -> { order = tieBreaker })) doc.children }


revise : Int -> (a -> a) -> Versioned a -> Versioned a
revise tieBreaker change element =
    { element | version = element.version + 1, tieBreaker = tieBreaker, value = change element.value }


{-| Change the element at this place in key order, counting round, so any
number picks something when there is anything to pick.
-}
updateNth : Int -> (v -> v) -> Dict comparable v -> Dict comparable v
updateNth n change elements =
    case List.drop (modBy (max 1 (Dict.size elements)) n) (Dict.keys elements) of
        key :: _ ->
            Dict.update key (Maybe.map change) elements

        [] ->
            elements


{-| A document that has been edited since it was imported.
-}
document : Fuzzer Document
document =
    Fuzz.map2 (\t changes -> applyEdits changes (Document.fromTree t)) tree edits
