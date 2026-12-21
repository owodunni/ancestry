module DocumentTest exposing (suite)

import Dict exposing (Dict)
import Document exposing (Document, NewIds, Relative(..))
import Expect
import Fuzz exposing (Fuzzer)
import Fuzzers
import Random
import Sample
import Set
import Test exposing (Test)
import Tree exposing (Family, PersonId, Tree)


suite : Test
suite =
    Test.describe "Document"
        [ Test.test "a tree comes back out as it went in" <|
            \() ->
                Document.toTree Sample.document
                    |> Expect.equal (sortedFamilies Sample.tree)
        , Test.test "every imported element starts at version 1 with no tie-breaker, so two imports of one file are the same" <|
            \() ->
                List.concat
                    [ Dict.values Sample.document.people |> List.map (\p -> ( p.version, p.tieBreaker ))
                    , Dict.values Sample.document.families |> List.map (\family -> ( family.version, family.tieBreaker ))
                    , Dict.values Sample.document.children |> List.map (\place -> ( place.version, place.tieBreaker ))
                    ]
                    |> List.all ((==) ( 1, 0 ))
                    |> Expect.equal True
        , Test.test "changing someone raises their version and changes only them" <|
            \() ->
                Sample.document
                    |> feature 7 "rose"
                    |> Expect.all
                        [ \document -> Dict.get "rose" document.people |> Maybe.map (\rose -> ( rose.version, rose.value.featured )) |> Expect.equal (Just ( 2, True ))
                        , \document -> Dict.remove "rose" document.people |> Expect.equal (Dict.remove "rose" Sample.document.people)
                        ]
        , Test.test "the later change wins, whichever copy has it" <|
            \() ->
                let
                    changed : Document
                    changed =
                        feature 7 "rose" Sample.document
                in
                [ Document.reconcile Sample.document changed, Document.reconcile changed Sample.document ]
                    |> Expect.equal [ changed, changed ]
        , Test.test "changes to different people in two copies are both kept" <|
            \() ->
                Document.reconcile (feature 7 "rose" Sample.document) (feature 8 "albert" Sample.document)
                    |> Document.toTree
                    |> Sample.featured
                    |> Expect.equal [ "albert", "lily", "rose", "william" ]
        , Test.fuzz (Fuzz.pair Fuzz.int (Fuzz.intAtLeast 1)) "two changes from the same version settle the same way on both copies" <|
            \( ourTieBreaker, gap ) ->
                let
                    ours : Document
                    ours =
                        feature ourTieBreaker "rose" Sample.document

                    theirs : Document
                    theirs =
                        Document.updatePerson (ourTieBreaker + gap) "rose" (\p -> { p | given = "Rosie" }) Sample.document
                in
                Document.reconcile ours theirs
                    |> Expect.equal (Document.reconcile theirs ours)
        , Test.test "children added to one family in two copies are both kept" <|
            \() ->
                Document.reconcile (withChild "samuel" Sample.document) (withChild "grace" Sample.document)
                    |> Document.toTree
                    |> .families
                    |> List.filter (\family -> family.id == "grace-david")
                    |> List.map .children
                    |> Expect.equal [ [ "lily", "grace", "samuel" ] ]
        , Test.test "a deletion outranks the older copy, and takes their links with them" <|
            \() ->
                let
                    withoutAlbert : Document
                    withoutAlbert =
                        Sample.document |> (\document -> { document | people = Dict.update "albert" (Maybe.map (\p -> { p | version = p.version + 1, deleted = True })) document.people })
                in
                Document.reconcile Sample.document withoutAlbert
                    |> Document.toTree
                    |> Expect.all
                        [ Tree.person "albert" >> Expect.equal Nothing
                        , .families
                            >> List.concatMap (\family -> family.partners ++ family.children)
                            >> List.member "albert"
                            >> Expect.equal False
                        ]
        , Test.describe "any copies of one document, however edited"
            [ Test.fuzz threeCopiesEditedApart "reconcile to the same document in either order" <|
                \{ ours, theirs } ->
                    Document.reconcile ours theirs
                        |> Expect.equal (Document.reconcile theirs ours)
            , Test.fuzz threeCopiesEditedApart "reconcile to the same document however they are grouped" <|
                \{ ours, theirs, third } ->
                    Document.reconcile (Document.reconcile ours theirs) third
                        |> Expect.equal (Document.reconcile ours (Document.reconcile theirs third))
            , Test.fuzz threeCopiesEditedApart "reconciled with themselves change nothing" <|
                \{ ours } ->
                    Document.reconcile ours ours
                        |> Expect.equal ours
            , Test.fuzz threeCopiesEditedApart "lose none of their changes when reconciled with the copy they started from" <|
                \{ original, ours } ->
                    [ Document.reconcile ours original, Document.reconcile original ours ]
                        |> Expect.equal [ ours, ours ]
            , Test.fuzz threeCopiesEditedApart "keep the newest version of every person" <|
                \{ ours, theirs } ->
                    versions (Document.reconcile ours theirs)
                        |> Expect.equal (Dict.map (\id v -> max v (Dict.get id (versions theirs) |> Maybe.withDefault 0)) (versions ours))
            ]
        , addingAndRemoving
        , Test.fuzz Fuzzers.tree "any tree comes back out as it went in" <|
            \tree ->
                Document.toTree (Document.fromTree tree)
                    |> Expect.equal (sortedFamilies tree)
        ]


sortedFamilies : Tree -> Tree
sortedFamilies tree =
    { tree | families = List.sortBy .id tree.families }


feature : Document.TieBreaker -> PersonId -> Document -> Document
feature tieBreaker id =
    Sample.setFeatured tieBreaker id True


withChild : PersonId -> Document -> Document
withChild child document =
    { document
        | children =
            Dict.insert ( "grace-david", child )
                (Document.imported { order = 1 })
                document.children
    }


versions : Document -> Dict PersonId Int
versions document =
    Dict.map (\_ p -> p.version) document.people


type alias Copies =
    { original : Document
    , ours : Document
    , theirs : Document
    , third : Document
    }


threeCopiesEditedApart : Fuzzer Copies
threeCopiesEditedApart =
    Fuzz.map2
        (\tree ( ourEdits, theirEdits, thirdEdits ) ->
            let
                original : Document
                original =
                    Document.fromTree tree
            in
            { original = original
            , ours = Fuzzers.applyEdits ourEdits original
            , theirs = Fuzzers.applyEdits theirEdits original
            , third = Fuzzers.applyEdits thirdEdits original
            }
        )
        Fuzzers.tree
        (Fuzz.triple Fuzzers.edits Fuzzers.edits Fuzzers.edits)


addingAndRemoving : Test
addingAndRemoving =
    Test.describe "adding and removing"
        [ Test.fuzz (Fuzz.pair Fuzzers.treeWithSomeone relative) "a new relative is related as asked, and the tree stays well formed" <|
            \( ( tree, id ), asked ) ->
                case Document.addRelative newIds 7 asked id (Document.fromTree tree) |> Maybe.map Document.toTree of
                    Just added ->
                        Expect.all
                            [ \_ -> Tree.person newIds.person added |> Maybe.map .given |> Expect.equal (Just "")
                            , \_ -> isRelated asked id newIds.person added |> Expect.equal True
                            , \_ -> wellFormed added |> Expect.equal True
                            , \_ -> Dict.remove newIds.person added.people |> Expect.equal tree.people
                            ]
                            ()

                    Nothing ->
                        Tree.birthFamily id tree
                            |> Maybe.map (.partners >> List.length)
                            |> Expect.equal
                                (case asked of
                                    Parent ->
                                        Just 2

                                    _ ->
                                        Nothing
                                )
        , Test.test "a third parent cannot be added, nor a sibling to someone without parents" <|
            \() ->
                [ Document.addRelative newIds 7 Parent "albert" Sample.document
                , Document.addRelative newIds 7 Sibling "thomas" Sample.document
                , Document.addRelative newIds 7 (Child (Just "thomas-ellen")) "albert" Sample.document
                ]
                    |> Expect.equal [ Nothing, Nothing, Nothing ]
        , Test.test "a child goes after the family's other children" <|
            \() ->
                Document.addRelative newIds 7 (Child (Just "thomas-ellen")) "thomas" Sample.document
                    |> Maybe.map (Document.toTree >> .families >> List.filter (\family -> family.id == "thomas-ellen") >> List.map .children)
                    |> Expect.equal (Just [ [ "william", "albert", "rose", newIds.person ] ])
        , Test.test "a spouse for someone raising children alone joins that family" <|
            \() ->
                Sample.document
                    |> Document.addRelative newIds 7 (Child Nothing) "rose"
                    |> Maybe.andThen (Document.addRelative { person = "rose-spouse", family = "unused" } 8 Spouse "rose")
                    |> Maybe.map (Document.toTree >> Tree.familiesOf "rose" >> List.map (\family -> ( family.partners, family.children )))
                    |> Expect.equal (Just [ ( [ "rose", "rose-spouse" ], [ newIds.person ] ) ])
        , Test.fuzz Fuzzers.treeWithSomeone "deleting someone leaves no trace of them, and every family still joins someone to a partner" <|
            \( tree, id ) ->
                Document.fromTree tree
                    |> Document.deletePerson 7 id
                    |> Document.toTree
                    |> Expect.all
                        [ Tree.person id >> Expect.equal Nothing
                        , .families >> List.concatMap (\family -> family.partners ++ family.children) >> List.member id >> Expect.equal False
                        , .people >> Expect.equal (Dict.remove id tree.people)
                        , \deleted ->
                            let
                                ( involved, untouched ) =
                                    List.partition (\family -> List.member id (family.partners ++ family.children)) (Document.toTree (Document.fromTree tree)).families

                                wasInvolved : Family -> Bool
                                wasInvolved family =
                                    List.member family.id (List.map .id involved)
                            in
                            ( List.filter (not << wasInvolved) deleted.families
                            , List.filter wasInvolved deleted.families |> List.all familyJoinsSomeone
                            )
                                |> Expect.equal ( untouched, True )
                        ]
        , Test.test "deleting the only parent of an only child dissolves their family" <|
            \() ->
                Sample.document
                    |> Document.deletePerson 7 "david"
                    |> Document.deletePerson 8 "grace"
                    |> Document.toTree
                    |> Tree.birthFamily "lily"
                    |> Expect.equal Nothing
        , Test.test "unlinking a child keeps them in the tree, without parents" <|
            \() ->
                Sample.document
                    |> Document.unlink 7 "thomas-ellen" "rose"
                    |> Document.toTree
                    |> (\tree -> ( Tree.person "rose" tree |> Maybe.map .id, Tree.birthFamily "rose" tree ))
                    |> Expect.equal ( Just "rose", Nothing )
        , Test.test "unlinking a spouse leaves the children with the other partner" <|
            \() ->
                Sample.document
                    |> Document.unlink 7 "grace-david" "david"
                    |> Document.toTree
                    |> Tree.birthFamily "lily"
                    |> Maybe.map (\family -> ( family.partners, family.children ))
                    |> Expect.equal (Just ( [ "grace" ], [ "lily" ] ))
        , Test.test "unlinking a spouse from a childless marriage ends it" <|
            \() ->
                Sample.document
                    |> Document.addRelative newIds 7 Spouse "rose"
                    |> Maybe.map (Document.unlink 8 newIds.family newIds.person >> Document.toTree >> Tree.familiesOf "rose")
                    |> Expect.equal (Just [])
        , Test.test "new ids differ each time" <|
            \() ->
                let
                    ( first, seed ) =
                        Random.step Document.newIds (Random.initialSeed 1)

                    ( second, _ ) =
                        Random.step Document.newIds seed
                in
                Set.size (Set.fromList [ first.person, first.family, second.person, second.family ])
                    |> Expect.equal 4
        ]


newIds : NewIds
newIds =
    { person = "new-person", family = "new-family" }


relative : Fuzzer Relative
relative =
    Fuzz.oneOfValues [ Parent, Spouse, Sibling, Child Nothing ]


isRelated : Relative -> PersonId -> PersonId -> Tree -> Bool
isRelated asked id other tree =
    let
        together : (Family -> List PersonId) -> (Family -> List PersonId) -> Bool
        together first second =
            List.any (\family -> List.member id (first family) && List.member other (second family)) tree.families
    in
    case asked of
        Parent ->
            together .children .partners

        Spouse ->
            together .partners .partners

        Sibling ->
            together .children .children

        Child _ ->
            together .partners .children


{-| Everyone in a family is in the tree, and each child is born into one
family only.
-}
wellFormed : Tree -> Bool
wellFormed tree =
    let
        children : List PersonId
        children =
            List.concatMap .children tree.families
    in
    List.all (\id -> Dict.member id tree.people) (List.concatMap (\family -> family.partners ++ family.children) tree.families)
        && (Set.size (Set.fromList children) == List.length children)


familyJoinsSomeone : Family -> Bool
familyJoinsSomeone family =
    not (List.isEmpty family.partners) && List.length family.partners + List.length family.children >= 2
