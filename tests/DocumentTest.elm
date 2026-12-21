module DocumentTest exposing (suite)

import Dict exposing (Dict)
import Document exposing (Document, LinkProblem(..), NewIds, Relative(..))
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
        , linking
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
        [ Test.fuzz someoneAndNewRelative "a new relative is related as asked, and the tree stays well formed" <|
            \( ( tree, id ), asked ) ->
                case Document.addRelative newIds 7 asked id (Document.fromTree tree) |> Maybe.map Document.toTree of
                    Just added ->
                        Expect.all
                            [ \_ -> Tree.person newIds.person added |> Maybe.map .given |> Expect.equal (Just "")
                            , \_ -> Document.isRelated asked id newIds.person added |> Expect.equal True
                            , \_ -> Tree.wellFormed added |> Expect.equal True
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
        , Test.fuzz Fuzzers.tree "someone added on their own joins no family, and changes nothing else" <|
            \tree ->
                Document.fromTree tree
                    |> Document.addPerson 7 "newcomer"
                    |> Document.toTree
                    |> Expect.all
                        [ Tree.person "newcomer" >> Maybe.map .given >> Expect.equal (Just "")
                        , .people >> Dict.remove "newcomer" >> Expect.equal tree.people
                        , .families >> Expect.equal (sortedFamilies tree).families
                        , Tree.wellFormed >> Expect.equal True
                        ]
        , Test.test "an empty tree has nobody in it" <|
            \() ->
                Document.emptyTree "Our family"
                    |> Document.toTree
                    |> Expect.equal { name = "Our family", people = Dict.empty, families = [] }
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
        , Test.fuzz (Fuzz.triple Fuzzers.tree (Fuzz.intRange 0 20) (Fuzz.intRange 0 4)) "unlinking unties only that link, and keeps everyone in the tree" <|
            \( tree, familyIndex, memberIndex ) ->
                case List.drop (modBy (max 1 (List.length tree.families)) familyIndex) tree.families of
                    family :: _ ->
                        let
                            members : List PersonId
                            members =
                                family.partners ++ family.children

                            member : PersonId
                            member =
                                List.drop (modBy (max 1 (List.length members)) memberIndex) members |> List.head |> Maybe.withDefault ""

                            withoutMember : List PersonId -> List PersonId
                            withoutMember =
                                List.filter ((/=) member)
                        in
                        Document.fromTree tree
                            |> Document.unlink 7 family.id member
                            |> Document.toTree
                            |> Expect.all
                                [ .people >> Expect.equal tree.people
                                , \unlinked ->
                                    unlinked.families
                                        |> List.filter (\f -> f.id == family.id)
                                        |> List.map (\f -> ( f.partners, f.children ))
                                        |> Expect.equal
                                            (if familyJoinsSomeone { family | partners = withoutMember family.partners, children = withoutMember family.children } then
                                                [ ( withoutMember family.partners, withoutMember family.children ) ]

                                             else
                                                []
                                            )
                                , .families >> List.filter (\f -> f.id /= family.id) >> Expect.equal (List.filter (\f -> f.id /= family.id) (sortedFamilies tree).families)
                                ]

                    [] ->
                        Expect.pass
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


{-| Someone in a tree, and a relative to add: a child often in a family
they already have.
-}
someoneAndNewRelative : Fuzzer ( ( Tree, PersonId ), Relative )
someoneAndNewRelative =
    Fuzzers.treeWithSomeone
        |> Fuzz.andThen
            (\( tree, id ) ->
                Fuzz.oneOfValues (Parent :: Spouse :: Sibling :: Child Nothing :: List.map (.id >> Just >> Child) (Tree.familiesOf id tree))
                    |> Fuzz.map (Tuple.pair ( tree, id ))
            )


familyJoinsSomeone : Family -> Bool
familyJoinsSomeone family =
    not (List.isEmpty family.partners) && List.length family.partners + List.length family.children >= 2


linking : Test
linking =
    Test.describe "linking two people already in the tree"
        [ Test.fuzz twoAndHow "a link relates them as asked, keeps the tree well formed, and changes one family only" <|
            \{ tree, id, other, relative } ->
                case linkIn tree relative id other of
                    Ok linked ->
                        Expect.all
                            [ Document.isRelated relative id other >> Expect.equal True
                            , Tree.wellFormed >> Expect.equal True
                            , .people >> Expect.equal tree.people
                            , \after ->
                                List.filter (\family -> not (List.member family (sortedFamilies tree).families)) after.families
                                    |> List.length
                                    |> Expect.equal 1
                            , \after ->
                                List.filter (\family -> not (List.member family after.families)) (sortedFamilies tree).families
                                    |> List.length
                                    |> Expect.atMost 1
                            ]
                            linked

                    Err _ ->
                        Expect.pass
        , Test.fuzz twoAndHow "the same link twice is refused as already made" <|
            \{ tree, id, other, relative } ->
                case Document.link 7 "linked" relative id other (Document.fromTree tree) of
                    Ok once ->
                        Document.link 8 "again" relative id other once
                            |> Result.map (always ())
                            |> Expect.equal (Err AlreadyRelated)

                    Err _ ->
                        Expect.pass
        , Test.fuzz twoAndHow "someone is never linked to themselves" <|
            \{ tree, id, relative } ->
                linkIn tree relative id id
                    |> Result.map (always ())
                    |> Expect.equal (Err SamePerson)
        , Test.fuzz Fuzzers.treeWithTwo "two people can marry exactly when they differ, are not married, and neither is in the other's line" <|
            \( tree, id, other ) ->
                (linkIn tree Spouse id other |> Result.toMaybe |> (/=) Nothing)
                    |> Expect.equal
                        (id
                            /= other
                            && not (Document.isRelated Spouse id other tree)
                            && not (Set.member other (Tree.directLine id tree))
                        )
        , Test.fuzz Fuzzers.treeWithTwo "marriage links the same pair whichever of them it starts from" <|
            \( tree, id, other ) ->
                [ linkIn tree Spouse id other, linkIn tree Spouse other id ]
                    |> List.map (Result.map (Document.isRelated Spouse other id) >> Result.withDefault False)
                    |> (\results -> List.all identity results || List.all not results)
                    |> Expect.equal True
        , Test.fuzz twoAndHow "a link and a change to someone in another copy are both kept" <|
            \{ tree, id, other, relative } ->
                let
                    original : Document
                    original =
                        Document.fromTree tree
                in
                case Document.link 7 "linked" relative id other original of
                    Ok ours ->
                        let
                            theirs : Document
                            theirs =
                                Document.updatePerson 9 other (\p -> { p | given = "Renamed" }) original
                        in
                        Document.reconcile ours theirs
                            |> Document.toTree
                            |> Expect.all
                                [ Document.isRelated relative id other >> Expect.equal True
                                , Tree.person other >> Maybe.map .given >> Expect.equal (Just "Renamed")
                                ]

                    Err _ ->
                        Expect.pass
        , Test.test "marrying someone who raises children alone, one of them your spouse, starts a family of its own" <|
            \() ->
                let
                    -- Found by the marriage property: p2 must not become p4's parent.
                    raisingAlone : Tree
                    raisingAlone =
                        { name = ""
                        , people = Dict.filter (\id _ -> List.member id [ "thomas", "ellen", "rose" ]) Sample.tree.people
                        , families =
                            [ { id = "alone", partners = [ "thomas" ], married = Nothing, children = [ "rose" ] }
                            , { id = "rose-ellen", partners = [ "ellen", "rose" ], married = Nothing, children = [] }
                            ]
                        }
                in
                [ linkIn raisingAlone Spouse "thomas" "ellen", linkIn raisingAlone Spouse "ellen" "thomas" ]
                    |> List.map (Result.map (Tree.familiesOf "thomas" >> List.map .partners))
                    |> Expect.equal [ Ok [ [ "thomas" ], [ "thomas", "ellen" ] ], Ok [ [ "thomas" ], [ "ellen", "thomas" ] ] ]
        , Test.test "a parent with one family takes the child into it" <|
            \() ->
                Sample.document
                    |> Document.unlink 7 "thomas-ellen" "rose"
                    |> Document.link 8 "unused" Parent "rose" "ellen"
                    |> Result.map (Document.toTree >> Tree.birthFamily "rose" >> Maybe.map .id)
                    |> Expect.equal (Ok (Just "thomas-ellen"))
        , Test.test "a child linked back after being unlinked stays linked when the copies are reconciled" <|
            \() ->
                let
                    unlinked : Document
                    unlinked =
                        Document.unlink 7 "thomas-ellen" "rose" Sample.document
                in
                Document.link 8 "unused" (Child (Just "thomas-ellen")) "thomas" "rose" unlinked
                    |> Result.map (\relinked -> Document.reconcile relinked unlinked |> Document.toTree |> Tree.birthFamily "rose" |> Maybe.map .id)
                    |> Expect.equal (Ok (Just "thomas-ellen"))
        , Test.fuzz (Fuzz.pair Fuzzers.tree Fuzzers.familyEdits) "any run of edits keeps the tree well formed at every step" <|
            \( tree, edits ) ->
                editedSteps tree edits
                    |> List.map Document.toTree
                    |> List.filter (not << Tree.wellFormed)
                    |> Expect.equal []
        , Test.fuzz (Fuzz.pair Fuzzers.tree Fuzzers.familyEdits) "a copy reconciled with any earlier copy of itself loses nothing" <|
            \( tree, edits ) ->
                case List.reverse (editedSteps tree edits) of
                    latest :: earlier ->
                        earlier
                            |> List.map (\copy -> ( Document.reconcile latest copy |> Document.toTree, Document.reconcile copy latest |> Document.toTree ))
                            |> List.filter (\( one, other ) -> one /= Document.toTree latest || other /= Document.toTree latest)
                            |> Expect.equal []

                    [] ->
                        Expect.pass
        , Test.test "a tree that already has a loop can still be edited, though not into a new loop" <|
            \() ->
                let
                    -- As some imported files are: Thomas is his own great-great-grandson.
                    looped : Document
                    looped =
                        Document.fromTree { sampleTree | families = { id = "loop", partners = [ "lily" ], married = Nothing, children = [ "thomas" ] } :: sampleTree.families }
                in
                [ Document.addRelative newIds 7 Spouse "johan" looped |> Maybe.map (always ())
                , Document.link 7 "linked" Parent "johan" "lily" looped |> Result.toMaybe |> Maybe.map (always ())
                ]
                    |> Expect.equal [ Just (), Nothing ]
        , Test.test "linking says why it cannot" <|
            \() ->
                [ linkIn Sample.tree Parent "albert" "johan"
                , linkIn Sample.tree Sibling "albert" "ingrid"
                , linkIn Sample.tree Sibling "thomas" "johan"
                , linkIn Sample.tree Spouse "thomas" "albert"
                , linkIn Sample.tree (Child (Just "johan-maria")) "albert" "thomas"
                , linkIn Sample.tree (Child Nothing) "lily" "thomas"
                , linkIn Sample.tree Spouse "albert" "nobody"
                ]
                    |> List.map (Result.map (always ()))
                    |> Expect.equal
                        [ Err HasTwoParents
                        , Err HasParents
                        , Err NoParentsKnown
                        , Err TanglesTheLine
                        , Err NotTheirFamily
                        , Err TanglesTheLine
                        , Err NotInTree
                        ]
        ]


linkIn : Tree -> Relative -> PersonId -> PersonId -> Result LinkProblem Tree
linkIn tree relative id other =
    Document.link 7 "linked" relative id other (Document.fromTree tree)
        |> Result.map Document.toTree


type alias TwoAndHow =
    { tree : Tree
    , id : PersonId
    , other : PersonId
    , relative : Relative
    }


{-| Two people and a way to relate them, a child often in a family the
first person already has.
-}
twoAndHow : Fuzzer TwoAndHow
twoAndHow =
    Fuzzers.treeWithTwo
        |> Fuzz.andThen
            (\( tree, id, other ) ->
                Fuzz.oneOfValues
                    (Parent :: Spouse :: Sibling :: Child Nothing :: List.map (.id >> Just >> Child) (Tree.familiesOf id tree))
                    |> Fuzz.map (TwoAndHow tree id other)
            )


{-| The document after each edit in turn, starting with the tree as imported.
-}
editedSteps : Tree -> List Fuzzers.FamilyEdit -> List Document
editedSteps tree edits =
    List.indexedMap Tuple.pair edits
        |> List.foldl
            (\( step, edit ) steps ->
                case steps of
                    latest :: _ ->
                        Fuzzers.applyFamilyEdit (step + 10) edit latest :: steps

                    [] ->
                        steps
            )
            [ Document.fromTree tree ]
        |> List.reverse


sampleTree : Tree
sampleTree =
    Sample.tree
