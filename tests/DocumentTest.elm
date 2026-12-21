module DocumentTest exposing (suite)

import Dict
import Document exposing (Document)
import Expect
import Fuzz exposing (Fuzzer)
import Fuzzers
import Sample
import Test exposing (Test)
import Tree exposing (PersonId, Tree)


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
        , Test.test "reconciling a copy with itself changes nothing" <|
            \() ->
                Document.reconcile Sample.document Sample.document
                    |> Expect.equal Sample.document
        , Test.describe "any copies of one document, however edited"
            [ Test.fuzz copies "reconcile to the same document in either order" <|
                \{ ours, theirs } ->
                    Document.reconcile ours theirs
                        |> Expect.equal (Document.reconcile theirs ours)
            , Test.fuzz copies "reconcile to the same document however they are grouped" <|
                \{ ours, theirs, third } ->
                    Document.reconcile (Document.reconcile ours theirs) third
                        |> Expect.equal (Document.reconcile ours (Document.reconcile theirs third))
            , Test.fuzz copies "reconciled with themselves change nothing" <|
                \{ ours } ->
                    Document.reconcile ours ours
                        |> Expect.equal ours
            , Test.fuzz copies "lose none of their changes when reconciled with the copy they started from" <|
                \{ original, ours } ->
                    [ Document.reconcile ours original, Document.reconcile original ours ]
                        |> Expect.equal [ ours, ours ]
            , Test.fuzz copies "keep the newest version of every person" <|
                \{ ours, theirs } ->
                    Document.reconcile ours theirs
                        |> .people
                        |> Dict.map (\_ p -> p.version)
                        |> Expect.equal (Dict.map (\id p -> max p.version (Dict.get id theirs.people |> Maybe.map .version |> Maybe.withDefault 0)) ours.people)
            ]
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


type alias Copies =
    { original : Document
    , ours : Document
    , theirs : Document
    , third : Document
    }


{-| A document and three copies of it, each edited on its own.
-}
copies : Fuzzer Copies
copies =
    Fuzz.map4
        (\tree ourEdits theirEdits thirdEdits ->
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
        Fuzzers.edits
        Fuzzers.edits
        Fuzzers.edits
