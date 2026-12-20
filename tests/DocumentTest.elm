module DocumentTest exposing (suite)

import Dict
import Document exposing (Document)
import Expect
import Fuzz
import Sample
import Test exposing (Test)
import Tree exposing (PersonId, Tree)


suite : Test
suite =
    Test.describe "Document"
        [ Test.test "a tree comes back out as it went in" <|
            \() ->
                Document.toTree sample
                    |> Expect.equal { tree | families = List.sortBy .id tree.families }
        , Test.test "every imported element starts at version 1 with no tie-breaker, so two imports of one file are the same" <|
            \() ->
                List.concat
                    [ Dict.values sample.people |> List.map (\p -> ( p.version, p.tieBreaker ))
                    , Dict.values sample.families |> List.map (\family -> ( family.version, family.tieBreaker ))
                    , Dict.values sample.children |> List.map (\place -> ( place.version, place.tieBreaker ))
                    ]
                    |> List.all ((==) ( 1, 0 ))
                    |> Expect.equal True
        , Test.test "changing someone raises their version and changes only them" <|
            \() ->
                sample
                    |> feature 7 "rose"
                    |> Expect.all
                        [ \document -> Dict.get "rose" document.people |> Maybe.map (\rose -> ( rose.version, rose.value.featured )) |> Expect.equal (Just ( 2, True ))
                        , \document -> Dict.remove "rose" document.people |> Expect.equal (Dict.remove "rose" sample.people)
                        ]
        , Test.test "the later change wins, whichever copy has it" <|
            \() ->
                let
                    changed : Document
                    changed =
                        feature 7 "rose" sample
                in
                [ Document.reconcile sample changed, Document.reconcile changed sample ]
                    |> Expect.equal [ changed, changed ]
        , Test.test "changes to different people in two copies are both kept" <|
            \() ->
                Document.reconcile (feature 7 "rose" sample) (feature 8 "albert" sample)
                    |> Document.toTree
                    |> featured
                    |> Expect.equal [ "albert", "lily", "rose", "william" ]
        , Test.fuzz (Fuzz.pair Fuzz.int (Fuzz.intAtLeast 1)) "two changes from the same version settle the same way on both copies" <|
            \( ourTieBreaker, gap ) ->
                let
                    ours : Document
                    ours =
                        feature ourTieBreaker "rose" sample

                    theirs : Document
                    theirs =
                        Document.updatePerson (ourTieBreaker + gap) "rose" (\p -> { p | given = "Rosie" }) sample
                in
                Document.reconcile ours theirs
                    |> Expect.equal (Document.reconcile theirs ours)
        , Test.test "children added to one family in two copies are both kept" <|
            \() ->
                Document.reconcile (withChild "samuel" sample) (withChild "grace" sample)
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
                        { sample | people = Dict.update "albert" (Maybe.map (\p -> { p | version = p.version + 1, deleted = True })) sample.people }
                in
                Document.reconcile sample withoutAlbert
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
                Document.reconcile sample sample
                    |> Expect.equal sample
        ]


tree : Tree
tree =
    Sample.tree


sample : Document
sample =
    Document.fromTree tree


feature : Document.TieBreaker -> PersonId -> Document -> Document
feature tieBreaker id =
    Document.updatePerson tieBreaker id (\p -> { p | featured = True })


featured : Tree -> List PersonId
featured t =
    Dict.values t.people |> List.filter .featured |> List.map .id


withChild : PersonId -> Document -> Document
withChild child document =
    { document
        | children =
            Dict.insert ( "grace-david", child )
                { version = 1, tieBreaker = 0, deleted = False, value = { order = 1 } }
                document.children
    }
