module HistoryTest exposing (suite)

import Dict
import Document exposing (Document)
import Expect
import Fuzz
import Fuzzers
import History exposing (History)
import Sample
import Test exposing (Test)
import Tree exposing (PersonId)


suite : Test
suite =
    Test.describe "History"
        [ Test.test "undo puts back what the change replaced, as a newer version" <|
            \() ->
                roseFeatured
                    |> stepWith (History.undo 5)
                    |> Maybe.map (Tuple.first >> roseVersionAndFeatured)
                    |> Expect.equal (Just (Just ( 3, False )))
        , Test.test "redo puts the change back" <|
            \() ->
                roseFeatured
                    |> stepWith (History.undo 5)
                    |> Maybe.andThen (stepWith (History.redo 6))
                    |> Maybe.map (Tuple.first >> roseVersionAndFeatured)
                    |> Expect.equal (Just (Just ( 4, True )))
        , Test.test "undo outranks the copy it was undone from, so it survives reconciling" <|
            \() ->
                let
                    ( changed, history ) =
                        roseFeatured
                in
                History.undo 5 changed history
                    |> Maybe.map (\( undone, _ ) -> Document.reconcile changed undone |> roseVersionAndFeatured)
                    |> Expect.equal (Just (Just ( 3, False )))
        , Test.test "undo leaves changes merged in from another copy" <|
            \() ->
                let
                    ( ours, history ) =
                        roseFeatured

                    theirs : Document
                    theirs =
                        Sample.setFeatured 9 "albert" True Sample.document
                in
                History.undo 5 (Document.reconcile ours theirs) history
                    |> Maybe.map (Tuple.first >> Document.toTree >> Sample.featured)
                    |> Expect.equal (Just [ "albert", "lily", "william" ])
        , Test.test "undo skips what another copy changed since, as in Excalidraw" <|
            \() ->
                let
                    ( ours, history ) =
                        recordChange (Sample.setFeatured 7 "rose" True >> Sample.setFeatured 7 "albert" True) ( Sample.document, History.empty )

                    theirs : Document
                    theirs =
                        Sample.setFeatured 9 "rose" False ours
                in
                History.undo 5 (Document.reconcile ours theirs) history
                    |> Maybe.map (\( undone, _ ) -> ( roseVersionAndFeatured undone, Document.toTree undone |> Sample.featured ))
                    |> Expect.equal (Just ( Just ( 3, False ), [ "lily", "william" ] ))
        , Test.test "undo passes over a step another copy has overwritten entirely" <|
            \() ->
                let
                    ( ours, history ) =
                        feature "albert" ( Sample.document, History.empty ) |> feature "rose"

                    theirs : Document
                    theirs =
                        Sample.setFeatured 9 "rose" False ours
                in
                History.undo 5 (Document.reconcile ours theirs) history
                    |> Maybe.map (\( undone, rest ) -> ( roseVersionAndFeatured undone, Document.toTree undone |> Sample.featured, List.length rest.past ))
                    |> Expect.equal (Just ( Just ( 3, False ), [ "lily", "william" ], 0 ))
        , Test.test "undo and redo can repeat" <|
            \() ->
                roseFeatured
                    |> stepWith (History.undo 5)
                    |> Maybe.andThen (stepWith (History.redo 6))
                    |> Maybe.andThen (stepWith (History.undo 7))
                    |> Maybe.andThen (stepWith (History.redo 8))
                    |> Maybe.map (Tuple.first >> roseVersionAndFeatured)
                    |> Expect.equal (Just (Just ( 6, True )))
        , Test.test "undoing an added child takes them out again" <|
            \() ->
                recordChange (\document -> { document | children = Dict.insert ( "grace-david", "samuel" ) (Document.imported { order = 1 }) document.children })
                    ( Sample.document, History.empty )
                    |> stepWith (History.undo 5)
                    |> Maybe.map (Tuple.first >> Document.toTree >> .families >> List.filter (\family -> family.id == "grace-david") >> List.map .children)
                    |> Expect.equal (Just [ [ "lily" ] ])
        , Test.fuzz Fuzzers.someoneAndWayToRelate "undoing an added relative or a deletion gives back the tree as it was" <|
            \( ( tree, id ), relative ) ->
                let
                    original : Document
                    original =
                        Document.fromTree tree

                    changes : List (Document -> Document)
                    changes =
                        [ \document -> Document.addRelative { person = "new", family = "new" } 7 relative id document |> Result.withDefault document
                        , Document.deletePerson 7 id
                        ]
                in
                changes
                    |> List.filterMap (\change -> recordChange change ( original, History.empty ) |> stepWith (History.undo 8) |> Maybe.map (Tuple.first >> Document.toTree))
                    |> List.all ((==) (Document.toTree original))
                    |> Expect.equal True
        , Test.fuzz Fuzzers.twoAndWayToRelate "undoing a link unties them again" <|
            \( ( tree, id, other ), relative ) ->
                let
                    original : Document
                    original =
                        Document.fromTree tree
                in
                case Document.link 7 "linked" relative id other original of
                    Ok linked ->
                        recordChange (always linked) ( original, History.empty )
                            |> stepWith (History.undo 8)
                            |> Maybe.map (Tuple.first >> Document.toTree)
                            |> Expect.equal (Just (Document.toTree original))

                    Err _ ->
                        Expect.pass
        , Test.fuzz (Fuzz.pair Fuzzers.tree Fuzzers.familyEdits) "undoing every edit of any run gives back the tree, and redoing them all gives back the last" <|
            \( tree, edits ) ->
                let
                    original : Document
                    original =
                        Document.fromTree tree

                    ( edited, history ) =
                        recordedEdits original edits

                    undone : ( Document, History )
                    undone =
                        repeatedly History.undo 1000 ( edited, history )
                in
                [ Tuple.first undone, Tuple.first (repeatedly History.redo 2000 undone) ]
                    |> List.map Document.toTree
                    |> Expect.equal [ Document.toTree original, Document.toTree edited ]
        , Test.fuzz (Fuzz.pair Fuzzers.tree Fuzzers.familyEdits) "undoing all our own edits keeps another copy's renaming of the tree" <|
            \( tree, edits ) ->
                let
                    original : Document
                    original =
                        Document.fromTree tree

                    ( ours, history ) =
                        recordedEdits original edits

                    renamedByThem : Document
                    renamedByThem =
                        { original | name = { version = 2, tieBreaker = 99, deleted = False, value = "Their name" } }
                in
                repeatedly History.undo 1000 ( Document.reconcile ours renamedByThem, history )
                    |> Tuple.first
                    |> .name
                    |> .value
                    |> Expect.equal "Their name"
        , Test.test "undoing a rename after a later step keeps another copy's newer name" <|
            \() ->
                let
                    rename : String -> Int -> Document -> Document
                    rename name version document =
                        { document | name = { version = version, tieBreaker = version, deleted = False, value = name } }

                    ( ours, history ) =
                        ( Sample.document, History.empty )
                            |> recordChange (rename "Our name" 2)
                            |> feature "rose"

                    theirs : Document
                    theirs =
                        rename "Their name" 3 ours
                in
                History.undo 5 (Document.reconcile ours theirs) history
                    -- The rename has nothing left to undo once theirs replaced it.
                    |> Maybe.map (\( document, steps ) -> History.undo 6 document steps |> Maybe.map Tuple.first |> Maybe.withDefault document)
                    |> Maybe.map (.name >> .value)
                    |> Expect.equal (Just "Their name")
        , Test.test "editing the details of the tree can be undone and redone, past other steps" <|
            \() ->
                let
                    author : Document -> Maybe String
                    author =
                        .about >> .value >> .author

                    by : String -> ( Document, History ) -> ( Document, History )
                    by name =
                        recordChange (Document.updateAbout 7 (\about -> { about | author = Just name }))

                    edited : ( Document, History )
                    edited =
                        ( Sample.document, History.empty ) |> by "Lily" |> feature "rose" |> by "Grace"

                    undone : Int -> Maybe ( Document, History )
                    undone times =
                        List.foldl (\tieBreaker -> Maybe.andThen (stepWith (History.undo tieBreaker))) (Just edited) (List.range 11 (10 + times))
                in
                [ undone 1, undone 2, undone 3, undone 3 |> Maybe.andThen (stepWith (History.redo 20)) ]
                    |> List.map (Maybe.map (Tuple.first >> author))
                    |> Expect.equal [ Just (Just "Lily"), Just (Just "Lily"), Just Nothing, Just (Just "Lily") ]
        , Test.test "a new change clears what could be redone" <|
            \() ->
                roseFeatured
                    |> stepWith (History.undo 5)
                    |> Maybe.map (feature "albert")
                    |> Maybe.andThen (stepWith (History.redo 6))
                    |> Expect.equal Nothing
        , Test.test "there is nothing to undo or redo at first" <|
            \() ->
                [ History.undo 5 Sample.document History.empty, History.redo 5 Sample.document History.empty ]
                    |> Expect.equal [ Nothing, Nothing ]
        ]


roseFeatured : ( Document, History )
roseFeatured =
    feature "rose" ( Sample.document, History.empty )


feature : PersonId -> ( Document, History ) -> ( Document, History )
feature id =
    recordChange (Sample.setFeatured 7 id True)


recordChange : (Document -> Document) -> ( Document, History ) -> ( Document, History )
recordChange change ( before, history ) =
    let
        after : Document
        after =
            change before
    in
    ( after, History.record { before = before, after = after } history )


stepWith : (Document -> History -> Maybe ( Document, History )) -> ( Document, History ) -> Maybe ( Document, History )
stepWith move ( document, history ) =
    move document history


roseVersionAndFeatured : Document -> Maybe ( Int, Bool )
roseVersionAndFeatured document =
    Dict.get "rose" document.people |> Maybe.map (\p -> ( p.version, p.value.featured ))


recordedEdits : Document -> List Fuzzers.FamilyEdit -> ( Document, History )
recordedEdits original edits =
    List.indexedMap Tuple.pair edits
        |> List.foldl (\( step, edit ) -> recordChange (Fuzzers.applyFamilyEdit (step + 10) edit)) ( original, History.empty )


repeatedly : (Int -> Document -> History -> Maybe ( Document, History )) -> Int -> ( Document, History ) -> ( Document, History )
repeatedly move tieBreaker ( document, steps ) =
    case move tieBreaker document steps of
        Just next ->
            repeatedly move (tieBreaker + 1) next

        Nothing ->
            ( document, steps )
