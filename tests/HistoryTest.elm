module HistoryTest exposing (suite)

import Dict
import Document exposing (Document)
import Expect
import History exposing (History)
import Sample
import Test exposing (Test)
import Tree exposing (PersonId)


suite : Test
suite =
    Test.describe "History"
        [ Test.test "undo puts back what the change replaced, as a newer version" <|
            \() ->
                featured "rose" ( Sample.document, History.empty )
                    |> andThen (History.undo 5)
                    |> Maybe.map (Tuple.first >> rose)
                    |> Expect.equal (Just (Just ( 3, False )))
        , Test.test "redo puts the change back" <|
            \() ->
                featured "rose" ( Sample.document, History.empty )
                    |> andThen (History.undo 5)
                    |> Maybe.andThen (andThen (History.redo 6))
                    |> Maybe.map (Tuple.first >> rose)
                    |> Expect.equal (Just (Just ( 4, True )))
        , Test.test "undo outranks the copy it was undone from, so it survives reconciling" <|
            \() ->
                let
                    ( changed, history ) =
                        featured "rose" ( Sample.document, History.empty )
                in
                History.undo 5 changed history
                    |> Maybe.map (\( undone, _ ) -> Document.reconcile changed undone |> rose)
                    |> Expect.equal (Just (Just ( 3, False )))
        , Test.test "undo leaves changes merged in from another copy" <|
            \() ->
                let
                    ( ours, history ) =
                        featured "rose" ( Sample.document, History.empty )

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
                        recorded (Sample.setFeatured 7 "rose" True >> Sample.setFeatured 7 "albert" True) ( Sample.document, History.empty )

                    theirs : Document
                    theirs =
                        Sample.setFeatured 9 "rose" False ours
                in
                History.undo 5 (Document.reconcile ours theirs) history
                    |> Maybe.map (\( undone, _ ) -> ( rose undone, Document.toTree undone |> Sample.featured ))
                    |> Expect.equal (Just ( Just ( 3, False ), [ "lily", "william" ] ))
        , Test.test "undo passes over a step another copy has overwritten entirely" <|
            \() ->
                let
                    ( ours, history ) =
                        featured "albert" ( Sample.document, History.empty ) |> featured "rose"

                    theirs : Document
                    theirs =
                        Sample.setFeatured 9 "rose" False ours
                in
                History.undo 5 (Document.reconcile ours theirs) history
                    |> Maybe.map (\( undone, rest ) -> ( rose undone, Document.toTree undone |> Sample.featured, List.length rest.past ))
                    |> Expect.equal (Just ( Just ( 3, False ), [ "lily", "william" ], 0 ))
        , Test.test "undo and redo can repeat" <|
            \() ->
                featured "rose" ( Sample.document, History.empty )
                    |> andThen (History.undo 5)
                    |> Maybe.andThen (andThen (History.redo 6))
                    |> Maybe.andThen (andThen (History.undo 7))
                    |> Maybe.andThen (andThen (History.redo 8))
                    |> Maybe.map (Tuple.first >> rose)
                    |> Expect.equal (Just (Just ( 6, True )))
        , Test.test "undoing an added child takes them out again" <|
            \() ->
                recorded (\document -> { document | children = Dict.insert ( "grace-david", "samuel" ) (Document.imported { order = 1 }) document.children })
                    ( Sample.document, History.empty )
                    |> andThen (History.undo 5)
                    |> Maybe.map (Tuple.first >> Document.toTree >> .families >> List.filter (\family -> family.id == "grace-david") >> List.map .children)
                    |> Expect.equal (Just [ [ "lily" ] ])
        , Test.test "a new change clears what could be redone" <|
            \() ->
                featured "rose" ( Sample.document, History.empty )
                    |> andThen (History.undo 5)
                    |> Maybe.map (featured "albert")
                    |> Maybe.andThen (andThen (History.redo 6))
                    |> Expect.equal Nothing
        , Test.test "there is nothing to undo or redo at first" <|
            \() ->
                [ History.undo 5 Sample.document History.empty, History.redo 5 Sample.document History.empty ]
                    |> Expect.equal [ Nothing, Nothing ]
        ]


featured : PersonId -> ( Document, History ) -> ( Document, History )
featured id =
    recorded (Sample.setFeatured 7 id True)


recorded : (Document -> Document) -> ( Document, History ) -> ( Document, History )
recorded change ( before, history ) =
    let
        after : Document
        after =
            change before
    in
    ( after, History.record { before = before, after = after } history )


andThen : (Document -> History -> Maybe ( Document, History )) -> ( Document, History ) -> Maybe ( Document, History )
andThen move ( document, history ) =
    move document history


rose : Document -> Maybe ( Int, Bool )
rose document =
    Dict.get "rose" document.people |> Maybe.map (\p -> ( p.version, p.value.featured ))
