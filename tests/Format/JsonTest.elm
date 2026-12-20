module Format.JsonTest exposing (suite)

import Dict
import Document exposing (Document)
import Expect
import Format.Json as Json
import Sample
import Test exposing (Test)
import Tree exposing (Death(..), PersonId, Tree)


suite : Test
suite =
    Test.describe "Format.Json"
        [ Test.test "a saved tree opens as it was" <|
            \() ->
                Json.encode sample
                    |> Json.decode
                    |> Expect.equal (Ok sample)
        , Test.test "versions, tie-breakers, deletions and the order of children are kept" <|
            \() ->
                Json.encode changed
                    |> Json.decode
                    |> Expect.equal (Ok changed)
        , Test.test "a tree that has not changed since it was imported is saved without versions" <|
            \() ->
                Json.encode sample
                    |> (\text -> List.map (\key -> String.contains key text) [ "tieBreaker", "deleted", "renamed", "order" ])
                    |> Expect.equal [ False, False, False, False ]
        , Test.test "two saved copies of a file reconcile, keeping the changes in each" <|
            \() ->
                Result.map2 Document.reconcile
                    (Json.decode (Json.encode (featured 5 "rose" sample)))
                    (Json.decode (Json.encode (featured 9 "albert" sample)))
                    |> Result.map (Document.toTree >> .people >> Dict.filter (\_ p -> p.featured) >> Dict.keys)
                    |> Expect.equal (Ok [ "albert", "lily", "rose", "william" ])
        , Test.test "unknown facts are left out of the file" <|
            \() ->
                Json.encode sample
                    |> String.contains "null"
                    |> Expect.equal False
        , Test.test "only id, given name and surname are needed" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "partners": [ "a" ] } ]"""
                    |> decodeTree
                    |> Result.map (\tree -> ( Dict.values tree.people, tree.families ))
                    |> Expect.equal
                        (Ok
                            ( [ { id = "a"
                                , given = "Ann"
                                , surname = "Moss"
                                , birthSurname = "Moss"
                                , born = Nothing
                                , birthPlace = Nothing
                                , death = Died { year = Nothing, place = Nothing }
                                , occupation = Nothing
                                , photoUrl = Nothing
                                , story = Nothing
                                , sources = 0
                                , featured = False
                                }
                              ]
                            , [ { id = "f1", partners = [ "a" ], married = Nothing, children = [] } ]
                            )
                        )
        , Test.test "null counts as unknown" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss", "born": null } ]""" "[]"
                    |> decodeTree
                    |> Result.map (\tree -> Dict.values tree.people |> List.map .born)
                    |> Expect.equal (Ok [ Nothing ])
        , Test.test "a fact of the wrong kind is an error, not unknown" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss", "born": "1900" } ]""" "[]"
                    |> Json.decode
                    |> Expect.equal (Err "This is not a family tree file.")
        , Test.test "other JSON is not a family tree file" <|
            \() ->
                List.map Json.decode [ "{}", "[1, 2]", "not json", """{ "format": "other", "version": 1 }""" ]
                    |> Expect.equal (List.repeat 4 (Err "This is not a family tree file."))
        , Test.test "a file from a newer version says so" <|
            \() ->
                Json.decode """{ "format": "ancestry", "version": 3, "anything": "new" }"""
                    |> Expect.equal (Err "This file was saved by a newer version of Ancestry.")
        , Test.test "a family with someone missing is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "partners": [ "a" ], "children": [ "b" ] } ]"""
                    |> Json.decode
                    |> Expect.equal (Err "This file has a family with someone who is not in it.")
        , Test.test "the same person twice is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" }, { "id": "a", "given": "Al", "surname": "Moss" } ]""" "[]"
                    |> Json.decode
                    |> Expect.equal (Err "This file lists the same person twice.")
        , Test.test "a family without an id is named after its place in the list" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "id": "home", "partners": [ "a" ] }, { "partners": [ "a" ] } ]"""
                    |> decodeTree
                    |> Result.map (.families >> List.map .id)
                    |> Expect.equal (Ok [ "f2", "home" ])
        , Test.test "the same family twice is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "id": "f2", "partners": [ "a" ] }, { "partners": [ "a" ] } ]"""
                    |> Json.decode
                    |> Expect.equal (Err "This file lists the same family twice.")
        ]


file : String -> String -> String
file people families =
    """{ "format": "ancestry", "version": 1, "name": "Moss", "people": """ ++ people ++ """, "families": """ ++ families ++ " }"


decodeTree : String -> Result String Tree
decodeTree =
    Json.decode >> Result.map Document.toTree


sample : Document
sample =
    Document.fromTree Sample.tree


featured : Document.TieBreaker -> PersonId -> Document -> Document
featured tieBreaker id =
    Document.updatePerson tieBreaker id (\p -> { p | featured = True })


{-| Rose featured, Albert deleted, the tree renamed and William moved after his
siblings.
-}
changed : Document
changed =
    let
        document : Document
        document =
            featured -12 "rose" sample
    in
    { document
        | name = { version = 2, tieBreaker = 3, deleted = False, value = "The Hartleys" }
        , people = Dict.update "albert" (Maybe.map (\p -> { p | version = 2, tieBreaker = 77, deleted = True })) document.people
        , children = Dict.update ( "thomas-ellen", "william" ) (Maybe.map (\place -> { place | version = 2, tieBreaker = 4, value = { order = 5 } })) document.children
    }
