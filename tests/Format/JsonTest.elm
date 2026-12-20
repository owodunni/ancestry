module Format.JsonTest exposing (suite)

import Dict
import Expect
import Format.Json as Json
import Sample
import Test exposing (Test)
import Tree exposing (Death(..))


suite : Test
suite =
    Test.describe "Format.Json"
        [ Test.test "a saved tree opens as it was" <|
            \() ->
                Json.encode Sample.tree
                    |> Json.decode
                    |> Expect.equal (Ok Sample.tree)
        , Test.test "unknown facts are left out of the file" <|
            \() ->
                Json.encode Sample.tree
                    |> String.contains "null"
                    |> Expect.equal False
        , Test.test "only id, given name and surname are needed" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "partners": [ "a" ] } ]"""
                    |> Json.decode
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
                    |> Json.decode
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
                Json.decode """{ "format": "ancestry", "version": 2, "anything": "new" }"""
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
                    |> Json.decode
                    |> Result.map (.families >> List.map .id)
                    |> Expect.equal (Ok [ "home", "f2" ])
        , Test.test "the same family twice is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "id": "f2", "partners": [ "a" ] }, { "partners": [ "a" ] } ]"""
                    |> Json.decode
                    |> Expect.equal (Err "This file lists the same family twice.")
        ]


file : String -> String -> String
file people families =
    """{ "format": "ancestry", "version": 1, "name": "Moss", "people": """ ++ people ++ """, "families": """ ++ families ++ " }"
