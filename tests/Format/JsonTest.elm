module Format.JsonTest exposing (suite)

import Date
import Dict
import Document exposing (Document)
import Expect
import Format.Json as Json
import Fuzzers
import Json.Decode as Decode
import Json.Encode as Encode
import Sample
import Test exposing (Test)
import Tree exposing (Death(..), Person, Tree)


suite : Test
suite =
    Test.describe "Format.Json"
        [ Test.test "a saved document opens as it was, versions, deletions and the order of children included" <|
            \() ->
                [ Sample.document, changed ]
                    |> List.map (encode >> decode)
                    |> Expect.equal [ Ok Sample.document, Ok changed ]
        , Test.fuzz Fuzzers.editedDocument "any saved document opens as it was" <|
            \document ->
                encode document
                    |> decode
                    |> Expect.equal (Ok document)
        , Test.test "a tree that has not changed since it was imported is saved without versions" <|
            \() ->
                encode Sample.document
                    |> (\text -> List.map (\key -> String.contains key text) [ "tieBreaker", "deleted", "renamed", "order" ])
                    |> Expect.equal [ False, False, False, False ]
        , Test.test "unknown facts are left out of the file" <|
            \() ->
                encode Sample.document
                    |> String.contains "null"
                    |> Expect.equal False
        , Test.test "only id, given name and surname are needed" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "partners": [ "a" ] } ]"""
                    |> decodeTree
                    |> Result.map (\tree -> ( Dict.values tree.people, tree.families ))
                    |> Expect.equal
                        (Ok
                            ( [ { ann | given = "Ann", surname = "Moss", birthSurname = "Moss", death = Died Tree.unknownDeathAndBurial } ]
                            , [ Sample.familyWithUnknownMarriage "f1" [ "a" ] [] ]
                            )
                        )
        , Test.test "a file from before dates had more than a year still opens" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss", "born": 1850, "death": { "year": 1901, "place": "York" } } ]""" """[ { "partners": [ "a" ], "married": 1870 } ]"""
                    |> decodeTree
                    |> Result.map (\tree -> ( List.map (\p -> ( p.born, p.death )) (Dict.values tree.people), List.map (.marriage >> .date) tree.families ))
                    |> Expect.equal
                        (Ok
                            ( [ ( Just (Date.fromYear 1850), Died { death = { date = Just (Date.fromYear 1901), place = Just "York" }, burial = Tree.unknownEvent } ) ]
                            , [ Just (Date.fromYear 1870) ]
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
                file """[ { "id": "a", "given": "Ann", "surname": "Moss", "born": true } ]""" "[]"
                    |> decode
                    |> Expect.err
        , Test.test "other JSON is not a family tree" <|
            \() ->
                List.map decode [ "{}", "[1, 2]", "not json", """{ "format": "other", "version": 1 }""" ]
                    |> List.filterMap Result.toMaybe
                    |> Expect.equal []
        , Test.test "a file from a newer version says so" <|
            \() ->
                decode """{ "format": "ancestry", "version": 4, "anything": "new" }"""
                    |> Expect.equal (Err "This tree was saved by a newer version of Ancestry.")
        , Test.test "a family with someone missing is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "partners": [ "a" ], "children": [ "b" ] } ]"""
                    |> decode
                    |> Expect.equal (Err "This tree has a family with someone who is not in it.")
        , Test.test "the same person twice is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" }, { "id": "a", "given": "Al", "surname": "Moss" } ]""" "[]"
                    |> decode
                    |> Expect.equal (Err "This tree lists the same person twice.")
        , Test.test "a family without an id is named after its place in the list" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "id": "home", "partners": [ "a" ] }, { "partners": [ "a" ] } ]"""
                    |> decodeTree
                    |> Result.map (.families >> List.map .id)
                    |> Expect.equal (Ok [ "f2", "home" ])
        , Test.test "the same family twice is refused" <|
            \() ->
                file """[ { "id": "a", "given": "Ann", "surname": "Moss" } ]""" """[ { "id": "f2", "partners": [ "a" ] }, { "partners": [ "a" ] } ]"""
                    |> decode
                    |> Expect.equal (Err "This tree lists the same family twice.")
        ]


ann : Person
ann =
    Tree.unnamed "a"


file : String -> String -> String
file people families =
    """{ "format": "ancestry", "version": 1, "name": "Moss", "people": """ ++ people ++ """, "families": """ ++ families ++ " }"


encode : Document -> String
encode =
    Json.toValue >> Encode.encode 0


decode : String -> Result String Document
decode =
    Decode.decodeString Json.documentDecoder
        >> Result.mapError
            (\error ->
                case error of
                    Decode.Failure problem _ ->
                        problem

                    _ ->
                        Decode.errorToString error
            )


decodeTree : String -> Result String Tree
decodeTree =
    decode >> Result.map Document.toTree


{-| Rose featured, Albert deleted, the tree renamed and William moved after his
siblings.
-}
changed : Document
changed =
    let
        document : Document
        document =
            Sample.setFeatured -12 "rose" True Sample.document
    in
    { document
        | name = { version = 2, tieBreaker = 3, deleted = False, value = "The Hartleys" }
        , people = Dict.update "albert" (Maybe.map (\p -> { p | version = 2, tieBreaker = 77, deleted = True })) document.people
        , children = Dict.update ( "thomas-ellen", "william" ) (Maybe.map (\place -> { place | version = 2, tieBreaker = 4, value = { order = 5 } })) document.children
    }
