module SessionTest exposing (suite)

import Document
import Expect
import Format.Json as Json
import Fuzz
import Fuzzers
import Json.Encode as Encode
import Sample
import Session
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Session"
        [ Test.fuzz (Fuzz.pair Fuzzers.editedDocument (Fuzz.map Document.toTree Fuzzers.editedDocument)) "any session opens as it was stored" <|
            \( document, savedTree ) ->
                { name = "family.ged", document = document, savedTree = savedTree }
                    |> Session.encode
                    |> Session.decode
                    |> Expect.equal (Ok { name = "family.ged", document = document, savedTree = savedTree })
        , Test.test "a tree with nothing unsaved is stored once" <|
            \() ->
                { name = "hartley.ged", document = Sample.document, savedTree = Document.toTree Sample.document }
                    |> Session.encode
                    |> String.contains "\"saved\""
                    |> Expect.equal False
        , Test.test "a session from a newer version says so, whether the wrapper or the document is newer" <|
            \() ->
                [ withVersions 2 3, withVersions 1 4 ]
                    |> List.map Session.decode
                    |> Expect.equal (List.repeat 2 (Err Session.SavedByNewerVersion))
        , Test.test "a session that is not one, or has no version, is damaged" <|
            \() ->
                [ "", "{}", "[1]", "{ \"name\": \"a.ged\", \"document\": " ++ Encode.encode 0 (Json.toValue Sample.document) ++ " }" ]
                    |> List.map Session.decode
                    |> Expect.equal (List.repeat 4 (Err Session.Damaged))
        ]


withVersions : Int -> Int -> String
withVersions sessionVersion documentVersion =
    "{ \"version\": "
        ++ String.fromInt sessionVersion
        ++ ", \"name\": \"a.ged\", \"document\": { \"format\": \"ancestry\", \"version\": "
        ++ String.fromInt documentVersion
        ++ ", \"name\": \"A\", \"people\": [], \"families\": [] } }"
