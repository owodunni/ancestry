module SessionTest exposing (suite)

import Document
import Expect
import Format.Json as Json
import Fuzz
import Fuzzers
import Sample
import Session
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Session"
        [ Test.fuzz (Fuzz.pair Fuzzers.editedDocument (Fuzz.map Document.toTree Fuzzers.editedDocument)) "any session opens as it was stored" <|
            \( document, savedTree ) ->
                { name = "family.json", document = document, savedTree = savedTree }
                    |> Session.encode
                    |> Session.decode
                    |> Expect.equal (Ok { name = "family.json", document = document, savedTree = savedTree })
        , Test.test "a tree with nothing unsaved is stored once" <|
            \() ->
                { name = "hartley.json", document = Sample.document, savedTree = Document.toTree Sample.document }
                    |> Session.encode
                    |> String.contains "\"saved\""
                    |> Expect.equal False
        , Test.test "a session from a newer version says so, whether the wrapper or the document is newer" <|
            \() ->
                [ withVersions 2 2, withVersions 1 3 ]
                    |> List.map Session.decode
                    |> Expect.equal (List.repeat 2 (Err Session.SavedByNewerVersion))
        , Test.test "a session that is not one, or has no version, is damaged" <|
            \() ->
                [ "", "{}", "[1]", "{ \"name\": \"a.json\", \"document\": " ++ Json.encode Sample.document ++ " }" ]
                    |> List.map Session.decode
                    |> Expect.equal (List.repeat 4 (Err Session.Damaged))
        ]


withVersions : Int -> Int -> String
withVersions sessionVersion documentVersion =
    "{ \"version\": "
        ++ String.fromInt sessionVersion
        ++ ", \"name\": \"a.json\", \"document\": { \"format\": \"ancestry\", \"version\": "
        ++ String.fromInt documentVersion
        ++ ", \"name\": \"A\", \"people\": [], \"families\": [] } }"
