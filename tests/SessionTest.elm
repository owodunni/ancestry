module SessionTest exposing (suite)

import Document
import Expect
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
                    |> Expect.equal (Just { name = "family.json", document = document, savedTree = savedTree })
        , Test.test "a tree with nothing unsaved is stored once" <|
            \() ->
                { name = "hartley.json", document = Sample.document, savedTree = Document.toTree Sample.document }
                    |> Session.encode
                    |> String.contains "\"saved\""
                    |> Expect.equal False
        , Test.test "a session that cannot be read is forgotten" <|
            \() ->
                [ "", "{}", "{ \"name\": \"a.json\", \"document\": { \"format\": \"ancestry\", \"version\": 99 } }" ]
                    |> List.map Session.decode
                    |> Expect.equal [ Nothing, Nothing, Nothing ]
        ]
