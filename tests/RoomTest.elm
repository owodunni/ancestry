module RoomTest exposing (suite)

import Expect
import Fuzz
import Fuzzers
import Room exposing (Message(..))
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Room"
        [ Test.fuzz (Fuzz.oneOf [ Fuzz.constant (Greeting Nothing), Fuzz.map (Just >> Greeting) Fuzzers.editedDocument, Fuzz.map Copy Fuzzers.editedDocument ]) "any message arrives as it was sent" <|
            \message ->
                Room.encode message |> Room.decode |> Expect.equal (Just message)
        , Test.test "what is not a message is ignored" <|
            \() ->
                [ "", "{}", "{\"greeting\": false}", "{\"greeting\": false, \"document\": {\"format\": \"other\"}}" ]
                    |> List.map Room.decode
                    |> Expect.equal [ Nothing, Nothing, Nothing, Nothing ]
        ]
