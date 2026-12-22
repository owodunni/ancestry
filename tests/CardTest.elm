module CardTest exposing (suite)

import Chart.Card
import Expect
import Test exposing (Test)
import Tree exposing (Death(..), Person)


suite : Test
suite =
    Test.describe "Chart.Card"
        [ Test.test "a card's places name one place once, lead from birth to death, and mark a lone place of death" <|
            \() ->
                [ bornAndDiedIn (Just "Leeds") (Just "Leeds")
                , bornAndDiedIn (Just "Leeds") Nothing
                , bornAndDiedIn (Just "Leeds") (Just "York")
                , bornAndDiedIn Nothing (Just "York")
                , bornAndDiedIn Nothing Nothing
                ]
                    |> List.map Chart.Card.birthAndDeathPlaces
                    |> Expect.equal [ Just "Leeds", Just "Leeds", Just "Leeds → York", Just "† York", Nothing ]
        ]


bornAndDiedIn : Maybe String -> Maybe String -> Person
bornAndDiedIn birthPlace deathPlace =
    let
        nobody : Person
        nobody =
            Tree.unnamed "someone"
    in
    { nobody
        | birthPlace = birthPlace
        , death = Died { death = { date = Nothing, place = deathPlace }, burial = Tree.unknownEvent }
    }
