module MainTest exposing (suite)

import Expect
import Main
import Test exposing (Test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    Test.test "view has exactly one h1, saying hello to the world" <|
        \() ->
            Main.view
                |> Query.fromHtml
                |> Query.findAll [ Selector.tag "h1" ]
                |> Expect.all
                    [ Query.count (Expect.equal 1)
                    , Query.each (Query.has [ Selector.text "Hello, World!" ])
                    ]
