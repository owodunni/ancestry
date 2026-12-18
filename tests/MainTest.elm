module MainTest exposing (suite)

import Expect
import Main
import Test exposing (Test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    Test.describe "Main"
        [ Test.test "greeting says hello to the world" <|
            \() ->
                Main.greeting
                    |> Expect.equal "Hello, World!"
        , Test.test "view renders the greeting as the only h1" <|
            \() ->
                Main.view
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Query.each (Query.has [ Selector.text Main.greeting ])
        , Test.test "view renders exactly one h1" <|
            \() ->
                Main.view
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Query.count (Expect.equal 1)
        ]
