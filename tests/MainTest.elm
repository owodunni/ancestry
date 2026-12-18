module MainTest exposing (suite)

import Expect
import Main exposing (Highlight(..), Msg(..))
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    Test.describe "Main"
        [ Test.test "the page is titled after the home person" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.each (Query.has [ Selector.text "Lily Chen’s family" ])
                        ]
        , Test.test "everyone gets a card" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "card" ]
                    |> Query.count (Expect.equal 15)
        , Test.test "cards are sized by what is known" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Expect.all
                        [ card "Johan" >> Query.has [ Selector.class "card--full" ]
                        , card "Thomas" >> Query.has [ Selector.class "card--middle" ]
                        , card "Rose" >> Query.has [ Selector.class "card--sparse" ]
                        , card "William" >> Query.has [ Selector.class "card--featured" ]
                        ]
        , Test.test "clicking a card selects that person" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> card "Rose"
                    |> Event.simulate Event.click
                    |> Event.expect (Select "rose")
        , Test.test "the panel shows the selected person" <|
            \() ->
                Main.view (Main.update (Select "rose") Main.init)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "h2" ]
                    |> Query.has [ Selector.text "Rose Hartley" ]
        , Test.test "the feature checkbox features the selected person" <|
            \() ->
                Main.view (Main.update (Select "rose") Main.init)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "input" ]
                    |> Event.simulate (Event.check True)
                    |> Event.expect (SetFeatured "rose" True)
        , Test.test "a featured person gets a featured card" <|
            \() ->
                Main.view (Main.update (SetFeatured "rose" True) Main.init)
                    |> Query.fromHtml
                    |> card "Rose"
                    |> Query.has [ Selector.class "card--featured" ]
        , Test.test "highlighting a direct line dims everyone else" <|
            \() ->
                Main.view (Main.update (ToggleHighlight DirectLine) Main.init)
                    |> Query.fromHtml
                    |> Expect.all
                        [ card "William" >> Query.has [ Selector.class "is-dimmed" ]
                        , card "Thomas" >> Query.hasNot [ Selector.class "is-dimmed" ]
                        , Query.find [ Selector.class "status" ] >> Query.has [ Selector.text "Direct ancestors of Lily · 11 people" ]
                        ]
        , Test.test "lines are drawn as one SVG path per marriage and per child" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Query.findAll [ Selector.tag "path" ]
                    |> Query.count (Expect.equal (5 + 9))
        , Test.test "highlighting fades the lines to people who are not lit" <|
            \() ->
                Main.view (Main.update (ToggleHighlight DirectLine) Main.init)
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "path", Selector.class "is-dimmed" ]
                    -- William, Rose, Peter and Samuel's lines from their parents
                    |> Query.count (Expect.equal 4)
        , Test.test "choosing a highlight again turns it off" <|
            \() ->
                Main.init
                    |> Main.update (ToggleHighlight (Surname "Okafor"))
                    |> Main.update (ToggleHighlight (Surname "Okafor"))
                    |> .highlight
                    |> Expect.equal Everyone
        , Test.test "needs research lights only the little known" <|
            \() ->
                Main.view (Main.update (ToggleHighlight NeedsResearch) Main.init)
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "card", Selector.class "is-dimmed" ]
                    |> Query.count (Expect.equal 12)
        ]


card : String -> Query.Single msg -> Query.Single msg
card given =
    Query.find [ Selector.class "card", Selector.containing [ Selector.text (given ++ " ") ] ]
