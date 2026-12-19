module MainTest exposing (suite)

import Expect
import Html.Attributes as Attr
import Main exposing (Msg(..))
import Test exposing (Test)
import Test.Html.Event as Event
import Test.Html.Query as Query
import Test.Html.Selector as Selector


suite : Test
suite =
    Test.describe "Main"
        [ Test.test "the page is titled after the tree" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "h1" ]
                    |> Expect.all
                        [ Query.count (Expect.equal 1)
                        , Query.each (Query.has [ Selector.text "The Hartley family" ])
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
        , Test.test "lines are drawn as one SVG path per marriage and per child" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "svg", Selector.class "connectors" ]
                    |> Query.findAll [ Selector.tag "path" ]
                    |> Query.count (Expect.equal (5 + 9))
        , Test.test "clicking the open person again closes the panel" <|
            \() ->
                Main.init
                    |> Main.update (Select "rose")
                    |> Main.update (Select "rose")
                    |> Main.view
                    |> Query.fromHtml
                    |> Query.hasNot [ Selector.tag "aside" ]
        , Test.test "clicking someone else while the panel is open shows them instead" <|
            \() ->
                Main.init
                    |> Main.update (Select "rose")
                    |> Main.update (Select "thomas")
                    |> .selected
                    |> Expect.equal (Just "thomas")
        , Test.test "the panel lists the details but not photo or story" <|
            \() ->
                Main.view (Main.update (Select "johan") Main.init)
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "dl" ]
                    |> Expect.all
                        [ Query.has [ Selector.text "Birthplace" ]
                        , Query.hasNot [ Selector.text "Photo" ]
                        , Query.hasNot [ Selector.text "Story" ]
                        ]
        , Test.test "the panel has no what-we-know header or feature hint" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.find [ Selector.tag "aside" ]
                    |> Expect.all
                        [ Query.hasNot [ Selector.text "What we know" ]
                        , Query.hasNot [ Selector.text "Featured people get" ]
                        ]
        , Test.test "there is no legend bar" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.tag "footer" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "a photo is shown from its URL" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> card "Johan"
                    |> Query.find [ Selector.tag "img" ]
                    |> Query.has [ Selector.attribute (Attr.src "photos/silhouette.svg") ]
        , Test.test "cards carry no fact dots" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> Query.findAll [ Selector.class "dot" ]
                    |> Query.count (Expect.equal 0)
        , Test.test "surnames are coloured from the theme" <|
            \() ->
                Main.view Main.init
                    |> Query.fromHtml
                    |> card "Lily"
                    |> Query.has [ Selector.class "text-surname-2" ]
        ]


card : String -> Query.Single msg -> Query.Single msg
card given =
    Query.find [ Selector.class "card", Selector.containing [ Selector.text (given ++ " ") ] ]
