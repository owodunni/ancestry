module PaperTest exposing (suite)

import Expect
import Fuzz exposing (Fuzzer)
import Layout exposing (Size)
import Paper exposing (Arrangement, Paper(..), Sheets(..))
import Test exposing (Test)


suite : Test
suite =
    Test.describe "Fitting a chart on paper"
        [ Test.fuzz3 paper sheets chart "the whole chart fits, clear of the edges a printer cannot reach" <|
            \chosen howMany size ->
                let
                    arrangement : Arrangement
                    arrangement =
                        Paper.arrange chosen howMany size

                    assembled : Size
                    assembled =
                        Paper.assembledSize arrangement

                    edgesLeft : Float
                    edgesLeft =
                        2 * (10 - arrangement.trim) * 96 / 25.4
                in
                Expect.all
                    [ \() -> size.width * arrangement.scale |> Expect.atMost (assembled.width - edgesLeft + 0.01)
                    , \() -> size.height * arrangement.scale |> Expect.atMost (assembled.height - edgesLeft + 0.01)
                    ]
                    ()
        , Test.fuzz3 paper (Fuzz.intRange 1 24) chart "never takes more sheets than allowed" <|
            \chosen most size ->
                Paper.arrange chosen (UpTo most) size |> Paper.sheetCount |> Expect.atMost most
        , Test.fuzz3 paper (Fuzz.intRange 1 23) chart "allowing more sheets never makes the chart smaller" <|
            \chosen most size ->
                (Paper.arrange chosen (UpTo (most + 1)) size).scale
                    |> Expect.atLeast (Paper.arrange chosen (UpTo most) size).scale
        , Test.fuzz2 paper chart "enough sheets to read is always readable" <|
            \chosen size ->
                Paper.arrange chosen EnoughToRead size |> Paper.isReadable |> Expect.equal True
        , Test.test "turns the paper sideways for a wide chart" <|
            \() ->
                Paper.arrange A4 (UpTo 1) { width = 2000, height = 800 }
                    |> Expect.all
                        [ Paper.isSideways >> Expect.equal True
                        , .pageWidth >> Expect.within (Expect.Absolute 0.01) 297
                        , .trim >> Expect.within (Expect.Absolute 0.01) 0
                        ]
        , Test.test "turns the paper sideways even when the chart would fit either way" <|
            \() ->
                Paper.arrange A0 (UpTo 1) { width = 600, height = 200 }
                    |> Paper.isSideways
                    |> Expect.equal True
        , Test.test "puts sheets side by side for a very wide chart, using no more than help" <|
            \() ->
                Paper.arrange A4 (UpTo 4) { width = 8000, height = 1000 }
                    |> (\{ columns, rows } -> ( columns, rows ))
                    |> Expect.equal ( 4, 1 )
        , Test.test "a small chart takes one sheet, however many are allowed" <|
            \() ->
                Paper.arrange A3 (UpTo 24) { width = 300, height = 300 }
                    |> Paper.sheetCount
                    |> Expect.equal 1
        , Test.test "a big chart squeezed onto one sheet is not readable" <|
            \() ->
                Paper.arrange A4 (UpTo 1) { width = 8000, height = 1000 }
                    |> Paper.isReadable
                    |> Expect.equal False
        ]


paper : Fuzzer Paper
paper =
    Fuzz.oneOfValues Paper.all


sheets : Fuzzer Sheets
sheets =
    Fuzz.oneOf [ Fuzz.constant EnoughToRead, Fuzz.map UpTo (Fuzz.intRange 1 24) ]


chart : Fuzzer Size
chart =
    Fuzz.map2 Size (Fuzz.floatRange 100 20000) (Fuzz.floatRange 100 5000)
