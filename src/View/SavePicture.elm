module View.SavePicture exposing (view)

import Chart
import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Html.Lazy
import Layout exposing (Size)
import Model exposing (Msg(..))
import OpenFile exposing (Drawing, OpenFile)
import Paper exposing (Arrangement, Sheets(..))
import Picture exposing (Cards(..), Choice(..), Format(..), Options, Theme(..))
import Tree exposing (Lineage(..), Person, PersonId, Tree)
import Ui exposing (px)
import View.Controls as Controls


view : Options -> Format -> OpenFile -> List (Html Msg)
view options format file =
    -- Lazy because a picture of other people or cards is laid out afresh.
    [ Html.Lazy.lazy3 viewPreviewAndOptions options format file ]


viewPreviewAndOptions : Options -> Format -> OpenFile -> Html Msg
viewPreviewAndOptions options format file =
    let
        drawing : Drawing
        drawing =
            OpenFile.pictureOf options file

        size : Size
        size =
            { width = drawing.layout.width, height = drawing.layout.height }

        arrangement : Arrangement
        arrangement =
            Paper.arrange options.paper options.sheets size
    in
    Html.div []
        [ viewPreview options
            drawing
            (case format of
                Pdf ->
                    Just arrangement

                Svg ->
                    Nothing
            )
        , note
            (case format of
                Pdf ->
                    howItPrints options arrangement

                Svg ->
                    "Downloads a drawing that stays sharp at any size."
            )
        , Html.div [ Attr.class "mt-3 grid grid-cols-2 items-end gap-3 md:grid-cols-3" ]
            ((case format of
                Pdf ->
                    paperControls options size

                Svg ->
                    []
             )
                ++ Controls.labelled "Cards"
                    (Controls.select { chosen = options.cards, onChoose = ChoosePictureOption << ChooseCards }
                        [ ( "As on the chart", FullCards ), ( "Names and dates only", SmallCards ) ]
                    )
                :: peopleControls options file
                ++ [ Controls.labelled "Colours"
                        (Controls.select { chosen = options.theme, onChoose = ChoosePictureOption << ChooseTheme }
                            [ ( "White", White ), ( "Paper", Paper ), ( "Dark", Dark ) ]
                        )
                   , Controls.checkboxRow "Background" options.background (ChoosePictureOption << ShowBackground)
                   ]
            )
        , Html.div [ Attr.class "sticky bottom-0 mt-1 flex justify-end bg-panel pt-3 pb-5" ]
            [ saveButton format
                (case format of
                    Pdf ->
                        PrintPicture arrangement

                    Svg ->
                        SavePictureAsSvg
                )
            ]
        ]


note : String -> Html Msg
note text =
    Html.p [ Attr.class "mt-2 text-sm text-ink-soft", Attr.attribute "aria-live" "polite" ] [ Html.text text ]


saveButton : Format -> Msg -> Html Msg
saveButton format action =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "min-h-11 rounded-lg bg-gold px-4 font-medium text-paper max-md:w-full"
        , Events.onClick action
        ]
        [ Html.text (Picture.titleOf format) ]


peopleControls : Options -> OpenFile -> List (Html Msg)
peopleControls { people } file =
    Controls.labelled "People"
        (Controls.select { chosen = people.lineage, onChoose = ChoosePictureOption << ChooseLineage }
            [ ( "Everyone on the chart", Nothing )
            , ( "Ancestors of…", Just Ancestors )
            , ( "Descendants of…", Just Descendants )
            , ( "Ancestors and descendants of…", Just Both )
            ]
        )
        :: (if people.lineage == Nothing then
                []

            else
                [ Controls.labelled "Person"
                    (Controls.select { chosen = OpenFile.pictureCentre people file, onChoose = ChoosePictureOption << ChooseRelativesOf }
                        (everyoneByName (OpenFile.peopleToPicture file))
                    )
                , Controls.labelled "Generations away"
                    (Controls.select { chosen = people.generationsAway, onChoose = ChoosePictureOption << ChooseGenerationsAway }
                        (( "All", Nothing )
                            :: (List.range 1 (max (file.generationCount - 1) (Maybe.withDefault 1 people.generationsAway))
                                    |> List.map (\generations -> ( "Up to " ++ String.fromInt generations, Just generations ))
                               )
                        )
                    )
                ]
           )


everyoneByName : Tree -> List ( String, Maybe PersonId )
everyoneByName tree =
    let
        named : Person -> ( String, Maybe PersonId )
        named p =
            ( Tree.fullName p ++ ", " ++ Tree.lifespan p, Just p.id )
    in
    Dict.values tree.people |> List.map named |> List.sortBy Tuple.first


paperControls : Options -> Size -> List (Html Msg)
paperControls options size =
    let
        sheetsToRead : Int
        sheetsToRead =
            Paper.arrange options.paper EnoughToRead size |> Paper.sheetCount
    in
    [ Controls.labelled "Paper size"
        (Controls.select { chosen = options.paper, onChoose = ChoosePictureOption << ChoosePaper }
            (List.map (\paper -> ( Paper.name paper, paper )) Paper.all)
        )
    , Controls.labelled "Sheets"
        (Controls.select { chosen = options.sheets, onChoose = ChoosePictureOption << ChooseSheets }
            (( "One", UpTo 1 )
                :: ( "Enough to read easily (" ++ String.fromInt sheetsToRead ++ ")", EnoughToRead )
                :: List.map (\most -> ( "Up to " ++ String.fromInt most, UpTo most )) [ 2, 4, 6, 9, 12, 16, 24 ]
            )
        )
    ]


howItPrints : Options -> Arrangement -> String
howItPrints options arrangement =
    let
        paper : String
        paper =
            Paper.name options.paper
                ++ (if Paper.isSideways arrangement then
                        " landscape"

                    else
                        " portrait"
                   )

        points : String
        points =
            String.fromFloat (toFloat (round (Paper.smallTextInPoints arrangement * 10)) / 10) ++ " pt"
    in
    String.join " "
        [ if Paper.sheetCount arrangement == 1 then
            "One sheet, " ++ paper ++ "."

          else
            String.fromInt (Paper.sheetCount arrangement)
                ++ " sheets, "
                ++ paper
                ++ ": "
                ++ String.fromInt arrangement.columns
                ++ " across, "
                ++ String.fromInt arrangement.rows
                ++ " down. Cut along the thin lines and join them."
        , if Paper.isReadable arrangement then
            "The small text prints at " ++ points ++ "."

          else
            "The small text prints at " ++ points ++ ", too small to read easily: try more sheets, bigger paper, fewer people or smaller cards."
        , "Next, pick a printer or “Save as PDF” in the print window."
        ]


{-| `picture-preview` is defined in picture.ts: it sets `--picture-scale` to
fit the picture, and saves what it shows.
-}
viewPreview : Options -> Drawing -> Maybe Arrangement -> Html Msg
viewPreview options { tree, layout, chips } onPaper =
    let
        chart : Html Msg
        chart =
            Chart.viewPicture
                { tree = tree
                , layout = layout
                , chips = chips
                , background = options.background
                , onSelect = doNothing
                , onToggleBranch = doNothing
                , onChip = doNothing
                }

        size : Size
        size =
            onPaper |> Maybe.map Paper.assembledSize |> Maybe.withDefault { width = layout.width, height = layout.height }
    in
    Html.node "picture-preview"
        [ Attr.class "picture-preview"
        , Attr.classList [ ( "picture-preview--see-through", onPaper == Nothing && not options.background ) ]
        , Attr.attribute "role" "region"
        , Attr.attribute "aria-label" "Preview"
        , Attr.tabindex 0
        ]
        [ Html.div
            [ Attr.class ("picture-sheet " ++ Picture.themeClass options.theme)
            , Attr.classList [ ( "picture-sheet--paper", onPaper /= Nothing ) ]

            -- Attr.style cannot set custom properties.
            , Attr.attribute "style" ("--picture-width:" ++ String.fromFloat size.width ++ ";--picture-height:" ++ String.fromFloat size.height)
            , Attr.attribute "inert" ""
            ]
            [ Html.div [ Attr.class "picture", Attr.classList [ ( "bg-paper", options.background ) ] ]
                (case onPaper of
                    Just arrangement ->
                        [ centredOnPaper size layout.width layout.height arrangement.scale chart, viewJoins arrangement ]

                    Nothing ->
                        [ chart ]
                )
            ]
        ]


centredOnPaper : Size -> Float -> Float -> Float -> Html Msg -> Html Msg
centredOnPaper paper width height scale chart =
    Html.div
        [ Attr.class "picture-on-paper"
        , Attr.style "width" (px width)
        , Attr.style "height" (px height)
        , Attr.style "left" (px ((paper.width - width * scale) / 2))
        , Attr.style "top" (px ((paper.height - height * scale) / 2))
        , Attr.style "transform" ("scale(" ++ String.fromFloat scale ++ ")")
        ]
        [ chart ]


viewJoins : Arrangement -> Html Msg
viewJoins arrangement =
    if Paper.sheetCount arrangement == 1 then
        Html.text ""

    else
        Html.div
            [ Attr.class "picture-joins"
            , Attr.style "grid-template-columns" ("repeat(" ++ String.fromInt arrangement.columns ++ ", 1fr)")
            ]
            (List.repeat (Paper.sheetCount arrangement) (Html.div [ Attr.class "picture-join" ] []))


{-| At the top level so that it is the same function on every redraw, which
keeps the drawing lazy.
-}
doNothing : a -> Msg
doNothing _ =
    NoOp
