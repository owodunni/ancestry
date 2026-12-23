module View.SavePicture exposing (view)

import Chart
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Model exposing (Msg(..))
import OpenFile exposing (OpenFile)
import Picture exposing (Format(..), Look, Theme(..))
import View.Controls as Controls


view : Look -> Format -> OpenFile -> List (Html Msg)
view look format file =
    [ viewPreview look format file
    , Html.div [ Attr.class "mt-4 grid grid-cols-2 items-end gap-3" ]
        [ Controls.labelled "Colours"
            (Controls.select { chosen = look.theme, onChoose = \theme -> ChangePictureLook { look | theme = theme } }
                [ ( "White", White ), ( "Paper", Paper ), ( "Dark", Dark ) ]
            )
        , Controls.checkboxRow "Background" look.background (\background -> ChangePictureLook { look | background = background })
        ]
    , Html.div [ Attr.class "mt-4 flex flex-wrap items-center justify-end gap-x-4 gap-y-3" ]
        [ Html.p [ Attr.class "min-w-0 flex-[1_1_16rem] text-sm text-ink-soft" ]
            [ Html.text
                (case format of
                    Pdf ->
                        "Opens your browser’s print window. Choose “Save as PDF” there, or a printer."

                    Svg ->
                        "Downloads a drawing that stays sharp at any size."
                )
            ]
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "min-h-11 rounded-lg bg-gold px-4 font-medium text-paper max-md:w-full"
            , Events.onClick (SavePicture format)
            ]
            [ Html.text (Picture.titleOf format) ]
        ]
    ]


{-| `picture-preview` is defined in picture.ts: it sets `--picture-scale` to
fit the picture, and saves what it shows.
-}
viewPreview : Look -> Format -> OpenFile -> Html Msg
viewPreview look format { treeWithPhotos, layout, chips } =
    Html.node "picture-preview"
        [ Attr.class "picture-preview"
        , Attr.classList [ ( "picture-preview--see-through", format == Svg && not look.background ) ]
        , Attr.attribute "role" "region"
        , Attr.attribute "aria-label" "Preview"
        , Attr.tabindex 0
        ]
        [ Html.div
            [ Attr.class ("picture-sheet " ++ Picture.themeClass look.theme)

            -- Attr.style cannot set custom properties.
            , Attr.attribute "style" ("--picture-width:" ++ String.fromFloat layout.width ++ ";--picture-height:" ++ String.fromFloat layout.height)
            , Attr.attribute "inert" ""
            ]
            [ Html.div [ Attr.class "picture", Attr.classList [ ( "bg-paper", look.background ) ] ]
                [ Chart.viewPicture
                    { tree = treeWithPhotos
                    , layout = layout
                    , chips = chips
                    , background = look.background
                    , onSelect = doNothing
                    , onToggleBranch = doNothing
                    , onChip = doNothing
                    }
                ]
            ]
        ]


{-| At the top level so that it is the same function on every redraw, which
keeps the drawing lazy.
-}
doNothing : a -> Msg
doNothing _ =
    NoOp
