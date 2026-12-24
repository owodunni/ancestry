module View.Dialog exposing (contents)

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Model exposing (Dialog(..), Model, Msg(..))
import Picture exposing (Format(..))
import Ui exposing (icon, textButton)
import View.Filter
import View.Places as Places exposing (Place)
import View.SavePicture


contents : Model -> Dialog -> { title : String, contents : List (Html Msg) }
contents model dialog =
    case dialog of
        FileMenu ->
            { title = "File", contents = fileMenu model }

        ImportFrom ->
            { title = "Import from", contents = viewPlaces (Places.toImportFrom model) }

        ExportTo ->
            { title = "Export to", contents = viewPlaces (Places.toExportTo model) }

        PictureOptions format ->
            { title = Picture.titleOf format
            , contents = model.file |> Maybe.map (View.SavePicture.view model.pictureOptions format) |> Maybe.withDefault []
            }

        Filter ->
            { title = "Filter", contents = model.file |> Maybe.map View.Filter.view |> Maybe.withDefault [] }

        ConfirmNewTree ->
            { title = "Start a new tree?", contents = confirmLosingChanges "Start a new tree" StartNewTree }

        ConfirmImport name imported ->
            { title = "Open " ++ name ++ "?", contents = confirmLosingChanges "Open it" (OpenImported name imported) }

        ShareLink ->
            { title = "Share", contents = shareLink model.roomLink }


fileMenu : Model -> List (Html Msg)
fileMenu model =
    let
        tile : String -> String -> Msg -> Bool -> Html Msg
        tile iconPath label action disabled =
            Html.button
                [ Attr.type_ "button"
                , Attr.class "flex min-h-20 flex-col items-center justify-center gap-2 rounded-xl border border-rule bg-card font-medium"
                , Events.onClick action
                , Attr.disabled disabled
                ]
                [ Html.span [ Attr.class "text-gold" ] [ icon iconPath ], Html.text label ]
    in
    [ Html.div [ Attr.class "grid grid-cols-3 gap-2" ]
        [ tile Places.newIcon "New…" NewTree False
        , tile Places.importIcon "Import…" (OpenDialog ImportFrom) False
        , tile Places.exportIcon "Export…" (OpenDialog ExportTo) (model.file == Nothing)
        , tile Places.pdfIcon "Save as PDF…" (OpenDialog (PictureOptions Pdf)) (Places.nothingToDraw model)
        , tile Places.svgIcon "Save as SVG…" (OpenDialog (PictureOptions Svg)) (Places.nothingToDraw model)
        , tile Places.shareIcon "Share" (OpenDialog ShareLink) (Places.nothingToShare model)
        ]
    ]


viewPlaces : List Place -> List (Html Msg)
viewPlaces places =
    [ Html.div [ Attr.class "divide-y divide-rule overflow-hidden rounded-xl border border-rule bg-card" ]
        (List.indexedMap
            (\index { iconPath, name, note, action, disabled } ->
                Html.button
                    [ Attr.type_ "button"
                    , Attr.class "flex min-h-16 w-full items-center gap-4 px-4 py-3 text-left hover:bg-band disabled:hover:bg-transparent"
                    , Attr.autofocus (index == 0)
                    , Events.onClick action
                    , Attr.disabled disabled
                    ]
                    [ Html.span [ Attr.class "text-gold" ] [ icon iconPath ]
                    , Html.span []
                        [ Html.span [ Attr.class "block font-medium" ] [ Html.text name ]
                        , Html.span [ Attr.class "block text-sm text-ink-soft" ] [ Html.text note ]
                        ]
                    ]
            )
            places
        )
    ]


confirmLosingChanges : String -> Msg -> List (Html Msg)
confirmLosingChanges label confirmed =
    [ Html.p [] [ Html.text "Changes to the open tree that you have not exported will be lost." ]
    , Html.div [ Attr.class "mt-4 flex justify-end gap-2" ]
        [ textButton [ Attr.autofocus True, Events.onClick CloseDialog ] "Cancel"
        , textButton [ Events.onClick confirmed ] label
        ]
    ]


shareLink : Maybe String -> List (Html Msg)
shareLink room =
    case room of
        Just link ->
            [ Html.p [] [ Html.text "Anyone with this link can see and change this tree with you, while it is open here." ]
            , Html.input [ Attr.readonly True, Attr.value link, Attr.attribute "aria-label" "Link to this tree", Attr.class "mt-2 w-full rounded border border-rule bg-paper px-2 py-1 text-ink-soft" ] []
            , Html.div [ Attr.class "mt-3 flex gap-2" ]
                [ textButton [ Events.onClick (CopyLink link) ] "Copy link"
                , textButton [ Events.onClick StopSharing ] "Stop sharing"
                ]
            ]

        Nothing ->
            [ Html.p [ Attr.attribute "role" "status" ] [ Html.text "Making a link…" ] ]
