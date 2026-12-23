module View.Header exposing (fileMenuButtonId, view)

import Dict
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Menu
import Model exposing (Dialog(..), Model, Msg(..), OpenMenu(..), UnopenedSession)
import OpenFile exposing (OpenFile, Panel(..))
import Picture exposing (Format(..))
import Session
import Tree
import Ui exposing (boolAttribute, icon, iconButton, problemAlert, textButton, viewMaybe)
import View.Places as Places exposing (Place)


view : Model -> Html Msg
view model =
    Html.header
        [ Attr.classList [ ( "z-20", model.openMenu /= Nothing ) ]
        , Attr.class "relative flex items-center gap-x-3 border-b border-rule px-4 py-2"
        ]
        [ viewFileMenu model
        , Html.div [ Attr.class "mr-auto min-w-0 flex-1" ]
            [ Html.div [ Attr.class "md:flex md:items-baseline md:gap-4" ]
                [ Html.h1 [ Attr.class "truncate text-xl/tight font-semibold md:text-2xl/tight" ]
                    [ model.file |> Maybe.map viewTitle |> Maybe.withDefault (Html.text "Ancestry") ]
                , viewMaybe (\file -> Html.p [ Attr.class "truncate text-xs text-ink-soft italic md:text-base" ] [ Html.text (generationsSurnamesAndSpan file) ]) model.file
                ]
            , viewMaybe (\error -> Html.div [ Attr.class "mt-2 font-sans text-[15px]" ] [ problemAlert error ]) model.importError
            , viewMaybe unopenedSessionNotice model.unopenedSession
            ]
        , Html.button
            [ Attr.type_ "button"
            , Attr.class "flex min-h-11 items-center gap-2 rounded-lg bg-gold px-4 font-sans text-[15px] font-medium text-paper max-md:hidden print:hidden"
            , Events.onClick (OpenDialog ShareLink)
            , Attr.disabled (Places.nothingToShare model)
            ]
            [ icon Places.shareIcon, Html.text "Share" ]
        , iconButton
            [ Attr.class "rounded-lg border border-rule bg-card md:hidden print:hidden"
            , Attr.attribute "aria-label" "Menu"
            , Attr.attribute "aria-haspopup" "dialog"
            , Events.onClick (OpenDialog FileMenu)
            ]
            [ icon "M3 5h14M3 10h14M3 15h14" ]
        ]


viewFileMenu : Model -> Html Msg
viewFileMenu model =
    let
        noTree : Bool
        noTree =
            model.file == Nothing

        item : String -> String -> Bool -> Menu.Does OpenMenu Msg -> Menu.Item OpenMenu Msg
        item iconPath label disabled does =
            { iconPath = iconPath, label = label, note = Nothing, disabled = disabled, does = does }
    in
    Menu.view { label = "File", buttonId = fileMenuButtonId, main = MainMenu, open = model.openMenu, show = ShowMenu, close = CloseMenu }
        [ item Places.newIcon "New tree…" False (Menu.Choose NewTree)
        , item Places.importIcon "Import from" False (Menu.Expand ImportSubmenu (List.map placeItem (Places.toImportFrom model)))
        , item Places.exportIcon "Export to" noTree (Menu.Expand ExportSubmenu (List.map placeItem (Places.toExportTo model)))
        , item Places.pdfIcon "Save as PDF…" (Places.nothingToDraw model) (Menu.Choose (OpenDialog (PictureOptions Pdf)))
        , item Places.svgIcon "Save as SVG…" (Places.nothingToDraw model) (Menu.Choose (OpenDialog (PictureOptions Svg)))
        , item "M10 2.5a7.5 7.5 0 1 0 0 15 7.5 7.5 0 0 0 0-15M10 9v5M10 6.2v.1" "About this tree" noTree (Menu.Choose ShowTreePanel)
        ]


fileMenuButtonId : String
fileMenuButtonId =
    "file-menu-button"


placeItem : Place -> Menu.Item OpenMenu Msg
placeItem { iconPath, name, note, action, disabled } =
    { iconPath = iconPath
    , label = name
    , note =
        if disabled then
            Just note

        else
            Nothing
    , disabled = disabled
    , does = Menu.Choose action
    }


viewTitle : OpenFile -> Html Msg
viewTitle file =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "block max-w-full truncate text-left decoration-rule underline-offset-4 hover:underline"
        , Attr.title "About this tree"
        , Attr.attribute "aria-expanded" (boolAttribute (Maybe.map .about file.openPanel == Just TreePanel))
        , Events.onClick ToggleTreePanel
        ]
        [ Html.text file.tree.name ]


generationsSurnamesAndSpan : OpenFile -> String
generationsSurnamesAndSpan { tree, generationCount } =
    if Dict.isEmpty tree.people then
        ""

    else
        let
            earliest : String
            earliest =
                Dict.values tree.people |> List.filterMap Tree.birthYear |> List.minimum |> Maybe.map String.fromInt |> Maybe.withDefault "?"

            surnames : Int
            surnames =
                List.length (Tree.surnames tree)
        in
        String.fromInt generationCount ++ " generations · " ++ String.fromInt surnames ++ " surnames · " ++ earliest ++ " – today"


unopenedSessionNotice : UnopenedSession -> Html Msg
unopenedSessionNotice unopened =
    Html.div [ Attr.class "mt-2 max-w-prose font-sans text-[15px]", Attr.attribute "role" "alert" ]
        [ Html.p [ Attr.class "text-unknown" ]
            [ Html.text
                (case unopened.problem of
                    Session.SavedByNewerVersion ->
                        "The tree this tab had open was kept by a newer version of Ancestry. Reload the page to get it, or download the tree to keep it."

                    Session.Damaged ->
                        "The tree this tab had open could not be opened. Download it to keep it."
                )
            ]
        , Html.p [ Attr.class "mt-1 text-ink-soft" ] [ Html.text "The next tree you open or start replaces it." ]
        , Html.div [ Attr.class "mt-2 flex gap-2" ]
            [ textButton [ Events.onClick DownloadUnopenedSession ] "Download"
            , textButton [ Events.onClick DismissUnopenedSession ] "Dismiss"
            ]
        ]
