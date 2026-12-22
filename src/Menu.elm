module Menu exposing (Config, Does(..), Item, view)

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Ui


type alias Item level msg =
    { iconPath : String
    , label : String
    , note : Maybe String
    , disabled : Bool
    , does : Does level msg
    }


type Does level msg
    = Choose msg
    | Expand level (List (Item level msg))


type alias Config level msg =
    { label : String
    , buttonId : String
    , main : level
    , open : Maybe level
    , show : level -> String -> msg
    , close : msg
    }


view : Config level msg -> List (Item level msg) -> Html msg
view config items =
    Html.nav [ Attr.attribute "aria-label" config.label, Attr.class "font-sans text-[15px] max-md:hidden print:hidden" ]
        [ Ui.viewMaybe (\_ -> Html.div [ Attr.class "fixed inset-0", Attr.attribute "aria-hidden" "true", Events.onClick config.close ] []) config.open
        , Html.div [ Attr.class "relative" ]
            [ Html.button
                [ Attr.type_ "button"
                , Attr.id config.buttonId
                , Attr.class "min-h-11 rounded-lg px-4 font-medium hover:bg-ink/10 aria-expanded:bg-ink/10"
                , Attr.attribute "aria-haspopup" "menu"
                , Attr.attribute "aria-expanded" (Ui.boolAttribute (config.open /= Nothing))
                , Events.onClick
                    (if config.open == Nothing then
                        config.show config.main (firstItemId items)

                     else
                        config.close
                    )
                ]
                [ Html.text config.label ]
            , Ui.viewMaybe
                (\open -> viewLevel config { label = config.label, position = "top-full left-0 mt-1", open = open, level = config.main, back = config.close } items)
                config.open
            ]
        ]


itemId : String -> String
itemId label =
    "menu-item-" ++ String.replace " " "-" (String.toLower label)


firstItemId : List (Item level msg) -> String
firstItemId =
    List.head >> Maybe.map (.label >> itemId) >> Maybe.withDefault ""


{-| Focus moves with the arrow keys and the pointer alike, so that only one
item is ever marked.
-}
viewLevel : Config level msg -> { label : String, position : String, open : level, level : level, back : msg } -> List (Item level msg) -> Html msg
viewLevel config { label, position, open, level, back } items =
    let
        itemIds : List String
        itemIds =
            List.filter (not << .disabled) items |> List.map (.label >> itemId)

        viewItem : Item level msg -> Html msg
        viewItem item =
            let
                id : String
                id =
                    itemId item.label

                button : { onClick : msg, onHover : msg, forward : Maybe msg } -> List (Html.Attribute msg) -> List (Html msg) -> Html msg
                button { onClick, onHover, forward } attributes trailing =
                    Html.button
                        ([ Attr.type_ "button"
                         , Attr.id id
                         , Attr.class "flex min-h-11 w-full items-center gap-3 rounded-lg px-3 text-left whitespace-nowrap -outline-offset-2 focus:bg-ink/10 aria-expanded:bg-ink/10"
                         , Attr.attribute "role" "menuitem"
                         , Attr.tabindex -1
                         , Attr.disabled item.disabled
                         , Events.onClick onClick
                         , onKey { focus = config.show level, itemIds = itemIds, focused = id, forward = forward, back = back, isSubmenu = level /= config.main, close = config.close }
                         ]
                            ++ (if item.disabled then
                                    []

                                else
                                    [ Events.onMouseEnter onHover ]
                               )
                            ++ attributes
                        )
                        (Html.span [ Attr.class "text-ink-soft" ] [ Ui.icon item.iconPath ]
                            :: Html.span [ Attr.class "flex-1" ]
                                [ Html.text item.label
                                , Ui.viewMaybe (\note -> Html.span [ Attr.class "block text-xs text-ink-soft" ] [ Html.text note ]) item.note
                                ]
                            :: trailing
                        )
            in
            case item.does of
                Choose choice ->
                    button { onClick = choice, onHover = config.show level id, forward = Nothing } [] []

                Expand submenu children ->
                    let
                        expand : msg
                        expand =
                            config.show submenu (firstItemId children)
                    in
                    Html.div [ Attr.class "relative", Attr.attribute "role" "none" ]
                        [ button { onClick = expand, onHover = config.show submenu id, forward = Just expand }
                            [ Attr.attribute "aria-haspopup" "menu", Attr.attribute "aria-expanded" (Ui.boolAttribute (open == submenu)) ]
                            [ Ui.icon "M8 5l5 5-5 5" ]
                        , if open == submenu then
                            viewLevel config { label = item.label, position = "-top-1.5 left-full ml-2.5", open = open, level = submenu, back = config.show level id } children

                          else
                            Html.text ""
                        ]
    in
    Html.div
        [ Attr.class ("absolute w-max min-w-56 rounded-xl border border-rule bg-card p-1.5 shadow-lg " ++ position)
        , Attr.attribute "role" "menu"
        , Attr.attribute "aria-label" label
        ]
        (List.map viewItem items)


onKey : { focus : String -> msg, itemIds : List String, focused : String, forward : Maybe msg, back : msg, isSubmenu : Bool, close : msg } -> Html.Attribute msg
onKey { focus, itemIds, focused, forward, back, isSubmenu, close } =
    let
        moveTo : Maybe String -> Decode.Decoder ( msg, Bool )
        moveTo =
            Maybe.map (\id -> handled (focus id)) >> Maybe.withDefault (Decode.fail "nothing to focus")

        handled : msg -> Decode.Decoder ( msg, Bool )
        handled msg =
            Decode.succeed ( msg, True )

        after : List String -> Maybe String
        after ids =
            case ids of
                id :: next :: rest ->
                    if id == focused then
                        Just next

                    else
                        after (next :: rest)

                _ ->
                    Nothing

        orElse : Maybe a -> Maybe a -> Maybe a
        orElse fallback found =
            if found == Nothing then
                fallback

            else
                found
    in
    Events.preventDefaultOn "keydown"
        (Decode.field "key" Decode.string
            |> Decode.andThen
                (\key ->
                    case key of
                        "ArrowDown" ->
                            moveTo (after itemIds |> orElse (List.head itemIds))

                        "ArrowUp" ->
                            moveTo (after (List.reverse itemIds) |> orElse (List.head (List.reverse itemIds)))

                        "Home" ->
                            moveTo (List.head itemIds)

                        "End" ->
                            moveTo (List.head (List.reverse itemIds))

                        "ArrowRight" ->
                            forward |> Maybe.map handled |> Maybe.withDefault (Decode.fail "no submenu")

                        "ArrowLeft" ->
                            if isSubmenu then
                                handled back

                            else
                                Decode.fail "not in a submenu"

                        "Escape" ->
                            handled back

                        "Tab" ->
                            handled close

                        _ ->
                            Decode.fail "not a menu key"
                )
        )
