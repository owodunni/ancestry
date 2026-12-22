module Sheet exposing (Msg(..), Outcome(..), Pull, dialog, panel, update)

{-| Contents that slide up from the bottom of a phone's screen, and are pulled
down to close.
-}

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Ui


type alias Pull =
    { from : Float
    , to : Float
    , held : Bool
    }


type Msg
    = Grab Float
    | PullTo Float
    | LetGo
    | TapHandle


type Outcome
    = Closed
    | Pulled (Maybe Pull)


update : Msg -> Maybe Pull -> Outcome
update msg pull =
    case msg of
        Grab y ->
            Pulled (Just { from = y, to = y, held = True })

        PullTo y ->
            Pulled
                (Maybe.map
                    (\current ->
                        if current.held then
                            { current | to = y }

                        else
                            current
                    )
                    pull
                )

        LetGo ->
            if distance pull >= distanceToClose then
                Closed

            else
                Pulled (Maybe.map (\current -> { current | held = False }) pull)

        TapHandle ->
            if distance pull > Ui.maxClickWobble then
                Pulled Nothing

            else
                Closed


distance : Maybe Pull -> Float
distance =
    Maybe.map (\pull -> max 0 (pull.to - pull.from)) >> Maybe.withDefault 0


distanceToClose : Float
distanceToClose =
    80


{-| Beside the chart on a wide screen; on a phone, a sheet over the chart,
filling the screen while editing to leave room above the keyboard.
-}
panel : { label : String, editing : Bool, pull : Maybe Pull, onSheet : Msg -> msg } -> List (Html msg) -> Html msg
panel { label, editing, pull, onSheet } contents =
    Html.aside
        [ Attr.class "sheet fixed inset-x-0 bottom-0 z-10 flex flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] shadow-[0_-4px_24px_rgb(0_0_0/0.15)] md:static md:z-auto md:max-h-full md:max-w-[420px] md:flex-[1_1_340px] md:rounded-none md:border-t-0 md:border-l md:shadow-none print:hidden"
        , Attr.class
            (if editing then
                "max-md:top-0 max-md:rounded-none max-md:border-t-0"

             else
                "max-md:max-h-[80dvh]"
            )
        , followingThePull pull
        , Attr.attribute "aria-label" label
        ]
        [ handle onSheet
        , Html.div [ Attr.class "flex min-h-0 flex-1 flex-col gap-3.5 overflow-y-auto overscroll-contain px-7 pb-7 md:pt-7" ] contents
        ]


{-| Always on the page, because taking an open dialog off it would not give
the focus back to the button that opened it.
-}
dialog : { pull : Maybe Pull, onSheet : Msg -> msg, onClose : msg } -> Maybe { title : String, contents : List (Html msg) } -> Html msg
dialog { pull, onSheet, onClose } open =
    Html.node "dialog"
        [ Attr.id dialogId
        , Attr.attribute "aria-labelledby" titleId
        , Attr.class "sheet-dialog mx-auto mt-auto mb-0 max-h-[80dvh] w-full max-w-none flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] text-ink shadow-lg backdrop:bg-black/40 open:flex md:m-auto md:max-w-md md:rounded-2xl md:border print:hidden"
        , followingThePull pull
        , Events.on "close" (Decode.succeed onClose)
        , onBackdropClick onClose
        ]
        (case open of
            Just { title, contents } ->
                [ handle onSheet
                , Html.div [ Attr.class "min-h-0 overflow-y-auto overscroll-contain px-5 pb-7 md:p-6" ]
                    (Html.div [ Attr.class "mb-3 flex min-h-11 items-center justify-between" ]
                        [ Html.h2 [ Attr.id titleId, Attr.class "min-w-0 font-serif text-2xl/tight font-bold wrap-anywhere" ] [ Html.text title ]
                        , Ui.closeButton { label = "Close", class = "max-md:hidden", onClick = onClose }
                        ]
                        :: contents
                    )
                ]

            Nothing ->
                []
        )


dialogId : String
dialogId =
    "dialog"


titleId : String
titleId =
    "dialog-title"


{-| The contents cover the whole dialog, so only a click on the backdrop has
the dialog itself as its target.
-}
onBackdropClick : msg -> Html.Attribute msg
onBackdropClick msg =
    Events.on "click"
        (Decode.at [ "target", "id" ] Decode.string
            |> Decode.andThen
                (\id ->
                    if id == dialogId then
                        Decode.succeed msg

                    else
                        Decode.fail "a click inside the dialog"
                )
        )


followingThePull : Maybe Pull -> Html.Attribute msg
followingThePull pull =
    if Maybe.map .held pull == Just True then
        Attr.style "transform" ("translateY(" ++ String.fromFloat (distance pull) ++ "px)")

    else
        Attr.class "transition-transform"


handle : (Msg -> msg) -> Html msg
handle onSheet =
    let
        onPointer : String -> Decode.Decoder Msg -> Html.Attribute msg
        onPointer event =
            Decode.map onSheet >> Events.on event

        clientY : Decode.Decoder Float
        clientY =
            Decode.field "clientY" Decode.float
    in
    Html.button
        [ Attr.type_ "button"
        , Attr.class "sheet-handle flex h-8 w-full shrink-0 cursor-grab touch-none items-center justify-center md:hidden"
        , Attr.attribute "aria-label" "Close"
        , onPointer "pointerdown" (Decode.map Grab clientY)
        , onPointer "pointermove" (Decode.map PullTo clientY)
        , onPointer "pointerup" (Decode.succeed LetGo)
        , onPointer "pointercancel" (Decode.succeed LetGo)
        , Events.onClick (onSheet TapHandle)
        ]
        [ Html.span [ Attr.class "h-1.5 w-10 rounded-full bg-rule" ] [] ]
