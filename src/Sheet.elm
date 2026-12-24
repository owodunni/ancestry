module Sheet exposing (Direction(..), Height(..), Msg(..), Pull, dialog, panel, update)

{-| Contents that slide up from the bottom of a phone's screen, and are pulled
up for more of them and down for less.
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
    | ForgetPull


type Height
    = Peeking
    | Raised
    | FillingTheScreen


type Direction
    = Up
    | Down


{-| The pull is kept once let go, so that the click ending it is not taken for
a tap.
-}
update : Height -> Msg -> Maybe Pull -> ( Maybe Direction, Maybe Pull )
update height msg pull =
    case msg of
        Grab y ->
            ( Nothing, Just { from = y, to = y, held = True } )

        PullTo y ->
            ( Nothing
            , Maybe.map
                (\current ->
                    if current.held then
                        { current | to = y }

                    else
                        current
                )
                pull
            )

        LetGo ->
            ( if height == Peeking && distanceDown pull <= -distanceFromPeeking then
                Just Up

              else if distanceDown pull >= distanceToLower height then
                Just Down

              else
                Nothing
            , Maybe.map (\current -> { current | held = False }) pull
            )

        TapHandle ->
            if abs (distanceDown pull) > Ui.maxClickWobble then
                ( Nothing, Nothing )

            else if height == Peeking then
                ( Just Up, Nothing )

            else
                ( Just Down, Nothing )

        ForgetPull ->
            ( Nothing
            , if isHeld pull then
                pull

              else
                Nothing
            )


distanceDown : Maybe Pull -> Float
distanceDown =
    Maybe.map (\pull -> pull.to - pull.from) >> Maybe.withDefault 0


distanceToLower : Height -> Float
distanceToLower height =
    if height == Peeking then
        distanceFromPeeking

    else
        80


{-| Short, as only a little of the sheet is above the edge of the screen.
-}
distanceFromPeeking : Float
distanceFromPeeking =
    30


{-| Beside the chart on a wide screen; on a phone, a sheet over the chart. It
peeks up from the bottom with only its title until raised, and fills the
screen while editing to leave room above the keyboard.
-}
panel : { label : String, title : String, lowerLabel : String, height : Height, pull : Maybe Pull, onSheet : Msg -> msg } -> List (Html msg) -> Html msg
panel { label, title, lowerLabel, height, pull, onSheet } contents =
    Html.aside
        [ Attr.class "sheet fixed inset-x-0 bottom-0 z-10 flex flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] shadow-[0_-4px_24px_rgb(0_0_0/0.15)] md:static md:z-auto md:max-h-full md:max-w-[420px] md:flex-[1_1_340px] md:rounded-none md:border-t-0 md:border-l md:shadow-none print:hidden"
        , Attr.class
            (case height of
                Peeking ->
                    "sheet--peeking max-md:max-h-[80dvh]"

                Raised ->
                    "max-md:max-h-[80dvh]"

                FillingTheScreen ->
                    "max-md:top-0 max-md:rounded-none max-md:border-t-0"
            )
        , followingThePull height pull
        , Attr.attribute "aria-label" label
        ]
        [ handle onSheet
            (if height == Peeking then
                "Show details"

             else
                lowerLabel
            )
            (if height == FillingTheScreen then
                []

             else
                [ Html.h2 [ Attr.class "truncate px-7 pb-3 text-center font-serif text-2xl/8 font-bold" ] [ Html.text title ] ]
            )
        , Html.div
            [ Attr.class "flex min-h-0 flex-1 flex-col gap-3.5 overflow-y-auto overscroll-contain px-7 pb-7 transition-[visibility] md:pt-7"
            , Attr.classList [ ( "max-md:invisible", height == Peeking && not (isHeld pull) ) ]
            ]
            contents
        ]


{-| Always on the page, because taking an open dialog off it would not give
the focus back to the button that opened it.
-}
dialog : { pull : Maybe Pull, onSheet : Msg -> msg, onClose : msg } -> Maybe { title : String, contents : List (Html msg) } -> Html msg
dialog { pull, onSheet, onClose } open =
    Html.node "dialog"
        [ Attr.id dialogId
        , Attr.attribute "aria-labelledby" titleId
        , Attr.class "sheet-dialog mx-auto mt-auto mb-0 max-h-[80dvh] has-[.picture-preview]:max-h-[92dvh] w-full max-w-none flex-col rounded-t-2xl border-t border-rule bg-panel font-sans text-[15px] text-ink shadow-lg backdrop:bg-black/40 open:flex md:m-auto md:max-w-md md:has-[.picture-preview]:max-w-3xl md:rounded-2xl md:border has-[.filter-settings]:backdrop:bg-transparent md:has-[.filter-settings]:mb-0 md:has-[.filter-settings]:max-w-3xl md:has-[.filter-settings]:rounded-b-none print:hidden"
        , followingThePull Raised pull
        , Events.on "close" (Decode.succeed onClose)
        , onBackdropClick onClose
        ]
        (case open of
            Just { title, contents } ->
                [ handle onSheet "Close" []
                , Html.div [ Attr.class "min-h-0 overflow-y-auto overscroll-contain px-5 pb-7 has-[.picture-preview]:pb-0 md:p-6 md:has-[.picture-preview]:pb-0" ]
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


isHeld : Maybe Pull -> Bool
isHeld pull =
    Maybe.map .held pull == Just True


{-| A peeking sheet rises no further than its whole height.
-}
followingThePull : Height -> Maybe Pull -> Html.Attribute msg
followingThePull height pull =
    if not (isHeld pull) then
        Attr.class "transition-transform"

    else if height == Peeking then
        Attr.style "transform" ("translateY(max(var(--sheet-peek) - 100%, " ++ String.fromFloat (distanceDown pull) ++ "px))")

    else
        Attr.style "transform" ("translateY(" ++ String.fromFloat (max 0 (distanceDown pull)) ++ "px)")


handle : (Msg -> msg) -> String -> List (Html msg) -> Html msg
handle onSheet label title =
    let
        onPointer : String -> Decode.Decoder Msg -> Html.Attribute msg
        onPointer event =
            Decode.map onSheet >> Events.on event

        clientY : Decode.Decoder Float
        clientY =
            Decode.field "clientY" Decode.float
    in
    Html.div
        [ Attr.class "sheet-handle shrink-0 cursor-grab touch-none select-none md:hidden"
        , onPointer "pointerdown" (Decode.map Grab clientY)
        , onPointer "pointermove" (Decode.map PullTo clientY)
        , onPointer "pointerup" (Decode.succeed LetGo)
        , onPointer "pointercancel" (Decode.succeed LetGo)
        , Events.onClick (onSheet TapHandle)
        ]
        (Html.button
            [ Attr.type_ "button"
            , Attr.class "flex h-8 w-full cursor-grab items-center justify-center"
            , Attr.attribute "aria-label" label
            ]
            [ Html.span [ Attr.class "h-1.5 w-10 rounded-full bg-rule" ] [] ]
            :: title
        )
