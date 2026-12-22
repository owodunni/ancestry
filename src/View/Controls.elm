module View.Controls exposing (FieldKind(..), boxClass, checkboxRow, editorField, editorHeading, factList, fieldAttributes, fieldId, inputClass, labelled, placeholderCard, sectionHeadingClass, select, textSection, twoColumns, unreadGedcomSection)

import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Knowledge
import Model exposing (Msg(..))
import OpenFile exposing (Draft)
import Ui exposing (textButton, viewMaybe)


placeholderCard : Msg -> String -> Html Msg
placeholderCard action label =
    Html.button
        [ Attr.type_ "button"
        , Attr.class "card-placeholder"
        , Attr.attribute "aria-label" ("John Doe: " ++ String.toLower label)
        , Events.onClick action
        ]
        [ Html.span [ Attr.class "card-line card-name" ] [ Html.text "John Doe" ]
        , Html.span [ Attr.class "card-line card-dates" ] [ Html.text "? – ?" ]
        , Html.span [ Attr.class "card-placeholder-action" ]
            [ Html.text ("+ " ++ label) ]
        ]


editorHeading : String -> Html Msg
editorHeading title =
    Html.div [ Attr.class "flex items-start justify-between gap-4" ]
        [ Html.h2 [ Attr.class "min-w-0 font-serif text-[28px]/tight font-bold wrap-anywhere" ] [ Html.text title ]
        , textButton [ Events.onClick (Edit False) ] "Done"
        ]


type FieldKind
    = OneLine
    | Number
    | Paragraph


editorField : Maybe Draft -> { label : String, stored : String, onLeave : String -> Msg, kind : FieldKind } -> Html Msg
editorField draft { label, stored, onLeave, kind } =
    let
        attributes : List (Html.Attribute Msg)
        attributes =
            Attr.class "py-2" :: fieldAttributes draft { id = fieldId label, stored = stored, onLeave = onLeave }
    in
    labelled label
        (case kind of
            Paragraph ->
                Html.textarea (Attr.rows 4 :: attributes) []

            Number ->
                -- Not type=number: browsers report a half-typed number as empty, which would forget it.
                Html.input (Attr.type_ "text" :: Attr.attribute "inputmode" "numeric" :: attributes) []

            OneLine ->
                Html.input (Attr.type_ "text" :: attributes) []
        )


labelled : String -> Html Msg -> Html Msg
labelled label control =
    Html.label [ Attr.class "flex min-w-0 flex-col gap-1 text-ink-soft" ] [ Html.text label, control ]


{-| Each field changes the tree when it is left, so that one field is one
step to undo.
-}
fieldAttributes : Maybe Draft -> { id : String, stored : String, onLeave : String -> Msg } -> List (Html.Attribute Msg)
fieldAttributes draft { id, stored, onLeave } =
    let
        shown : String
        shown =
            Maybe.map
                (\{ field, text } ->
                    if field == id then
                        text

                    else
                        stored
                )
                draft
                |> Maybe.withDefault stored
    in
    [ Attr.id id
    , inputClass
    , Attr.value shown
    , Events.onInput (TypeInto id)
    , Events.on "change" (Decode.map onLeave Events.targetValue)
    ]


fieldId : String -> String
fieldId label =
    "detail-" ++ String.replace " " "-" (String.toLower label)


checkboxRow : String -> Bool -> (Bool -> Msg) -> Html Msg
checkboxRow label checked onCheck =
    Html.label [ Attr.class "flex min-h-11 cursor-pointer items-center gap-3 rounded-lg border border-rule bg-card px-3.5 font-medium" ]
        [ Html.input [ Attr.type_ "checkbox", Attr.class "size-5 accent-gold", Attr.checked checked, Events.onCheck onCheck ] []
        , Html.text label
        ]


twoColumns : List (Html Msg) -> Html Msg
twoColumns =
    Html.div [ Attr.class "grid grid-cols-2 gap-3" ]


inputClass : Html.Attribute msg
inputClass =
    Attr.class "min-h-11 min-w-0 rounded-lg border border-rule bg-card px-3 text-ink"


boxClass : Html.Attribute msg
boxClass =
    Attr.class "flex flex-col gap-2 rounded-lg border border-rule p-3"


sectionHeadingClass : Html.Attribute msg
sectionHeadingClass =
    Attr.class "mt-2 text-xs font-semibold tracking-[0.14em] text-ink-soft uppercase"


factList : List Knowledge.Fact -> Html msg
factList facts =
    Html.dl [ Attr.class "grid grid-cols-[auto_1fr] [&>dt]:pr-4" ]
        (List.concatMap
            (\fact ->
                [ Html.dt [ Attr.class "border-b border-rule py-1.5 text-ink-soft" ] [ Html.text fact.label ]
                , Html.dd
                    [ Attr.classList
                        [ ( "min-w-0 border-b border-rule py-1.5 text-right font-medium wrap-anywhere whitespace-pre-line", True )
                        , ( "text-unknown", not fact.known )
                        ]
                    ]
                    [ Html.text fact.value ]
                ]
            )
            facts
        )


textSection : String -> Maybe String -> Html msg
textSection heading =
    viewMaybe
        (\words ->
            Html.div []
                [ Html.h3 [ sectionHeadingClass ] [ Html.text heading ]
                , Html.p [ Attr.class "mt-1 font-serif text-lg/snug whitespace-pre-line" ] [ Html.text words ]
                ]
        )


unreadGedcomSection : List (Maybe String) -> Html msg
unreadGedcomSection records =
    case List.filterMap identity records of
        [] ->
            Html.text ""

        known ->
            Html.details []
                [ Html.summary [ Attr.class "min-h-11 cursor-pointer content-center text-ink-soft" ] [ Html.text "Also in the imported file" ]
                , Html.p [ Attr.class "font-mono text-xs/relaxed whitespace-pre-line wrap-anywhere" ] [ Html.text (String.join "\n" known) ]
                ]


select : { chosen : a, onChoose : a -> Msg } -> List ( String, a ) -> Html Msg
select { chosen, onChoose } options =
    Html.select
        [ inputClass
        , Events.on "change"
            (Events.targetValue
                |> Decode.andThen
                    (\index ->
                        String.toInt index
                            |> Maybe.andThen (\i -> List.head (List.drop i options))
                            |> Maybe.map (\( _, option ) -> Decode.succeed (onChoose option))
                            |> Maybe.withDefault (Decode.fail "not an option")
                    )
            )
        ]
        (List.indexedMap
            (\index ( label, option ) -> Html.option [ Attr.value (String.fromInt index), Attr.selected (option == chosen) ] [ Html.text label ])
            options
        )
