module Main exposing (Anchor, Model, Msg(..), OpenFile, Scroll, init, main, update, view)

import Browser
import Browser.Dom as Dom
import Browser.Events
import Chart
import Dict
import File exposing (File)
import File.Download
import File.Select
import Format.Gedcom as Gedcom
import Format.Json as Json
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Json.Decode as Decode
import Knowledge
import Layout exposing (Layout)
import Process
import Task
import Tree exposing (Person, PersonId, Tree)


main : Program () Model Msg
main =
    Browser.element
        { init = \() -> ( init, Cmd.none )
        , update = update
        , view = view
        , subscriptions = subscriptions
        }



-- MODEL


type alias Model =
    { file : Maybe OpenFile
    , importError : Maybe String
    }


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as our own JSON.
-}
type alias OpenFile =
    { name : String
    , tree : Tree

    -- Where everyone sits on the chart. Working it out takes a while for a
    -- big tree, so it is kept here and redone only when the tree changes.
    , layout : Layout

    -- Whose details are open in the side panel, if anyone's.
    , selected : Maybe PersonId

    -- How large the chart is drawn, 1 being full size, and where to scroll
    -- once the chart has been redrawn at that size.
    , zoom : Float
    , scrollTo : Maybe Scroll
    }


{-| Where to scroll the chart to, waiting at most this many frames for the
chart to be redrawn at its new size first.
-}
type alias Scroll =
    { x : Float
    , y : Float
    , frames : Int
    }


{-| A point on the visible part of the chart, from its top left corner, and
how far the chart is scrolled.
-}
type alias Anchor =
    { scrollX : Float
    , scrollY : Float
    , x : Float
    , y : Float
    }


init : Model
init =
    { file = Nothing
    , importError = Nothing
    }



-- UPDATE


type Msg
    = Import
    | Imported File
    | Read String String
    | Export
    | Select PersonId
    | SetFeatured PersonId Bool
    | Relayout
    | ZoomBy Float
    | ZoomAround Float Anchor
    | Fit
    | Fitted Dom.Viewport
    | Frame
    | Scrolled Scroll Dom.Viewport
    | NoOp


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Import ->
            ( model, File.Select.file [ "application/json", ".json", ".ged" ] Imported )

        Imported file ->
            ( model
            , Task.perform (Read (File.name file))
                (if isGedcom (File.name file) then
                    Task.map Gedcom.latin1 (File.toBytes file)

                 else
                    File.toString file
                )
            )

        Read name text ->
            case
                if isGedcom name then
                    Gedcom.parse text

                else
                    Json.decode text
            of
                Ok tree ->
                    ( { file = Just { name = name, tree = tree, layout = layoutOf tree, selected = Nothing, zoom = 1, scrollTo = Nothing }, importError = Nothing }
                    , fit
                    )

                Err error ->
                    ( { model | importError = Just (name ++ ": " ++ error) }, Cmd.none )

        Export ->
            ( model
            , model.file
                |> Maybe.map (\file -> File.Download.string (jsonName file.name) "application/json" (Json.encode file.tree))
                |> Maybe.withDefault Cmd.none
            )

        Select id ->
            ( mapFile
                (\file ->
                    { file
                        | selected =
                            if file.selected == Just id then
                                Nothing

                            else
                                Just id
                    }
                )
                model
            , Cmd.none
            )

        SetFeatured id featured ->
            ( mapFile
                (\file ->
                    { file | tree = Tree.setFeatured id featured file.tree }
                )
                model
              -- The card changes at once; making room for it on a big
              -- chart takes a moment, so that waits until the change shows.
            , Process.sleep 30 |> Task.perform (\_ -> Relayout)
            )

        Relayout ->
            ( mapFile (\file -> { file | layout = layoutOf file.tree }) model, Cmd.none )

        ZoomBy factor ->
            ( model
            , Dom.getViewportOf chartId
                |> Task.attempt
                    (Result.map (\{ viewport } -> ZoomAround factor (Anchor viewport.x viewport.y (viewport.width / 2) (viewport.height / 2)))
                        >> Result.withDefault NoOp
                    )
            )

        ZoomAround factor anchor ->
            ( mapFile
                (\file ->
                    let
                        zoom : Float
                        zoom =
                            clamp minZoom maxZoom (file.zoom * factor)

                        scale : Float -> Float -> Float
                        scale scrolled at =
                            (scrolled + at) / file.zoom * zoom - at

                        -- Zooming again before the last zoom has scrolled
                        -- carries on from where that one is going.
                        ( scrollX, scrollY ) =
                            file.scrollTo |> Maybe.map (\s -> ( s.x, s.y )) |> Maybe.withDefault ( anchor.scrollX, anchor.scrollY )
                    in
                    { file | zoom = zoom, scrollTo = Just (Scroll (scale scrollX anchor.x) (scale scrollY anchor.y) 10) }
                )
                model
            , Cmd.none
            )

        Fit ->
            ( model, fit )

        Fitted { viewport } ->
            ( mapFile
                (\file ->
                    { file
                        | zoom = clamp minZoom 1 (min (viewport.width / file.layout.width) (viewport.height / file.layout.height) |> max (viewport.width / file.layout.width / 4))
                        , scrollTo = Just (Scroll 0 0 10)
                    }
                )
                model
            , Cmd.none
            )

        Frame ->
            ( model
            , case model.file |> Maybe.andThen .scrollTo of
                Just scroll ->
                    Dom.getViewportOf chartId |> Task.attempt (Result.map (Scrolled scroll) >> Result.withDefault NoOp)

                Nothing ->
                    Cmd.none
            )

        Scrolled scroll { scene, viewport } ->
            case model.file of
                Just file ->
                    if abs (scene.width - max viewport.width (file.layout.width * file.zoom)) < 2 || scroll.frames <= 0 then
                        ( { model | file = Just { file | scrollTo = Nothing } }
                        , Dom.setViewportOf chartId scroll.x scroll.y |> Task.attempt (\_ -> NoOp)
                        )

                    else
                        ( { model | file = Just { file | scrollTo = Just { scroll | frames = scroll.frames - 1 } } }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    if (model.file |> Maybe.andThen .scrollTo) == Nothing then
        Sub.none

    else
        Browser.Events.onAnimationFrame (\_ -> Frame)


{-| Zooms to show the whole chart, or at least a quarter of its width when
the whole would be too small to make out, but never larger than full size.
-}
fit : Cmd Msg
fit =
    Dom.getViewportOf chartId |> Task.attempt (Result.map Fitted >> Result.withDefault NoOp)


chartId : String
chartId =
    "chart"


minZoom : Float
minZoom =
    0.03


maxZoom : Float
maxZoom =
    2


{-| Ctrl and the wheel, or pinching a trackpad, zooms in or out around the
pointer. The wheel alone scrolls as usual.
-}
onPinch : Html.Attribute Msg
onPinch =
    Events.preventDefaultOn "wheel"
        (Decode.field "ctrlKey" Decode.bool
            |> Decode.andThen
                (\ctrl ->
                    if ctrl then
                        Decode.map2 (\delta anchor -> ( ZoomAround (e ^ (clamp -50 50 delta * -0.01)) anchor, True ))
                            (Decode.field "deltaY" Decode.float)
                            anchorDecoder

                    else
                        Decode.fail "scrolling, not zooming"
                )
        )


anchorDecoder : Decode.Decoder Anchor
anchorDecoder =
    let
        target : String -> Decode.Decoder Float
        target field =
            Decode.at [ "currentTarget", field ] Decode.float

        -- How far the chart is from the page's edge, through the element
        -- it is placed in.
        offset : String -> Decode.Decoder Float
        offset field =
            Decode.map2 (+)
                (target field)
                (Decode.oneOf [ Decode.at [ "currentTarget", "offsetParent", field ] Decode.float, Decode.succeed 0 ])
    in
    Decode.map4 Anchor
        (target "scrollLeft")
        (target "scrollTop")
        (Decode.map2 (-) (Decode.field "clientX" Decode.float) (offset "offsetLeft"))
        (Decode.map2 (-) (Decode.field "clientY" Decode.float) (offset "offsetTop"))


layoutOf : Tree -> Layout
layoutOf tree =
    Layout.layout (Chart.sizeOf tree) tree


isGedcom : String -> Bool
isGedcom name =
    String.endsWith ".ged" (String.toLower name)


{-| "trad.ged" is exported as "trad.json".
-}
jsonName : String -> String
jsonName name =
    if isGedcom name then
        String.dropRight 4 name ++ ".json"

    else
        name


mapFile : (OpenFile -> OpenFile) -> Model -> Model
mapFile f model =
    { model | file = Maybe.map f model.file }



-- VIEW


view : Model -> Html Msg
view model =
    Html.div
        [ Attr.class "flex min-h-screen flex-col md:h-screen"
        , Events.preventDefaultOn "dragover" (Decode.succeed ( NoOp, True ))
        , Events.preventDefaultOn "drop" (Decode.map (\file -> ( Imported file, True )) droppedFile)
        ]
        [ viewHeader model
        , case model.file of
            Just file ->
                viewTree file

            Nothing ->
                Html.main_ [ Attr.class "flex-1" ] []
        ]


{-| The family's name and summary, with the file buttons on the right, above
where the side panel opens.
-}
viewHeader : Model -> Html Msg
viewHeader model =
    let
        ( title, subtitle ) =
            case model.file of
                Just file ->
                    ( file.tree.name, summary file )

                Nothing ->
                    ( "No family tree open", "Import a family tree file from your computer, or drop one on the page, to see it here." )
    in
    Html.header [ Attr.class "flex flex-wrap items-start gap-x-6 gap-y-3 border-b border-rule px-8 pt-6 pb-4" ]
        [ Html.div [ Attr.class "mr-auto" ]
            [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ] [ Html.text title ]
            , Html.p [ Attr.class "mt-1 text-lg text-ink-soft italic" ] [ Html.text subtitle ]
            , case model.importError of
                Just error ->
                    Html.p [ Attr.class "mt-2 font-sans text-[15px] text-unknown", Attr.attribute "role" "alert" ] [ Html.text error ]

                Nothing ->
                    Html.text ""
            ]
        , Html.nav [ Attr.class "flex gap-2 font-sans text-[15px] print:hidden", Attr.attribute "aria-label" "File" ]
            [ fileButton [ Events.onClick Import ] "Import…"
            , fileButton [ Events.onClick Export, Attr.disabled (model.file == Nothing) ] "Export"
            ]
        ]


{-| The first file dropped on the page; a drop with no file is ignored.
-}
droppedFile : Decode.Decoder File
droppedFile =
    Decode.at [ "dataTransfer", "files" ] (Decode.index 0 File.decoder)


fileButton : List (Html.Attribute Msg) -> String -> Html Msg
fileButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 cursor-pointer rounded-lg border border-rule bg-card px-4 font-medium disabled:cursor-default disabled:opacity-50"
            :: attributes
        )
        [ Html.text label ]


viewTree : OpenFile -> Html Msg
viewTree { tree, layout, selected, zoom } =
    Html.main_ [ Attr.class "relative flex min-h-0 flex-1 flex-wrap" ]
        [ Html.section
            [ Attr.id chartId
            , Attr.class "min-h-[60vh] min-w-0 flex-[999_1_560px] overflow-auto md:max-h-full md:min-h-0 print:overflow-visible"
            , Attr.attribute "aria-label" "Family tree"
            , onPinch
            ]
            [ Chart.view
                { tree = tree
                , layout = layout
                , selected = selected
                , onSelect = Select
                , zoom = zoom
                }
            ]
        , viewZoom zoom
        , selected
            |> Maybe.andThen (\id -> Tree.person id tree)
            |> Maybe.map (viewPanel tree)
            |> Maybe.withDefault (Html.text "")
        ]


{-| The zoom buttons, floating over the bottom left of the chart.
-}
viewZoom : Float -> Html Msg
viewZoom zoom =
    Html.div
        [ Attr.class "zoom absolute bottom-4 left-4 flex items-center rounded-lg border border-rule bg-card font-sans text-[15px] shadow-sm print:hidden"
        , Attr.attribute "role" "group"
        , Attr.attribute "aria-label" "Zoom"
        ]
        [ zoomButton [ Events.onClick (ZoomBy (1 / 1.5)), Attr.disabled (zoom <= minZoom), Attr.attribute "aria-label" "Zoom out" ] "−"
        , Html.output [ Attr.class "w-14 text-center tabular-nums", Attr.attribute "aria-live" "polite" ]
            [ Html.text (String.fromInt (round (zoom * 100)) ++ "%") ]
        , zoomButton [ Events.onClick (ZoomBy 1.5), Attr.disabled (zoom >= maxZoom), Attr.attribute "aria-label" "Zoom in" ] "+"
        , zoomButton [ Events.onClick Fit, Attr.class "border-l border-rule px-3 font-medium" ] "Fit"
        ]


zoomButton : List (Html.Attribute Msg) -> String -> Html Msg
zoomButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 min-w-11 cursor-pointer text-lg disabled:cursor-default disabled:opacity-40"
            :: attributes
        )
        [ Html.text label ]


{-| How many generations, counted as the rows of the largest family on
the chart, how many surnames, and how far back the tree goes.
-}
summary : OpenFile -> String
summary { tree, layout } =
    let
        generations : Int
        generations =
            List.length layout.bands

        earliest : String
        earliest =
            Dict.values tree.people |> List.filterMap .born |> List.minimum |> Maybe.map String.fromInt |> Maybe.withDefault "?"

        surnames : Int
        surnames =
            List.length (Tree.surnames tree)
    in
    String.fromInt generations ++ " generations · " ++ String.fromInt surnames ++ " surnames · " ++ earliest ++ " – today"


viewPanel : Tree -> Person -> Html Msg
viewPanel tree p =
    Html.aside
        [ Attr.class "flex flex-[1_1_340px] flex-col gap-3.5 overflow-y-auto border-t md:max-h-full border-rule bg-panel p-7 font-sans text-[15px] md:max-w-[420px] md:border-t-0 md:border-l print:hidden"
        , Attr.attribute "aria-label" "Selected person"
        ]
        [ Html.div [ Attr.class "flex items-center gap-4" ]
            ((case p.photoUrl of
                Just url ->
                    [ Html.img [ Attr.class "photo photo--large", Attr.src url, Attr.alt "" ] [] ]

                Nothing ->
                    []
             )
                ++ [ Html.div [ Attr.class "text-ink-soft" ]
                        [ Html.h2 [ Attr.class "mb-1 font-serif text-[28px]/tight font-bold text-ink" ] [ Html.text (p.given ++ " " ++ p.surname) ]
                        , Html.p [] [ Html.text (Chart.lifespan p) ]
                        , Html.p []
                            [ Html.text
                                (if p.birthSurname == p.surname then
                                    "Born " ++ p.birthSurname

                                 else
                                    "Born " ++ p.birthSurname ++ ", " ++ p.surname ++ " by marriage"
                                )
                            ]
                        ]
                   ]
            )
        , Html.label [ Attr.class "flex min-h-11 cursor-pointer items-center gap-3 rounded-lg border border-rule bg-card px-3.5 font-medium" ]
            [ Html.input
                [ Attr.type_ "checkbox"
                , Attr.class "size-5 accent-gold"
                , Attr.checked p.featured
                , Events.onCheck (SetFeatured p.id)
                ]
                []
            , Html.text "Feature on the chart"
            ]
        , Html.dl [ Attr.class "grid grid-cols-[auto_1fr]" ]
            (List.concatMap
                (\fact ->
                    [ Html.dt [ Attr.class "border-b border-rule py-1.5 text-ink-soft" ] [ Html.text fact.label ]
                    , Html.dd
                        [ Attr.classList
                            [ ( "border-b border-rule py-1.5 text-right font-medium", True )
                            , ( "text-unknown", not fact.known )
                            ]
                        ]
                        [ Html.text fact.value ]
                    ]
                )
                (Knowledge.factsExceptPhotoAndStory tree p)
            )
        , case p.story of
            Just story ->
                Html.div []
                    [ Html.h3 [ Attr.class "mt-2 text-xs font-semibold tracking-[0.14em] text-ink-soft uppercase" ] [ Html.text "Story" ]
                    , Html.p [ Attr.class "mt-1 font-serif text-lg/snug" ] [ Html.text story ]
                    ]

            Nothing ->
                Html.text ""
        ]
