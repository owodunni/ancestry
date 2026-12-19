module Main exposing (Model, Msg(..), OpenFile, init, main, update, view)

import Browser
import Chart
import Dict
import File exposing (File)
import File.Download
import File.Select
import Html exposing (Html)
import Html.Attributes as Attr
import Html.Events as Events
import Knowledge
import Layout
import Set
import Task
import Tree exposing (Person, PersonId, Tree)
import TreeFile


main : Program () Model Msg
main =
    Browser.element
        { init = \() -> ( init, Cmd.none )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }



-- MODEL


type alias Model =
    { file : Maybe OpenFile

    -- Why the last file could not be opened, if it could not.
    , problem : Maybe String
    }


{-| A tree read from a file, kept under the file's name so that saving it
writes back a file of the same name.
-}
type alias OpenFile =
    { name : String
    , tree : Tree

    -- Whose details are open in the side panel, if anyone's.
    , selected : Maybe PersonId
    }


init : Model
init =
    { file = Nothing
    , problem = Nothing
    }



-- UPDATE


type Msg
    = Open
    | Opened File
    | Read String String
    | Save
    | Select PersonId
    | SetFeatured PersonId Bool


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Open ->
            ( model, File.Select.file [ "application/json", ".json" ] Opened )

        Opened file ->
            ( model, Task.perform (Read (File.name file)) (File.toString file) )

        Read name text ->
            case TreeFile.decode text of
                Ok tree ->
                    ( { file = Just { name = name, tree = tree, selected = Nothing }, problem = Nothing }, Cmd.none )

                Err problem ->
                    ( { model | problem = Just (name ++ ": " ++ problem) }, Cmd.none )

        Save ->
            ( model
            , model.file
                |> Maybe.map (\file -> File.Download.string file.name "application/json" (TreeFile.encode file.tree))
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
            ( mapFile (\file -> { file | tree = Tree.setFeatured id featured file.tree }) model, Cmd.none )


mapFile : (OpenFile -> OpenFile) -> Model -> Model
mapFile f model =
    { model | file = Maybe.map f model.file }



-- VIEW


view : Model -> Html Msg
view model =
    Html.div [ Attr.class "flex min-h-screen flex-col" ]
        (viewTopBar model
            :: (case model.file of
                    Just file ->
                        viewTree file

                    Nothing ->
                        viewNothingOpen
               )
        )


viewTopBar : Model -> Html Msg
viewTopBar model =
    Html.header [ Attr.class "flex flex-wrap items-center gap-3 border-b border-rule bg-panel px-8 py-2 font-sans text-[15px] print:hidden" ]
        [ Html.p [ Attr.class "mr-auto font-serif text-xl font-semibold" ] [ Html.text "Ancestry" ]
        , case model.problem of
            Just problem ->
                Html.p [ Attr.class "text-unknown", Attr.attribute "role" "alert" ] [ Html.text problem ]

            Nothing ->
                Html.text ""
        , Html.nav [ Attr.class "flex gap-2", Attr.attribute "aria-label" "File" ]
            [ topBarButton [ Events.onClick Open ] "Open…"
            , topBarButton [ Events.onClick Save, Attr.disabled (model.file == Nothing) ] "Save"
            ]
        ]


topBarButton : List (Html.Attribute Msg) -> String -> Html Msg
topBarButton attributes label =
    Html.button
        (Attr.type_ "button"
            :: Attr.class "min-h-11 cursor-pointer rounded-lg border border-rule bg-card px-4 font-medium disabled:cursor-default disabled:opacity-50"
            :: attributes
        )
        [ Html.text label ]


viewNothingOpen : List (Html Msg)
viewNothingOpen =
    [ Html.main_ [ Attr.class "flex flex-1 flex-col items-center justify-center gap-2 p-8 text-center" ]
        [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ] [ Html.text "No family tree open" ]
        , Html.p [ Attr.class "text-lg text-ink-soft italic" ] [ Html.text "Open a family tree file from your computer to see it here." ]
        ]
    ]


viewTree : OpenFile -> List (Html Msg)
viewTree { tree, selected } =
    [ Html.main_ [ Attr.class "flex min-h-0 flex-1 flex-col" ]
        [ Html.div [ Attr.class "border-b border-rule px-8 pt-6 pb-4" ]
            [ Html.h1 [ Attr.class "text-4xl/tight font-semibold" ]
                [ Html.text tree.name ]
            , Html.p [ Attr.class "mt-1 text-lg text-ink-soft italic" ] [ Html.text (summary tree) ]
            ]
        , Html.div [ Attr.class "flex min-h-0 flex-1 flex-wrap" ]
            [ Html.section [ Attr.class "min-w-0 flex-[999_1_560px] overflow-auto print:overflow-visible", Attr.attribute "aria-label" "Family tree" ]
                [ Chart.view
                    { tree = tree
                    , layout = Layout.layout (Chart.sizeOf tree) tree
                    , selected = selected
                    , onSelect = Select
                    }
                ]
            , selected
                |> Maybe.andThen (\id -> Tree.person id tree)
                |> Maybe.map (viewPanel tree)
                |> Maybe.withDefault (Html.text "")
            ]
        ]
    ]


summary : Tree -> String
summary tree =
    let
        generations : Int
        generations =
            Layout.generations tree |> Dict.values |> Set.fromList |> Set.size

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
        [ Attr.class "flex flex-[1_1_340px] flex-col gap-3.5 border-t border-rule bg-panel p-7 font-sans text-[15px] md:max-w-[420px] md:border-t-0 md:border-l print:hidden"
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
