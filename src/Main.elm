module Main exposing (Model, Msg(..), OpenFile, init, main, update, view)

import Browser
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
import Layout
import Set
import Task
import Tree exposing (Person, PersonId, Tree)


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
    , importError : Maybe String
    }


{-| A tree imported from a file, kept under the file's name so that exporting
it writes a file of the same name, as our own JSON.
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
                    ( { file = Just { name = name, tree = tree, selected = Nothing }, importError = Nothing }, Cmd.none )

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
            ( mapFile (\file -> { file | tree = Tree.setFeatured id featured file.tree }) model, Cmd.none )

        NoOp ->
            ( model, Cmd.none )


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
        [ Attr.class "flex min-h-screen flex-col"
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
                    ( file.tree.name, summary file.tree )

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
viewTree { tree, selected } =
    Html.main_ [ Attr.class "flex min-h-0 flex-1 flex-wrap" ]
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
