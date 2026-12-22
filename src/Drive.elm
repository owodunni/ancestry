port module Drive exposing (SavedFile, Status(..), export, isReady, loadDriveScripts, openFromDrive, signInToDrive, subscriptions, viewNotice)

import Bytes exposing (Bytes)
import File exposing (File)
import Format.Archive as Archive
import Html exposing (Html)
import Html.Attributes as Attr
import Json.Decode as Decode
import Media
import Ui


type Status
    = NotSetUp
    | Idle
    | Opening
    | Saving
    | Saved SavedFile
    | Failed String


type alias SavedFile =
    { name : String, link : String }


port loadDriveScripts : () -> Cmd msg


port openFromDrive : () -> Cmd msg


port signInToDrive : () -> Cmd msg


port exportToDrive : { name : String, dataUrl : String } -> Cmd msg


port fileFromDrive : (Decode.Value -> msg) -> Sub msg


port signedInToDrive : (() -> msg) -> Sub msg


port exportedToDrive : (SavedFile -> msg) -> Sub msg


port driveStopped : ({ problem : Maybe String } -> msg) -> Sub msg


export : String -> Bytes -> Cmd msg
export name bytes =
    Media.toDataUrl Archive.contentType bytes
        |> Maybe.map (\dataUrl -> exportToDrive { name = name, dataUrl = dataUrl })
        |> Maybe.withDefault Cmd.none


subscriptions : { picked : File -> msg, signedIn : msg, exported : SavedFile -> msg, stopped : Status -> msg } -> Sub msg
subscriptions { picked, signedIn, exported, stopped } =
    Sub.batch
        [ fileFromDrive (Decode.decodeValue File.decoder >> Result.map picked >> Result.withDefault (stopped Idle))
        , signedInToDrive (\() -> signedIn)
        , exportedToDrive exported
        , driveStopped (.problem >> Maybe.map Failed >> Maybe.withDefault Idle >> stopped)
        ]


isReady : Status -> Bool
isReady status =
    not (List.member status [ NotSetUp, Opening, Saving ])


viewNotice : { dismiss : msg } -> Status -> Html msg
viewNotice { dismiss } status =
    let
        notice : String -> List (Html msg) -> Html msg
        notice role =
            Html.div
                [ Attr.class "fixed inset-x-4 bottom-20 z-20 mx-auto flex min-h-11 w-fit max-w-prose items-center gap-3 rounded-lg border border-rule bg-card px-4 py-1 font-sans text-[15px] shadow-lg print:hidden"
                , Attr.attribute "role" role
                ]

        dismissButton : Html msg
        dismissButton =
            Ui.closeButton { label = "Dismiss", class = "-mr-3 shrink-0", onClick = dismiss }
    in
    case status of
        NotSetUp ->
            Html.text ""

        Idle ->
            Html.text ""

        Opening ->
            notice "status" [ Html.text "Opening from Google Drive…" ]

        Saving ->
            notice "status" [ Html.text "Saving to Google Drive…" ]

        Saved { name, link } ->
            notice "status"
                [ Html.p [ Attr.class "min-w-0 wrap-anywhere" ]
                    [ Html.text "Saved "
                    , Html.a [ Attr.href link, Attr.target "_blank", Attr.rel "noopener", Attr.class "font-medium underline underline-offset-4" ] [ Html.text name ]
                    , Html.text " to Google Drive."
                    ]
                , dismissButton
                ]

        Failed problem ->
            notice "alert" [ Html.p [ Attr.class "text-unknown" ] [ Html.text problem ], dismissButton ]
