module Format.Archive exposing (contentType, decode, encode, extension, isArchive)

{-| A tree with its photos, as one `.ancestry` file. It is a zip file
under another name, as a `.jar` or `.docx` is, so any zip tool opens it:

    tree.json        the tree, in our own JSON (`Format.Json`)
    media/3fa2….jpg  a photo, named in tree.json by its path

Unzipping it gives an ordinary folder, and zipping that folder again, even
with the folder itself inside the zip, gives a file that opens. Files that
nobody in the tree refers to are left out when saving.

-}

import Base64
import Bytes exposing (Bytes)
import Bytes.Encode
import Dict
import Document exposing (Document)
import Format.Json as Json
import Media exposing (Media)
import Time
import Zip
import Zip.Entry as Entry exposing (Entry)


treeFile : String
treeFile =
    "tree.json"


contentType : String
contentType =
    "application/zip"


extension : String
extension =
    ".ancestry"


{-| Includes a plain zip made by unzipping and zipping one again.
-}
isArchive : String -> Bool
isArchive name =
    List.any (\known -> String.endsWith known (String.toLower name)) [ extension, ".zip" ]


encode : ( Time.Zone, Time.Posix ) -> Media -> Document -> Bytes
encode lastModified media document =
    let
        meta : String -> Entry.Meta
        meta path =
            { path = path, lastModified = lastModified, comment = Nothing }

        mediaEntries : List Entry
        mediaEntries =
            Media.usedIn (Document.toTree document) media
                |> Dict.toList
                |> List.filterMap (\( path, dataUrl ) -> dataUrlBytes dataUrl |> Maybe.map (Entry.store (meta path)))
    in
    Zip.fromEntries
        (Entry.compress (meta treeFile) (Bytes.Encode.encode (Bytes.Encode.string (Json.encode document)))
            :: mediaEntries
        )
        |> Zip.toBytes


decode : Bytes -> Result String ( Document, Media )
decode bytes =
    case Zip.fromBytes bytes of
        Nothing ->
            Err "This is not an Ancestry file."

        Just zip ->
            let
                files : List Entry
                files =
                    Zip.entries zip |> List.filter (not << Entry.isDirectory)
            in
            case List.filter (\entry -> Entry.basename entry == treeFile) files |> List.sortBy (Entry.path >> String.length) of
                [] ->
                    Err "This file has no tree.json in it."

                tree :: _ ->
                    let
                        folder : String
                        folder =
                            String.dropRight (String.length treeFile) (Entry.path tree)
                    in
                    Result.map2 Tuple.pair
                        (Entry.toString tree |> Result.mapError (\_ -> "The tree.json in this file is damaged.") |> Result.andThen Json.decode)
                        (files
                            |> List.filter (\entry -> entry /= tree && String.startsWith folder (Entry.path entry))
                            |> List.foldl (addFile folder) (Ok Media.empty)
                        )


addFile : String -> Entry -> Result String Media -> Result String Media
addFile folder entry =
    let
        path : String
        path =
            String.dropLeft (String.length folder) (Entry.path entry)
    in
    Result.andThen
        (\media ->
            case Entry.toBytes entry |> Result.toMaybe |> Maybe.andThen (Media.toDataUrl (mimeType path)) of
                Just dataUrl ->
                    Ok (Media.add path dataUrl media)

                Nothing ->
                    Err (path ++ " in this file is damaged.")
        )


dataUrlBytes : String -> Maybe Bytes
dataUrlBytes dataUrl =
    case String.split ";base64," dataUrl of
        [ _, base64 ] ->
            Base64.toBytes base64

        _ ->
            Nothing


mimeType : String -> String
mimeType path =
    Dict.fromList [ ( "jpg", "image/jpeg" ), ( "jpeg", "image/jpeg" ), ( "png", "image/png" ), ( "gif", "image/gif" ), ( "webp", "image/webp" ), ( "svg", "image/svg+xml" ) ]
        |> Dict.get (String.split "." (String.toLower path) |> List.reverse |> List.head |> Maybe.withDefault "")
        |> Maybe.withDefault "application/octet-stream"
