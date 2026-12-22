module Format.Archive exposing (contentType, decode, encode, extension, extensions, isArchive)

{-| A tree with its photos as one GEDZIP file, the standard for sending a
GEDCOM file with the files it refers to. It is a zip file, so any zip tool
opens it:

    gedcom.ged       the tree (`Format.GedcomWriter`)
    media/3fa2….jpg  a photo, named in gedcom.ged by its path

Unzipping it gives an ordinary folder, and zipping that folder again, even
with the folder itself inside the zip, gives a file that opens. Files that
nothing in the tree refers to are left out when saving.

Files saved before we wrote GEDZIP, called `.ancestry`, have the tree in our
own JSON as `tree.json` instead. They still open.

-}

import Base64
import Bytes exposing (Bytes)
import Bytes.Encode
import Dict exposing (Dict)
import Document exposing (Document)
import Format.Gedcom as Gedcom
import Format.GedcomWriter as GedcomWriter
import Format.Json as Json
import Media exposing (Media)
import Time
import Tree exposing (Tree)
import Url
import Zip
import Zip.Entry as Entry exposing (Entry)


treeFile : String
treeFile =
    "gedcom.ged"


olderTreeFile : String
olderTreeFile =
    "tree.json"


contentType : String
contentType =
    "application/vnd.familysearch.gedcom+zip"


extension : String
extension =
    ".gdz"


{-| Every name an archive goes by.
-}
extensions : List String
extensions =
    [ extension, ".gedzip", ".zip", ".ancestry" ]


isArchive : String -> Bool
isArchive name =
    List.any (\known -> String.endsWith known (String.toLower name)) extensions


encode : ( Time.Zone, Time.Posix ) -> Media -> Document -> Bytes
encode ( zone, now ) media document =
    let
        tree : Tree
        tree =
            Document.toTree document

        meta : String -> Entry.Meta
        meta path =
            { path = path, lastModified = ( zone, now ), comment = Nothing }

        mediaEntries : List Entry
        mediaEntries =
            Media.usedIn tree media
                |> Dict.toList
                |> List.filterMap (\( path, url ) -> dataUrlBytes url |> Maybe.map (Entry.store (meta path)))
    in
    Zip.fromEntries
        (Entry.compress (meta treeFile) (Bytes.Encode.encode (Bytes.Encode.string (GedcomWriter.encode now tree)))
            :: mediaEntries
        )
        |> Zip.toBytes


decode : Bytes -> Result String ( Document, Media )
decode bytes =
    case Zip.fromBytes bytes of
        Nothing ->
            Err "This is not a zip file, or it is damaged."

        Just zip ->
            let
                files : List Entry
                files =
                    Zip.entries zip |> List.filter (not << Entry.isDirectory)

                outermost : (String -> Bool) -> Maybe Entry
                outermost isIt =
                    files
                        |> List.filter (Entry.basename >> isIt)
                        |> List.sortBy (Entry.path >> String.length)
                        |> List.head
            in
            case ( outermost (String.toLower >> String.endsWith ".ged"), outermost ((==) olderTreeFile) ) of
                ( Just gedcom, _ ) ->
                    decodeGedzip gedcom files

                ( Nothing, Just json ) ->
                    decodeOlder json files

                ( Nothing, Nothing ) ->
                    Err "This file has no GEDCOM file in it."


folderOf : Entry -> String
folderOf entry =
    String.dropRight (String.length (Entry.basename entry)) (Entry.path entry)


damaged : Entry -> String
damaged entry =
    Entry.path entry ++ " in this file is damaged."


decodeGedzip : Entry -> List Entry -> Result String ( Document, Media )
decodeGedzip gedcom files =
    let
        folder : String
        folder =
            folderOf gedcom

        held : Dict Media.Path Entry
        held =
            files
                |> List.filter ((/=) gedcom)
                |> List.map (\entry -> ( pathFor folder entry, entry ))
                |> Dict.fromList

        paths : Dict String Media.Path
        paths =
            Dict.toList held
                |> List.concatMap (\( path, entry ) -> [ ( comparable (Entry.path entry), path ), ( comparable (withoutFolder folder entry), path ) ])
                |> Dict.fromList

        pathOf : String -> Maybe Media.Path
        pathOf reference =
            if Dict.member reference held then
                Just reference

            else if String.startsWith "http" reference then
                Nothing

            else
                Tree.firstKnown
                    (List.map (comparable >> lookup paths)
                        [ reference, Url.percentDecode reference |> Maybe.withDefault reference ]
                    )

        addFile : Media.Path -> Entry -> Result String Media -> Result String Media
        addFile path entry =
            Result.andThen (\media -> dataUrl entry |> Maybe.map (\url -> Media.add path url media) |> Result.fromMaybe (damaged entry))
    in
    Entry.toBytes gedcom
        |> Result.mapError (\_ -> damaged gedcom)
        |> Result.andThen (Gedcom.textOfFile >> Gedcom.parseWithFiles pathOf)
        |> Result.andThen
            (\tree ->
                List.filterMap (\path -> Dict.get path held |> Maybe.map (Tuple.pair path)) (Media.pathsIn tree)
                    |> List.foldl (\( path, entry ) -> addFile path entry) (Ok Media.empty)
                    |> Result.map (Tuple.pair (Document.fromTree tree))
            )


{-| Older programs write where a file was on the computer it came from, as
"C:\\Photos\\Nils.JPG", so the end of that path will do.
-}
lookup : Dict String Media.Path -> String -> Maybe Media.Path
lookup paths reference =
    case ( Dict.get reference paths, String.indexes "/" reference ) of
        ( Just path, _ ) ->
            Just path

        ( Nothing, slash :: _ ) ->
            lookup paths (String.dropLeft (slash + 1) reference)

        ( Nothing, [] ) ->
            Nothing


comparable : String -> String
comparable =
    String.replace "\\" "/" >> String.toLower


withoutFolder : String -> Entry -> String
withoutFolder folder entry =
    if String.startsWith folder (Entry.path entry) then
        String.dropLeft (String.length folder) (Entry.path entry)

    else
        Entry.path entry


{-| Photos chosen here are named after their content already. Another
program's may be called just "1.jpg", as may those of another tree, so what
the file holds is put before its name.
-}
pathFor : String -> Entry -> Media.Path
pathFor folder entry =
    let
        simple : Char -> Char
        simple char =
            if Char.isAlphaNum char || List.member char [ '.', '-', '_' ] then
                char

            else
                '-'
    in
    if isNamedAfterContent (withoutFolder folder entry) then
        withoutFolder folder entry

    else
        String.join "/"
            [ "media"
            , String.fromInt (Entry.checksum entry) ++ "-" ++ String.fromInt (Entry.extractedSize entry)
            , String.map simple (Entry.basename entry)
            ]


isNamedAfterContent : Media.Path -> Bool
isNamedAfterContent path =
    case String.split "/" path of
        [ "media", name ] ->
            (String.length name == 36)
                && String.endsWith ".jpg" name
                && String.all Char.isHexDigit (String.left 32 name)

        _ ->
            False


decodeOlder : Entry -> List Entry -> Result String ( Document, Media )
decodeOlder tree files =
    let
        folder : String
        folder =
            folderOf tree

        addFile : Entry -> Result String Media -> Result String Media
        addFile entry =
            Result.andThen
                (\media ->
                    dataUrl entry
                        |> Maybe.map (\url -> Media.add (withoutFolder folder entry) url media)
                        |> Result.fromMaybe (damaged entry)
                )
    in
    Result.map2 Tuple.pair
        (Entry.toString tree |> Result.mapError (\_ -> damaged tree) |> Result.andThen Json.decode)
        (files
            |> List.filter (\entry -> entry /= tree && String.startsWith folder (Entry.path entry))
            |> List.foldl addFile (Ok Media.empty)
        )


dataUrl : Entry -> Maybe Media.DataUrl
dataUrl entry =
    Entry.toBytes entry
        |> Result.toMaybe
        |> Maybe.andThen (Media.toDataUrl (Media.mimeType (Entry.path entry) |> Maybe.withDefault "application/octet-stream"))


dataUrlBytes : Media.DataUrl -> Maybe Bytes
dataUrlBytes url =
    case String.split ";base64," url of
        [ _, base64 ] ->
            Base64.toBytes base64

        _ ->
            Nothing
