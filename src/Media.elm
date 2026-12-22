module Media exposing (DataUrl, Media, Path, add, empty, isImage, mimeType, pathsIn, toDataUrl, usedIn, withPhotos)

{-| Files that go with a tree, such as photos, held as data URLs under the
path they have in an archive (`media/…`). A person's `photoUrl` is either
one of these paths or a link to a photo elsewhere. Other files, such as a
scanned record, are only named in lines of GEDCOM the tree has no field for.

Paths are named after the file's content, so the same photo always has the
same path and two copies of a tree never disagree about what a path holds.

-}

import Base64
import Bytes exposing (Bytes)
import Dict exposing (Dict)
import Set exposing (Set)
import Tree exposing (Tree)
import Url


type alias Media =
    Dict Path DataUrl


type alias Path =
    String


type alias DataUrl =
    String


toDataUrl : String -> Bytes -> Maybe DataUrl
toDataUrl contentType =
    Base64.fromBytes >> Maybe.map (\base64 -> "data:" ++ contentType ++ ";base64," ++ base64)


empty : Media
empty =
    Dict.empty


add : Path -> DataUrl -> Media -> Media
add =
    Dict.insert


{-| Each person's photo path swapped for the photo itself, ready to show.
-}
withPhotos : Media -> Tree -> Tree
withPhotos media tree =
    let
        photoSource : String -> String
        photoSource photoUrl =
            Dict.get photoUrl media |> Maybe.withDefault photoUrl
    in
    { tree | people = Dict.map (\_ p -> { p | photoUrl = Maybe.map photoSource p.photoUrl }) tree.people }


pathsIn : Tree -> List Path
pathsIn =
    filesNamedIn >> Set.toList >> List.filter (String.startsWith "media/")


{-| So that a replaced photo is not kept forever.
-}
usedIn : Tree -> Media -> Media
usedIn tree =
    let
        named : Set String
        named =
            filesNamedIn tree
    in
    Dict.filter (\path _ -> Set.member path named)


filesNamedIn : Tree -> Set String
filesNamedIn tree =
    let
        people : List Tree.Person
        people =
            Dict.values tree.people
    in
    (tree.about.unreadGedcom :: List.map .unreadGedcom people ++ List.map .unreadGedcom tree.families)
        |> List.filterMap identity
        |> List.concatMap (String.lines >> List.filterMap fileNamedOnLine)
        |> List.append (List.filterMap .photoUrl people)
        |> Set.fromList


fileNamedOnLine : String -> Maybe String
fileNamedOnLine line =
    case String.words line of
        _ :: "FILE" :: rest ->
            Url.percentDecode (String.join " " rest)

        _ ->
            Nothing


isImage : String -> Bool
isImage =
    String.startsWith "image/"


{-| Told by the extension a file name ends with, or by just an extension.
-}
mimeType : String -> Maybe String
mimeType name =
    String.split "." (String.toLower name)
        |> List.reverse
        |> List.head
        |> Maybe.andThen (\extension -> Dict.get extension mimeTypes)


{-| The images are the ones browsers can show.
-}
mimeTypes : Dict String String
mimeTypes =
    Dict.fromList
        [ ( "jpg", "image/jpeg" )
        , ( "jpeg", "image/jpeg" )
        , ( "png", "image/png" )
        , ( "gif", "image/gif" )
        , ( "webp", "image/webp" )
        , ( "svg", "image/svg+xml" )
        , ( "bmp", "image/bmp" )
        , ( "avif", "image/avif" )
        , ( "pdf", "application/pdf" )
        , ( "txt", "text/plain" )
        , ( "mp3", "audio/mpeg" )
        , ( "mp4", "video/mp4" )
        ]
