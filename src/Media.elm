module Media exposing (DataUrl, Media, Path, add, empty, pathsIn, toDataUrl, usedIn, withPhotos)

{-| Files that go with a tree, such as photos, held as data URLs under the
path they have in an archive (`media/…`). A person's `photoUrl` is either
one of these paths or a link to a photo elsewhere.

Paths are named after the file's content, so the same photo always has the
same path and two copies of a tree never disagree about what a path holds.

-}

import Base64
import Bytes exposing (Bytes)
import Dict exposing (Dict)
import Tree exposing (Tree)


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


photoUrls : Tree -> List String
photoUrls tree =
    Dict.values tree.people |> List.filterMap .photoUrl


pathsIn : Tree -> List Path
pathsIn =
    photoUrls >> List.filter (String.startsWith "media/")


{-| So that a replaced photo is not kept forever.
-}
usedIn : Tree -> Media -> Media
usedIn tree =
    let
        shown : List String
        shown =
            photoUrls tree
    in
    Dict.filter (\path _ -> List.member path shown)
