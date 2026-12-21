module Media exposing (DataUrl, Media, Path, add, empty, isPath, resolve, usedIn)

{-| Files that go with a tree, such as photos, held as data URLs under the
path they have in an archive (`media/…`). A person's `photoUrl` is either
one of these paths or a link to a photo elsewhere.

Paths are named after the file's content, so the same photo always has the
same path and two copies of a tree never disagree about what a path holds.

-}

import Dict exposing (Dict)
import Tree exposing (Tree)


type alias Media =
    Dict Path DataUrl


type alias Path =
    String


type alias DataUrl =
    String


empty : Media
empty =
    Dict.empty


add : Path -> DataUrl -> Media -> Media
add =
    Dict.insert


{-| Where to show a photo from: the file it names, or the link as it is.
-}
resolve : Media -> String -> String
resolve media url =
    Dict.get url media |> Maybe.withDefault url


{-| Whether a person's photo is one of our files rather than a link.
-}
isPath : String -> Bool
isPath =
    String.startsWith "media/"


{-| Only the files someone in the tree shows, so that a replaced photo is
not kept forever.
-}
usedIn : Tree -> Media -> Media
usedIn tree media =
    tree.people
        |> Dict.values
        |> List.filterMap .photoUrl
        |> List.filterMap (\path -> Dict.get path media |> Maybe.map (Tuple.pair path))
        |> Dict.fromList
