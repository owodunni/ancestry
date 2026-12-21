module Format.ArchiveTest exposing (suite)

import Base64
import Bytes.Encode
import Dict
import Document exposing (Document)
import Expect
import Format.Archive as Archive
import Fuzz exposing (Fuzzer)
import Fuzzers
import Media exposing (Media)
import Sample
import Test exposing (Test)
import Time
import Zip
import Zip.Entry


suite : Test
suite =
    Test.describe "Format.Archive"
        [ Test.fuzz photos "a saved tree opens with its photos" <|
            \contents ->
                let
                    ( document, media ) =
                        withPhotos contents
                in
                Archive.encode savedAt media document
                    |> Archive.decode
                    |> Expect.equal (Ok ( document, media ))
        , Test.fuzz Fuzzers.editedDocument "any saved document opens as it was" <|
            \document ->
                Archive.encode savedAt Media.empty document
                    |> Archive.decode
                    |> Expect.equal (Ok ( document, Media.empty ))
        , Test.test "a photo nobody shows is left out" <|
            \() ->
                Archive.encode savedAt (Media.add "media/old.jpg" (dataUrl [ 1, 2, 3 ]) Media.empty) Sample.document
                    |> Archive.decode
                    |> Result.map (Tuple.second >> Dict.keys)
                    |> Expect.equal (Ok [])
        , Test.test "a zip of the unzipped folder opens, the folder's name and all" <|
            \() ->
                Zip.fromEntries
                    [ entry "hartley/tree.json" (Bytes.Encode.string """{ "format": "ancestry", "version": 2, "name": "Moss", "people": [], "families": [] }""")
                    , entry "hartley/media/a.png" (Bytes.Encode.sequence [ Bytes.Encode.unsignedInt8 7 ])
                    ]
                    |> Zip.toBytes
                    |> Archive.decode
                    |> Result.map (\( document, media ) -> ( document.name.value, Dict.toList media ))
                    |> Expect.equal (Ok ( "Moss", [ ( "media/a.png", "data:image/png;base64,Bw==" ) ] ))
        , Test.test "a zip without a tree in it says so" <|
            \() ->
                Zip.fromEntries [ entry "notes.txt" (Bytes.Encode.string "hello") ]
                    |> Zip.toBytes
                    |> Archive.decode
                    |> Expect.equal (Err "This file has no tree.json in it.")
        , Test.test "other files are not zip files" <|
            \() ->
                Bytes.Encode.encode (Bytes.Encode.string "{}")
                    |> Archive.decode
                    |> Expect.equal (Err "This is not an Ancestry file.")
        , Test.test "an .ancestry file, or a zip of one, is told by its name" <|
            \() ->
                List.map Archive.isArchive [ "hartley.ancestry", "Hartley.ANCESTRY", "hartley.zip", "HARTLEY.ZIP", "hartley.json", "zip.ged" ]
                    |> Expect.equal [ True, True, True, True, False, False ]
        ]


savedAt : ( Time.Zone, Time.Posix )
savedAt =
    ( Time.utc, Time.millisToPosix 1766275200000 )


{-| The contents of a photo for each of some of the people in the sample.
-}
photos : Fuzzer (List (List Int))
photos =
    Fuzz.listOfLengthBetween 0 4 (Fuzz.listOfLengthBetween 1 40 (Fuzz.intRange 0 255))


withPhotos : List (List Int) -> ( Document, Media )
withPhotos contents =
    List.map2 Tuple.pair (Dict.keys Sample.tree.people) contents
        |> List.foldl
            (\( id, content ) ( document, media ) ->
                let
                    path : String
                    path =
                        "media/" ++ id ++ ".jpg"
                in
                ( Document.updatePerson 1 id (\p -> { p | photoUrl = Just path }) document
                , Media.add path (dataUrl content) media
                )
            )
            ( Sample.document, Media.empty )


dataUrl : List Int -> String
dataUrl content =
    "data:image/jpeg;base64,"
        ++ (Bytes.Encode.sequence (List.map Bytes.Encode.unsignedInt8 content)
                |> Bytes.Encode.encode
                |> Base64.fromBytes
                |> Maybe.withDefault ""
           )


entry : String -> Bytes.Encode.Encoder -> Zip.Entry.Entry
entry path content =
    Zip.Entry.store { path = path, lastModified = savedAt, comment = Nothing } (Bytes.Encode.encode content)
