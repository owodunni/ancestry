module Format.ArchiveTest exposing (suite)

import Base64
import Bytes.Encode
import Dict
import Document exposing (Document)
import Expect
import Format.Archive as Archive
import Fuzz exposing (Fuzzer)
import Media exposing (Media)
import Sample
import Set
import Test exposing (Test)
import Time
import Zip
import Zip.Entry


suite : Test
suite =
    Test.describe "Format.Archive"
        [ Test.fuzz photoContents "a saved tree opens with its photos" <|
            \contents ->
                let
                    ( document, media ) =
                        withPhotos contents
                in
                Archive.encode savedAt media document
                    |> Archive.decode
                    |> Result.map (\( opened, itsMedia ) -> ( photosByName opened itsMedia, itsMedia ))
                    |> Expect.equal (Ok ( photosByName document media, media ))
        , Test.test "is a GEDZIP: gedcom.ged, and each photo where it says" <|
            \() ->
                Archive.encode savedAt (Media.add (photoPath 1) (dataUrl [ 1 ]) Media.empty) (Sample.setPhoto "johan" (photoPath 1) Sample.document)
                    |> Zip.fromBytes
                    |> Maybe.map (Zip.entries >> List.map Zip.Entry.path)
                    |> Expect.equal (Just [ "gedcom.ged", photoPath 1 ])
        , Test.test "a photo nobody shows is left out" <|
            \() ->
                Archive.encode savedAt (Media.add "media/old.jpg" (dataUrl [ 1, 2, 3 ]) Media.empty) Sample.document
                    |> Zip.fromBytes
                    |> Maybe.map (Zip.entries >> List.map Zip.Entry.path)
                    |> Expect.equal (Just [ "gedcom.ged" ])
        , Test.test "a zip from another program opens, folder and all, however it writes paths" <|
            \() ->
                Zip.fromEntries
                    [ entry "moss/My tree.GED"
                        (Bytes.Encode.string
                            (String.join "\n"
                                [ "0 HEAD"
                                , "0 @I1@ INDI"
                                , "1 OBJE"
                                , "2 FILE C:\\Photos\\Ada Moss.PNG"
                                , "1 OBJE"
                                , "2 FILE scans\\will.pdf"
                                , "0 @I2@ INDI"
                                , "1 OBJE"
                                , "2 FILE photos/bo%20moss.png"
                                ]
                            )
                        )
                    , entry "moss/photos/ada moss.png" (Bytes.Encode.unsignedInt8 7)
                    , entry "moss/photos/Bo Moss.png" (Bytes.Encode.unsignedInt8 8)
                    , entry "moss/scans/will.pdf" (Bytes.Encode.unsignedInt8 9)
                    , entry "moss/notes.txt" (Bytes.Encode.string "not mentioned")
                    ]
                    |> Zip.toBytes
                    |> Archive.decode
                    |> Result.andThen (\( document, media ) -> Archive.encode savedAt media document |> Archive.decode)
                    |> Result.map
                        (\( document, media ) ->
                            ( Dict.values (Document.toTree document).people |> List.map (.photoUrl >> Maybe.andThen (\url -> Dict.get url media))
                            , Dict.values media |> List.sort
                            )
                        )
                    |> Expect.equal
                        (Ok
                            ( [ Just "data:image/png;base64,Bw==", Just "data:image/png;base64,CA==" ]
                            , [ "data:application/pdf;base64,CQ==", "data:image/png;base64,Bw==", "data:image/png;base64,CA==" ]
                            )
                        )
        , Test.test "photos of the same name from different files keep apart" <|
            \() ->
                List.concatMap
                    (\content ->
                        Zip.fromEntries
                            [ entry "a.ged" (Bytes.Encode.string "0 HEAD\n0 @I1@ INDI\n1 OBJE\n2 FILE 1.jpg")
                            , entry "1.jpg" (Bytes.Encode.unsignedInt8 content)
                            ]
                            |> Zip.toBytes
                            |> Archive.decode
                            |> Result.map (Tuple.second >> Dict.keys)
                            |> Result.withDefault []
                    )
                    [ 1, 2 ]
                    |> Set.fromList
                    |> Set.size
                    |> Expect.equal 2
        , Test.test "an .ancestry file saved before GEDZIP still opens" <|
            \() ->
                Zip.fromEntries
                    [ entry "hartley/tree.json" (Bytes.Encode.string """{ "format": "ancestry", "version": 2, "name": "Moss", "people": [], "families": [] }""")
                    , entry "hartley/media/a.png" (Bytes.Encode.unsignedInt8 7)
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
                    |> Expect.equal (Err "This file has no GEDCOM file in it.")
        , Test.test "other files are not zip files" <|
            \() ->
                Bytes.Encode.encode (Bytes.Encode.string "{}")
                    |> Archive.decode
                    |> Expect.equal (Err "This is not a zip file, or it is damaged.")
        , Test.test "an archive is told by its name" <|
            \() ->
                List.map Archive.isArchive [ "hartley.gdz", "Hartley.GEDZIP", "hartley.zip", "hartley.ancestry", "hartley.json", "zip.ged" ]
                    |> Expect.equal [ True, True, True, True, False, False ]
        ]


photosByName : Document -> Media -> List ( String, Maybe String )
photosByName document media =
    Dict.values (Document.toTree document).people
        |> List.map (\p -> ( p.given, p.photoUrl |> Maybe.andThen (\url -> Dict.get url media) ))
        |> List.sortBy Tuple.first


photoPath : Int -> Media.Path
photoPath index =
    "media/" ++ String.padLeft 32 '0' (String.fromInt index) ++ ".jpg"


savedAt : ( Time.Zone, Time.Posix )
savedAt =
    ( Time.utc, Time.millisToPosix 1766275200000 )


photoContents : Fuzzer (List (List Int))
photoContents =
    Fuzz.listOfLengthBetween 0 4 (Fuzz.listOfLengthBetween 1 40 (Fuzz.intRange 0 255))


withPhotos : List (List Int) -> ( Document, Media )
withPhotos contents =
    List.map2 Tuple.pair (Dict.keys Sample.tree.people) contents
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( index, ( id, content ) ) ( document, media ) ->
                let
                    path : String
                    path =
                        photoPath index
                in
                ( Sample.setPhoto id path document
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
