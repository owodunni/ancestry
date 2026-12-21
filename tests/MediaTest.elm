module MediaTest exposing (suite)

import Dict
import Document
import Expect
import Fuzzers
import Media
import Sample
import Test exposing (Test)
import Tree exposing (Tree)


suite : Test
suite =
    Test.describe "Media"
        [ Test.test "a photo path is swapped for the photo, and a link or a missing file is left as it is" <|
            \() ->
                Sample.document
                    |> Sample.setPhoto "johan" "media/johan.jpg"
                    |> Sample.setPhoto "rose" "https://example.org/rose.jpg"
                    |> Sample.setPhoto "ellen" "media/ellen.jpg"
                    |> Document.toTree
                    |> Media.withPhotos (Media.add "media/johan.jpg" "data:image/jpeg;base64,AA==" Media.empty)
                    |> photoOf [ "johan", "rose", "ellen" ]
                    |> Expect.equal [ Just "data:image/jpeg;base64,AA==", Just "https://example.org/rose.jpg", Just "media/ellen.jpg" ]
        , Test.fuzz Fuzzers.tree "with no files held, the tree is shown as it is" <|
            \tree ->
                Media.withPhotos Media.empty tree |> Expect.equal tree
        , Test.test "only files someone shows are kept" <|
            \() ->
                Media.empty
                    |> Media.add "media/johan.jpg" "data:,johan"
                    |> Media.add "media/old.jpg" "data:,old"
                    |> Media.usedIn (Document.toTree (Sample.setPhoto "johan" "media/johan.jpg" Sample.document))
                    |> Dict.keys
                    |> Expect.equal [ "media/johan.jpg" ]
        ]


photoOf : List String -> Tree -> List (Maybe String)
photoOf ids tree =
    List.map (\id -> Tree.person id tree |> Maybe.andThen .photoUrl) ids
