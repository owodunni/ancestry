module Session exposing (Session, Unreadable(..), decode, encode)

{-| The open tree, kept by the browser for the tab it is open in, so that
reloading the page carries on where it left off.

    { "version": 1
    , "name": "hartley.json"
    , "document": { "format": "ancestry", ... }
    , "saved": { "format": "ancestry", ... }
    }

`"saved"` is the tree as last imported or exported, written only when it
differs from `"document"`, so that unsaved changes are still known as unsaved.

`"version"` is the shape of this wrapper; the document inside has a version
of its own, and `Format.Json` reads its older versions. When the wrapper
changes, raise `version` and give `decoderFor` a case for the old one that
reads it as the new shape, so older sessions still open.

-}

import Document exposing (Document)
import Format.Json as Json
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Tree exposing (Tree)


type alias Session =
    { name : String
    , document : Document
    , savedTree : Tree
    }


{-| Why a stored session did not open.
-}
type Unreadable
    = SavedByNewerVersion
    | Damaged


version : Int
version =
    1


encode : Session -> String
encode session =
    Encode.encode 0
        (Encode.object
            (( "version", Encode.int version )
                :: ( "name", Encode.string session.name )
                :: ( "document", Json.toValue session.document )
                :: (if Document.toTree session.document == session.savedTree then
                        []

                    else
                        [ ( "saved", Json.toValue (Document.fromTree session.savedTree) ) ]
                   )
            )
        )


decode : String -> Result Unreadable Session
decode text =
    if Decode.decodeString newerThanThisVersion text == Ok True then
        Err SavedByNewerVersion

    else
        Decode.decodeString (Decode.field "version" Decode.int |> Decode.andThen decoderFor) text
            |> Result.mapError (\_ -> Damaged)


{-| Whether the wrapper or the document inside it is of a version only a
newer Ancestry can read.
-}
newerThanThisVersion : Decoder Bool
newerThanThisVersion =
    let
        newerThan : Int -> List String -> Decoder Bool
        newerThan newest path =
            Decode.oneOf [ Decode.at path Decode.int |> Decode.map (\v -> v > newest), Decode.succeed False ]
    in
    Decode.map2 (||)
        (newerThan version [ "version" ])
        (newerThan Json.version [ "document", "version" ])


decoderFor : Int -> Decoder Session
decoderFor storedVersion =
    if storedVersion == 1 then
        version1

    else
        Decode.fail ("no session version " ++ String.fromInt storedVersion)


version1 : Decoder Session
version1 =
    Decode.map2 Tuple.pair
        (Decode.field "name" Decode.string)
        (Decode.field "document" Json.documentDecoder)
        |> Decode.andThen
            (\( name, document ) ->
                Decode.oneOf
                    [ Decode.field "saved" (Decode.map Document.toTree Json.documentDecoder)
                    , Decode.succeed (Document.toTree document)
                    ]
                    |> Decode.map (Session name document)
            )
