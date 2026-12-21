module Session exposing (Session, decode, encode)

{-| The open tree, kept in the browser between visits so that reloading the
page carries on where it left off.

    { "name": "hartley.json"
    , "document": { "format": "ancestry", ... }
    , "saved": { "format": "ancestry", ... }
    }

`"saved"` is the tree as last imported or exported, written only when it
differs from `"document"`, so that unsaved changes are still known as unsaved.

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


encode : Session -> String
encode session =
    Encode.encode 0
        (Encode.object
            (( "name", Encode.string session.name )
                :: ( "document", Json.toValue session.document )
                :: (if Document.toTree session.document == session.savedTree then
                        []

                    else
                        [ ( "saved", Json.toValue (Document.fromTree session.savedTree) ) ]
                   )
            )
        )


{-| Nothing for a session that cannot be read, such as one stored by a newer
version; starting afresh is better than failing to start.
-}
decode : String -> Maybe Session
decode =
    Decode.decodeString decoder >> Result.toMaybe


decoder : Decoder Session
decoder =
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
