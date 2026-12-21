module Room exposing (Message(..), decode, encode)

{-| What the open copies of a shared tree send each other through the relay.
Each copy is reconciled into the others, so the order they arrive in and
any repeats do not matter.

    { "greeting": true, "document": { "format": "ancestry", ... } }

-}

import Document exposing (Document)
import Format.Json as Json
import Json.Decode as Decode
import Json.Encode as Encode


type Message
    = -- Just joined, with the tree if this tab has one open. Everyone else
      -- replies with theirs.
      Greeting (Maybe Document)
    | Copy Document


encode : Message -> String
encode message =
    let
        fields : Bool -> Maybe Document -> Encode.Value
        fields greeting document =
            Encode.object
                (( "greeting", Encode.bool greeting )
                    :: (document |> Maybe.map (\d -> [ ( "document", Json.toValue d ) ]) |> Maybe.withDefault [])
                )
    in
    Encode.encode 0
        (case message of
            Greeting document ->
                fields True document

            Copy document ->
                fields False (Just document)
        )


decode : String -> Maybe Message
decode =
    Decode.decodeString
        (Decode.map2
            (\greeting document ->
                if greeting then
                    Just (Greeting document)

                else
                    Maybe.map Copy document
            )
            (Decode.field "greeting" Decode.bool)
            (Decode.maybe (Decode.field "document" Json.documentDecoder))
        )
        >> Result.toMaybe
        >> Maybe.andThen identity
