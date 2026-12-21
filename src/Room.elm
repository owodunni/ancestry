module Room exposing (Message(..), decode, encode, photos)

{-| What the open copies of a shared tree send each other through the relay.
Each copy is reconciled into the others, so the order they arrive in and
any repeats do not matter.

    { "greeting": true, "document": { "format": "ancestry", ... } }

A photo goes on its own, only when it is new, rather than with every copy.

    { "photo": "media/….jpg", "dataUrl": "data:image/jpeg;base64,…" }

-}

import Dict
import Document exposing (Document)
import Format.Json as Json
import Json.Decode as Decode
import Json.Encode as Encode
import Media exposing (Media)


type Message
    = -- Just joined, with the tree if this tab has one open. Everyone else
      -- replies with theirs.
      Greeting (Maybe Document)
    | Copy Document
    | Photo Media.Path Media.DataUrl


photos : Media -> List Message
photos =
    Dict.toList >> List.map (\( path, dataUrl ) -> Photo path dataUrl)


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

            Photo path dataUrl ->
                Encode.object [ ( "photo", Encode.string path ), ( "dataUrl", Encode.string dataUrl ) ]
        )


decode : String -> Maybe Message
decode =
    Decode.decodeString
        (Decode.oneOf
            [ Decode.map2 (\path dataUrl -> Just (Photo path dataUrl))
                (Decode.field "photo" Decode.string)
                (Decode.field "dataUrl" Decode.string)
            , Decode.map2
                (\greeting document ->
                    if greeting then
                        Just (Greeting document)

                    else
                        Maybe.map Copy document
                )
                (Decode.field "greeting" Decode.bool)
                (Decode.maybe (Decode.field "document" Json.documentDecoder))
            ]
        )
        >> Result.toMaybe
        >> Maybe.andThen identity
