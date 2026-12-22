module Field exposing (Field, dated, optional, required)

{-| One detail that is shown and edited as text.
-}

import Date exposing (Date)
import Tree


type alias Field a =
    { label : String
    , shown : a -> String
    , set : String -> a -> a
    }


required : String -> (a -> String) -> (String -> a -> a) -> Field a
required label get put =
    Field label get (String.trim >> put)


optional : String -> (a -> Maybe String) -> (Maybe String -> a -> a) -> Field a
optional label get put =
    Field label (get >> Maybe.withDefault "") (Tree.trimmedUnlessBlank >> put)


dated : String -> (a -> Maybe Date) -> (Maybe Date -> a -> a) -> Field a
dated label get put =
    Field label (get >> Maybe.map Date.toText >> Maybe.withDefault "") (Date.fromText >> put)
