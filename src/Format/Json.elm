module Format.Json exposing (decode, documentDecoder, encode, toValue, version)

{-| Our own JSON file format for a family tree.

    { "format": "ancestry"
    , "version": 2
    , "name": "The Hartley family"
    , "people": [ { "id": "thomas", "given": "Thomas", ... } ]
    , "families": [ { "id": "f1", "partners": [ "thomas", "ellen" ], "children": [ ... ] } ]
    }

A fact that is not known is left out of the file. A person with `"living": true`
is alive; anyone else has died, with `"death"` holding the year and place if
they are known.

The file holds the whole `Document`, so that two copies of it can be
reconciled. `"version"`, `"tieBreaker"` and `"deleted"` are written only when
they differ from a fresh import (1, 0, false). A child is written as their
id, or as `{ "id", "order", "version", "tieBreaker" }` once moved. A renamed
tree keeps its name's version and tie-breaker under `"renamed"`.

Version 1 files are read too: they are version 2 files where nothing has
changed yet, except that a family may have no `"id"`. It is then named after
its place in the list: the first is `"f1"`.

-}

import Dict exposing (Dict)
import Document exposing (ChildPlace, Document, Partnership, Versioned)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Set exposing (Set)
import Tree exposing (Death(..), FamilyId, Person, PersonId)


{-| The newest version of the format, the one written.
-}
version : Int
version =
    2


{-| The document as the text of a file, indented to be readable and to diff
well.
-}
encode : Document -> String
encode =
    toValue >> Encode.encode 2


toValue : Document -> Encode.Value
toValue document =
    Encode.object
        (List.concat
            [ [ ( "format", Encode.string "ancestry" )
              , ( "version", Encode.int version )
              , ( "name", Encode.string document.name.value )
              ]
            , if List.isEmpty (stampFields document.name) then
                []

              else
                [ ( "renamed", Encode.object (stampFields document.name) ) ]
            , [ ( "people", Encode.list (\p -> Encode.object (personFields p.value ++ stampFields p)) (Dict.values document.people) )
              , ( "families", Encode.list (encodeFamily (Document.childrenByFamily document)) (Dict.toList document.families) )
              ]
            ]
        )


stampFields : Versioned a -> List ( String, Encode.Value )
stampFields element =
    optional "version" Encode.int (unless fresh.version element.version)
        ++ optional "tieBreaker" Encode.int (unless fresh.tieBreaker element.tieBreaker)
        ++ optional "deleted" Encode.bool (unless fresh.deleted element.deleted)


fresh : Versioned ()
fresh =
    Document.imported ()


unless : a -> a -> Maybe a
unless default value =
    if value == default then
        Nothing

    else
        Just value


personFields : Person -> List ( String, Encode.Value )
personFields p =
    List.concat
        [ [ ( "id", Encode.string p.id )
          , ( "given", Encode.string p.given )
          , ( "surname", Encode.string p.surname )
          , ( "birthSurname", Encode.string p.birthSurname )
          ]
        , optional "born" Encode.int p.born
        , optional "birthPlace" Encode.string p.birthPlace
        , case p.death of
            Living ->
                [ ( "living", Encode.bool True ) ]

            Died death ->
                [ ( "death"
                  , Encode.object (optional "year" Encode.int death.year ++ optional "place" Encode.string death.place)
                  )
                ]
        , optional "occupation" Encode.string p.occupation
        , optional "photoUrl" Encode.string p.photoUrl
        , optional "story" Encode.string p.story
        , [ ( "sources", Encode.int p.sources )
          , ( "featured", Encode.bool p.featured )
          ]
        ]


encodeFamily : Dict FamilyId (List ( PersonId, Versioned ChildPlace )) -> ( FamilyId, Versioned Partnership ) -> Encode.Value
encodeFamily children ( id, family ) =
    Encode.object
        (List.concat
            [ [ ( "id", Encode.string id )
              , ( "partners", Encode.list Encode.string family.value.partners )
              ]
            , optional "married" Encode.int family.value.married
            , [ ( "children", Encode.list identity (List.indexedMap encodeChild (Dict.get id children |> Maybe.withDefault [])) ) ]
            , stampFields family
            ]
        )


encodeChild : Int -> ( PersonId, Versioned ChildPlace ) -> Encode.Value
encodeChild position ( child, place ) =
    if List.isEmpty (stampFields place) && place.value.order == position then
        Encode.string child

    else
        Encode.object
            (( "id", Encode.string child )
                :: ( "order", Encode.int place.value.order )
                :: stampFields place
            )


optional : String -> (a -> Encode.Value) -> Maybe a -> List ( String, Encode.Value )
optional key encoder value =
    case value of
        Just v ->
            [ ( key, encoder v ) ]

        Nothing ->
            []


{-| Read the text of a file, or say in words why it cannot be read.
-}
decode : String -> Result String Document
decode text =
    Decode.decodeString decoder text
        |> Result.mapError (\_ -> "This is not a family tree file.")
        |> Result.andThen identity


{-| The document as a part of some larger JSON.
-}
documentDecoder : Decoder Document
documentDecoder =
    decoder
        |> Decode.andThen
            (\result ->
                case result of
                    Ok document ->
                        Decode.succeed document

                    Err problem ->
                        Decode.fail problem
            )


{-| The families of a file as they are written, children inside.
-}
type alias FamilyEntry =
    { id : FamilyId
    , partnership : Versioned Partnership
    , children : List ( PersonId, Versioned ChildPlace )
    }


{-| The outer result fails for anything that is not our format at all; the
inner one for a file of ours that we cannot use, with a reason to show.
-}
decoder : Decoder (Result String Document)
decoder =
    Decode.field "format" Decode.string
        |> Decode.andThen
            (\format ->
                if format == "ancestry" then
                    Decode.field "version" Decode.int

                else
                    Decode.fail "not ours"
            )
        |> Decode.andThen
            (\v ->
                if v > version then
                    Decode.succeed (Err "This file was saved by a newer version of Ancestry.")

                else
                    Decode.map3 check
                        (Decode.map2 (|>) (Decode.field "name" Decode.string) (fieldOr "renamed" stampDecoder Document.imported))
                        (Decode.field "people" (Decode.list (versioned personDecoder)))
                        (Decode.field "families" (indexedList familyDecoder))
            )


check : Versioned String -> List (Versioned Person) -> List FamilyEntry -> Result String Document
check name people families =
    let
        known : Set PersonId
        known =
            Set.fromList (List.map (.value >> .id) people)
    in
    if Set.size known /= List.length people then
        Err "This file lists the same person twice."

    else if Set.size (Set.fromList (List.map .id families)) /= List.length families then
        Err "This file lists the same family twice."

    else if List.any (\family -> List.any (\id -> not (Set.member id known)) (family.partnership.value.partners ++ List.map Tuple.first family.children)) families then
        Err "This file has a family with someone who is not in it."

    else
        Ok
            { name = name
            , people = Dict.fromList (List.map (\p -> ( p.value.id, p )) people)
            , families = Dict.fromList (List.map (\family -> ( family.id, family.partnership )) families)
            , children =
                families
                    |> List.concatMap (\family -> List.map (\( child, place ) -> ( ( family.id, child ), place )) family.children)
                    |> Dict.fromList
            }


versioned : Decoder a -> Decoder (Versioned a)
versioned valueDecoder =
    Decode.map2 (|>) valueDecoder stampDecoder


stampDecoder : Decoder (a -> Versioned a)
stampDecoder =
    Decode.map3 (\v tieBreaker deleted value -> { version = v, tieBreaker = tieBreaker, deleted = deleted, value = value })
        (fieldOr "version" Decode.int fresh.version)
        (fieldOr "tieBreaker" Decode.int fresh.tieBreaker)
        (fieldOr "deleted" Decode.bool fresh.deleted)


personDecoder : Decoder Person
personDecoder =
    Decode.map8
        (\( id, given ) ( surname, birthSurname ) ( born, birthPlace ) death occupation photoUrl story ( sources, featured ) ->
            { id = id
            , given = given
            , surname = surname
            , birthSurname = Maybe.withDefault surname birthSurname
            , born = born
            , birthPlace = birthPlace
            , death = death
            , occupation = occupation
            , photoUrl = photoUrl
            , story = story
            , sources = sources
            , featured = featured
            }
        )
        (Decode.map2 Tuple.pair (Decode.field "id" Decode.string) (Decode.field "given" Decode.string))
        (Decode.map2 Tuple.pair (Decode.field "surname" Decode.string) (maybeField "birthSurname" Decode.string))
        (Decode.map2 Tuple.pair (maybeField "born" Decode.int) (maybeField "birthPlace" Decode.string))
        deathDecoder
        (maybeField "occupation" Decode.string)
        (maybeField "photoUrl" Decode.string)
        (maybeField "story" Decode.string)
        (Decode.map2 Tuple.pair
            (fieldOr "sources" Decode.int 0)
            (fieldOr "featured" Decode.bool False)
        )


deathDecoder : Decoder Death
deathDecoder =
    maybeField "living" Decode.bool
        |> Decode.andThen
            (\living ->
                if living == Just True then
                    Decode.succeed Living

                else
                    maybeField "death"
                        (Decode.map2 (\year place -> { year = year, place = place })
                            (maybeField "year" Decode.int)
                            (maybeField "place" Decode.string)
                        )
                        |> Decode.map (Maybe.withDefault { year = Nothing, place = Nothing } >> Died)
            )


{-| A family, given its place in the list to name it after if it has no id.
-}
familyDecoder : Int -> Decoder FamilyEntry
familyDecoder position =
    Decode.map3 (\id partnership children -> FamilyEntry (Maybe.withDefault ("f" ++ String.fromInt (position + 1)) id) partnership children)
        (maybeField "id" Decode.string)
        (versioned
            (Decode.map2 Partnership
                (Decode.field "partners" (Decode.list Decode.string))
                (maybeField "married" Decode.int)
            )
        )
        (fieldOr "children" (indexedList childDecoder) [])


{-| A child, given their place in the list, which is their order unless the
file says otherwise.
-}
childDecoder : Int -> Decoder ( PersonId, Versioned ChildPlace )
childDecoder position =
    Decode.oneOf
        [ Decode.string |> Decode.map (\child -> ( child, Document.imported { order = position } ))
        , Decode.map2 Tuple.pair
            (Decode.field "id" Decode.string)
            (versioned (Decode.map ChildPlace (fieldOr "order" Decode.int position)))
        ]


indexedList : (Int -> Decoder a) -> Decoder (List a)
indexedList itemDecoder =
    Decode.list Decode.value
        |> Decode.andThen
            (List.indexedMap (\position _ -> Decode.index position (itemDecoder position))
                >> List.foldr (Decode.map2 (::)) (Decode.succeed [])
            )


fieldOr : String -> Decoder a -> a -> Decoder a
fieldOr key valueDecoder default =
    maybeField key valueDecoder |> Decode.map (Maybe.withDefault default)


{-| A field that may be missing or null, but is decoded strictly when it is
there: a birth year written as text is an error, not an unknown year.
-}
maybeField : String -> Decoder a -> Decoder (Maybe a)
maybeField key valueDecoder =
    Decode.maybe (Decode.field key Decode.value)
        |> Decode.andThen
            (\present ->
                case present of
                    Just _ ->
                        Decode.field key (Decode.nullable valueDecoder)

                    Nothing ->
                        Decode.succeed Nothing
            )
