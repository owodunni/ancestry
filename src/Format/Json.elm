module Format.Json exposing (decode, encode)

{-| Our own JSON file format for a family tree.

    { "format": "ancestry"
    , "version": 1
    , "name": "The Hartley family"
    , "people": [ { "id": "thomas", "given": "Thomas", ... } ]
    , "families": [ { "id": "f1", "partners": [ "thomas", "ellen" ], "children": [ ... ] } ]
    }

A fact that is not known is left out of the file. A person with `"living": true`
is alive; anyone else has died, with `"death"` holding the year and place if
they are known. A family without an `"id"`, as in older files, is named after
its place in the list: the first is `"f1"`.

-}

import Dict
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Set exposing (Set)
import Tree exposing (Death(..), Family, FamilyId, Person, Tree)


version : Int
version =
    1


{-| The tree as the text of a file, indented to be readable and to diff well.
-}
encode : Tree -> String
encode tree =
    Encode.encode 2
        (Encode.object
            [ ( "format", Encode.string "ancestry" )
            , ( "version", Encode.int version )
            , ( "name", Encode.string tree.name )
            , ( "people", Encode.list encodePerson (Dict.values tree.people) )
            , ( "families", Encode.list encodeFamily tree.families )
            ]
        )


encodePerson : Person -> Encode.Value
encodePerson p =
    Encode.object
        (List.concat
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
        )


encodeFamily : Family -> Encode.Value
encodeFamily family =
    Encode.object
        (( "id", Encode.string family.id )
            :: ( "partners", Encode.list Encode.string family.partners )
            :: optional "married" Encode.int family.married
            ++ [ ( "children", Encode.list Encode.string family.children ) ]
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
decode : String -> Result String Tree
decode text =
    Decode.decodeString decoder text
        |> Result.mapError (\_ -> "This is not a family tree file.")
        |> Result.andThen identity


{-| The outer result fails for anything that is not our format at all; the
inner one for a file of ours that we cannot use, with a reason to show.
-}
decoder : Decoder (Result String Tree)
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
                    Decode.map3 (\name people families -> check { name = name, people = Dict.fromList (List.map (\p -> ( p.id, p )) people), families = families } (List.map .id people))
                        (Decode.field "name" Decode.string)
                        (Decode.field "people" (Decode.list personDecoder))
                        (Decode.field "families" (Decode.list familyDecoder |> Decode.map (List.indexedMap (\index family -> family (positionalId index)))))
            )


check : Tree -> List String -> Result String Tree
check tree ids =
    let
        known : Set String
        known =
            Set.fromList ids
    in
    if Set.size known /= List.length ids then
        Err "This file lists the same person twice."

    else if Set.size (Set.fromList (List.map .id tree.families)) /= List.length tree.families then
        Err "This file lists the same family twice."

    else if List.any (\family -> List.any (\id -> not (Set.member id known)) (family.partners ++ family.children)) tree.families then
        Err "This file has a family with someone who is not in it."

    else
        Ok tree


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
            (maybeField "sources" Decode.int |> Decode.map (Maybe.withDefault 0))
            (maybeField "featured" Decode.bool |> Decode.map (Maybe.withDefault False))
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


positionalId : Int -> FamilyId
positionalId index =
    "f" ++ String.fromInt (index + 1)


{-| A family, given the id to use if the file has none for it.
-}
familyDecoder : Decoder (FamilyId -> Family)
familyDecoder =
    Decode.map4 (\id partners married children fallbackId -> Family (Maybe.withDefault fallbackId id) partners married children)
        (maybeField "id" Decode.string)
        (Decode.field "partners" (Decode.list Decode.string))
        (maybeField "married" Decode.int)
        (maybeField "children" (Decode.list Decode.string) |> Decode.map (Maybe.withDefault []))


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
