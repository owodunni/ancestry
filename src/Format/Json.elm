module Format.Json exposing (decode, documentDecoder, encode, toValue, version)

{-| Our own JSON file format for a family tree.

    { "format": "ancestry"
    , "version": 3
    , "name": "The Hartley family"
    , "people": [ { "id": "thomas", "given": "Thomas", ... } ]
    , "families": [ { "id": "f1", "partners": [ "thomas", "ellen" ], "children": [ ... ] } ]
    }

A fact that is not known is left out of the file. A date is a number when it
is only a year, otherwise text such as `"16 May 1845"`. A person with
`"living": true` is alive; anyone else has died, with `"death"` holding the
date and place if they are known, as do `"christening"` and `"burial"`. A
family's `"divorced"` is the date, or `true` when that is not known.

`"about"` holds what is known about the tree as a whole. `"otherRecords"`, in
a person, a family or `"about"`, are lines of an imported GEDCOM file that
have no field of their own.

The file holds the whole `Document`, so that two copies of it can be
reconciled. `"version"`, `"tieBreaker"` and `"deleted"` are written only when
they differ from a fresh import (1, 0, false). A child is written as their
id, or as `{ "id", "order", "version", "tieBreaker" }` once moved. A renamed
tree keeps its name's version and tie-breaker under `"renamed"`.

Version 1 files are read too: they are version 2 files where nothing has
changed yet, except that a family may have no `"id"`. It is then named after
its place in the list: the first is `"f1"`. Versions 1 and 2 have only years
for dates, and a death's is called `"year"`.

-}

import Date exposing (Date)
import Dict exposing (Dict)
import Document exposing (ChildPlace, Document, Partnership, Versioned)
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Set exposing (Set)
import Tree exposing (About, Death(..), Divorce(..), Event, FamilyId, Marriage, Person, PersonId, Sex(..))


{-| The newest version of the format, the one written.
-}
version : Int
version =
    3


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
            , case aboutFields document.about.value ++ stampFields document.about of
                [] ->
                    []

                fields ->
                    [ ( "about", Encode.object fields ) ]
            , [ ( "people", Encode.list (\p -> Encode.object (personFields p.value ++ stampFields p)) (Dict.values document.people) )
              , ( "families", Encode.list (encodeFamily (Document.childrenByFamily document)) (Dict.toList document.families) )
              ]
            ]
        )


stampFields : Versioned a -> List ( String, Encode.Value )
stampFields element =
    optional "version" Encode.int (unlessDefault fresh.version element.version)
        ++ optional "tieBreaker" Encode.int (unlessDefault fresh.tieBreaker element.tieBreaker)
        ++ optional "deleted" Encode.bool (unlessDefault fresh.deleted element.deleted)


fresh : Versioned ()
fresh =
    Document.imported ()


unlessDefault : a -> a -> Maybe a
unlessDefault default value =
    if value == default then
        Nothing

    else
        Just value


aboutFields : About -> List ( String, Encode.Value )
aboutFields about =
    List.concat
        [ optional "description" Encode.string about.description
        , optional "author" Encode.string about.author
        , optional "address" Encode.string about.address
        , optional "phone" Encode.string about.phone
        , optional "email" Encode.string about.email
        , optional "madeWith" Encode.string about.madeWith
        , optional "exportedOn" Encode.string about.exportedOn
        , optional "originalFile" Encode.string about.originalFile
        , optional "otherRecords" Encode.string about.unreadGedcom
        ]


personFields : Person -> List ( String, Encode.Value )
personFields p =
    List.concat
        [ [ ( "id", Encode.string p.id )
          , ( "given", Encode.string p.given )
          , ( "surname", Encode.string p.surname )
          , ( "birthSurname", Encode.string p.birthSurname )
          ]
        , optional "callName" Encode.string p.callName
        , optional "sex" encodeSex p.sex
        , optional "born" encodeDate p.born
        , optional "birthPlace" Encode.string p.birthPlace
        , optional "christening" encodeEvent (unlessDefault Tree.unknownEvent p.christening)
        , case p.death of
            Living ->
                [ ( "living", Encode.bool True ) ]

            Died { death, burial } ->
                ( "death", encodeEvent death )
                    :: optional "burial" encodeEvent (unlessDefault Tree.unknownEvent burial)
        , optional "occupation" Encode.string p.occupation
        , optional "photoUrl" Encode.string p.photoUrl
        , optional "story" Encode.string p.story
        , [ ( "sources", Encode.int p.sources )
          , ( "featured", Encode.bool p.featured )
          ]
        , optional "sourceNotes" Encode.string p.sourceNotes
        , optional "otherRecords" Encode.string p.unreadGedcom
        ]


encodeSex : Sex -> Encode.Value
encodeSex sex =
    Encode.string
        (case sex of
            Female ->
                "female"

            Male ->
                "male"

            OtherSex ->
                "other"
        )


encodeEvent : Event -> Encode.Value
encodeEvent event =
    Encode.object (optional "date" encodeDate event.date ++ optional "place" Encode.string event.place)


encodeDate : Date -> Encode.Value
encodeDate date =
    case Date.year date of
        Just year ->
            if Date.fromYear year == date then
                Encode.int year

            else
                Encode.string (Date.toText date)

        Nothing ->
            Encode.string (Date.toText date)


encodeFamily : Dict FamilyId (List ( PersonId, Versioned ChildPlace )) -> ( FamilyId, Versioned Partnership ) -> Encode.Value
encodeFamily children ( id, family ) =
    Encode.object
        (List.concat
            [ [ ( "id", Encode.string id )
              , ( "partners", Encode.list Encode.string family.value.partners )
              ]
            , marriageFields family.value.marriage
            , optional "otherRecords" Encode.string family.value.unreadGedcom
            , [ ( "children", Encode.list identity (List.indexedMap encodeChild (Dict.get id children |> Maybe.withDefault [])) ) ]
            , stampFields family
            ]
        )


marriageFields : Marriage -> List ( String, Encode.Value )
marriageFields marriage =
    List.concat
        [ optional "married" encodeDate marriage.date
        , optional "marriagePlace" Encode.string marriage.place
        , optional "marriageNote" Encode.string marriage.note
        , case marriage.divorce of
            NotDivorced ->
                []

            Divorced date ->
                [ ( "divorced", Maybe.map encodeDate date |> Maybe.withDefault (Encode.bool True) ) ]
        ]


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
                    Decode.map4 check
                        (Decode.map2 (|>) (Decode.field "name" Decode.string) (fieldOr "renamed" stampDecoder Document.imported))
                        (fieldOr "about" (versioned aboutDecoder) (Document.imported Tree.unknownAbout))
                        (Decode.field "people" (Decode.list (versioned personDecoder)))
                        (Decode.field "families" (indexedList familyDecoder))
            )


check : Versioned String -> Versioned About -> List (Versioned Person) -> List FamilyEntry -> Result String Document
check name about people families =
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
            , about = about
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


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)


aboutDecoder : Decoder About
aboutDecoder =
    Decode.succeed About
        |> andMap (maybeField "description" Decode.string)
        |> andMap (maybeField "author" Decode.string)
        |> andMap (maybeField "address" Decode.string)
        |> andMap (maybeField "phone" Decode.string)
        |> andMap (maybeField "email" Decode.string)
        |> andMap (maybeField "madeWith" Decode.string)
        |> andMap (maybeField "exportedOn" Decode.string)
        |> andMap (maybeField "originalFile" Decode.string)
        |> andMap (maybeField "otherRecords" Decode.string)


personDecoder : Decoder Person
personDecoder =
    Decode.succeed Person
        |> andMap (Decode.field "id" Decode.string)
        |> andMap (Decode.field "given" Decode.string)
        |> andMap (maybeField "callName" Decode.string)
        |> andMap (Decode.field "surname" Decode.string)
        |> andMap (Decode.map2 Maybe.withDefault (Decode.field "surname" Decode.string) (maybeField "birthSurname" Decode.string))
        |> andMap (maybeField "sex" sexDecoder)
        |> andMap (maybeField "born" dateDecoder)
        |> andMap (maybeField "birthPlace" Decode.string)
        |> andMap (fieldOr "christening" eventDecoder Tree.unknownEvent)
        |> andMap deathDecoder
        |> andMap (maybeField "occupation" Decode.string)
        |> andMap (maybeField "photoUrl" Decode.string)
        |> andMap (maybeField "story" Decode.string)
        |> andMap (fieldOr "sources" Decode.int 0)
        |> andMap (maybeField "sourceNotes" Decode.string)
        |> andMap (fieldOr "featured" Decode.bool False)
        |> andMap (maybeField "otherRecords" Decode.string)


sexDecoder : Decoder Sex
sexDecoder =
    Decode.string
        |> Decode.andThen
            (\sex ->
                case sex of
                    "female" ->
                        Decode.succeed Female

                    "male" ->
                        Decode.succeed Male

                    "other" ->
                        Decode.succeed OtherSex

                    _ ->
                        Decode.fail "not a sex we know"
            )


deathDecoder : Decoder Death
deathDecoder =
    fieldOr "living" Decode.bool False
        |> Decode.andThen
            (\living ->
                if living then
                    Decode.succeed Living

                else
                    Decode.map2 (\death burial -> Died { death = death, burial = burial })
                        (fieldOr "death" eventDecoder Tree.unknownEvent)
                        (fieldOr "burial" eventDecoder Tree.unknownEvent)
            )


eventDecoder : Decoder Event
eventDecoder =
    Decode.map2 Event
        (Decode.map2 (\date onlyYear -> Tree.firstKnown [ date, onlyYear ]) (maybeField "date" dateDecoder) (maybeField "year" dateDecoder))
        (maybeField "place" Decode.string)


dateDecoder : Decoder Date
dateDecoder =
    Decode.oneOf
        [ Decode.map Date.fromYear Decode.int
        , Decode.string
            |> Decode.andThen (Date.fromText >> Maybe.map Decode.succeed >> Maybe.withDefault (Decode.fail "an empty date"))
        ]


marriageDecoder : Decoder Marriage
marriageDecoder =
    Decode.map4 Marriage
        (maybeField "married" dateDecoder)
        (maybeField "marriagePlace" Decode.string)
        (maybeField "marriageNote" Decode.string)
        (fieldOr "divorced" divorceDecoder NotDivorced)


divorceDecoder : Decoder Divorce
divorceDecoder =
    Decode.oneOf
        [ Decode.map
            (\divorced ->
                if divorced then
                    Divorced Nothing

                else
                    NotDivorced
            )
            Decode.bool
        , Decode.map (Just >> Divorced) dateDecoder
        ]


{-| A family, given its place in the list to name it after if it has no id.
-}
familyDecoder : Int -> Decoder FamilyEntry
familyDecoder position =
    Decode.map3 (\id partnership children -> FamilyEntry (Maybe.withDefault ("f" ++ String.fromInt (position + 1)) id) partnership children)
        (maybeField "id" Decode.string)
        (versioned
            (Decode.map3 Partnership
                (Decode.field "partners" (Decode.list Decode.string))
                marriageDecoder
                (maybeField "otherRecords" Decode.string)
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
there: a count of sources written as text is an error, not no sources.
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
