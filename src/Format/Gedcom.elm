module Format.Gedcom exposing (parse, parseWithFiles, textOfFile)

{-| Reads a GEDCOM file, version 5.5 to 7, into a `Tree`.

What the tree has a field for is read into it. Everything else is kept as
lines of GEDCOM under `unreadGedcom`, on the person or family it belongs to or
on the tree. Lines that are not valid GEDCOM are skipped.

-}

import Bytes exposing (Bytes)
import Bytes.Decode
import Bytes.Encode
import Date
import Dict exposing (Dict)
import Format.GedcomDate as GedcomDate
import Format.GedcomNode as Node exposing (Line, Node(..), child, children, hasTag, isPointer, text)
import Format.GedcomTags as Tags
import Media
import Set exposing (Set)
import Tree exposing (About, Death(..), Divorce(..), Event, Family, Person, PersonId, Sex(..), Tree)


{-| Parse the text of a GEDCOM file, as `textOfFile` gives it. The tree takes
its name from the file name recorded in the header; rename it afterwards if
you know better.
-}
parse : String -> Result String Tree
parse =
    parseWithFiles (\_ -> Nothing)


{-| Parse a GEDCOM file that comes with other files. `pathOf` tells the path
a file is held under, given how the GEDCOM refers to it, if it is there. It
knows the paths it gives as well.
-}
parseWithFiles : (String -> Maybe Media.Path) -> String -> Result String Tree
parseWithFiles pathOf file =
    let
        lines : List Line
        lines =
            Node.lines file

        isAnsel : Bool
        isAnsel =
            List.any (\line -> line.level == 1 && line.tag == "CHAR" && line.value == "ANSEL") lines

        decoded : List Line
        decoded =
            if isAnsel then
                List.map (\line -> { line | value = ansel line.value }) lines

            else
                lines
    in
    case Node.forest 0 decoded of
        ((Node { tag }) as head) :: rest ->
            if tag == "HEAD" then
                Ok (toTree pathOf (prepared pathOf (writtenAs head) head) (List.map (prepared pathOf (writtenAs head)) rest))

            else
                Err notGedcom

        [] ->
            Err notGedcom


notGedcom : String
notGedcom =
    "This is not a GEDCOM file: it does not start with a header."


toTree : (String -> Maybe Media.Path) -> Node -> List Node -> Tree
toTree pathOf head records =
    let
        ours : Bool
        ours =
            Tags.isOurs head

        familyRecords : List Node
        familyRecords =
            List.filter (hasTag "FAM") records

        families : List Family
        families =
            List.map toFamily familyRecords

        individuals : List Node
        individuals =
            List.filter (hasTag "INDI") records

        mediaRecords : Dict String Node
        mediaRecords =
            records
                |> List.filter (hasTag "OBJE")
                |> List.map (\(Node record) -> ( record.xref, Node record ))
                |> Dict.fromList

        people : List ( Person, Maybe Node )
        people =
            List.map (\indi -> toPerson ours families (photoOf pathOf mediaRecords indi) indi) individuals
    in
    { name = treeName head
    , about = toAbout ours head (withoutPhotoRecords (List.filterMap Tuple.second people) records)
    , people = people |> List.map (\( p, _ ) -> ( p.id, p )) |> Dict.fromList
    , families = families
    }


type Version
    = Version5
    | Version7


writtenAs : Node -> Version
writtenAs head =
    if child "GEDC" head |> Maybe.map (value "VERS") |> Maybe.withDefault "" |> String.startsWith "7" then
        Version7

    else
        Version5


{-| The same however old the file is: values escaped as in GEDCOM 7, and
files that come with this one named by the path they are held under.
-}
prepared : (String -> Maybe Media.Path) -> Version -> Node -> Node
prepared pathOf version (Node node) =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    let
        escaped : String
        escaped =
            if version == Version7 || isPointer node.value then
                node.value

            else if node.tag == "DATE" then
                GedcomDate.withoutEscapes node.value

            else
                Node.escape (String.replace "@@" "@" node.value)
    in
    Node
        { node
            | value =
                if node.tag == "FILE" then
                    pathOf escaped |> Maybe.withDefault escaped

                else
                    escaped
            , children = List.map (prepared pathOf version) node.children
        }


{-| UTF-8 if the file is valid UTF-8. Older files use one byte for each
character, and are given that way for `parse` to make sense of: ANSEL, the
character set of many, is not something a browser can decode.
-}
textOfFile : Bytes -> String
textOfFile bytes =
    let
        bytewise : String
        bytewise =
            latin1 bytes
    in
    case Bytes.Decode.decode (Bytes.Decode.string (Bytes.width bytes)) bytes of
        Just utf8 ->
            if latin1 (Bytes.Encode.encode (Bytes.Encode.string utf8)) == bytewise then
                withoutByteOrderMark utf8

            else
                bytewise

        Nothing ->
            bytewise


withoutByteOrderMark : String -> String
withoutByteOrderMark s =
    if String.startsWith "\u{FEFF}" s then
        String.dropLeft 1 s

    else
        s


latin1 : Bytes -> String
latin1 bytes =
    Bytes.Decode.decode
        (Bytes.Decode.loop ( Bytes.width bytes, [] )
            (\( left, chars ) ->
                if left == 0 then
                    Bytes.Decode.succeed (Bytes.Decode.Done (String.fromList (List.reverse chars)))

                else
                    Bytes.Decode.map (\byte -> Bytes.Decode.Loop ( left - 1, Char.fromCode byte :: chars )) Bytes.Decode.unsignedInt8
            )
        )
        bytes
        |> Maybe.withDefault ""


value : String -> Node -> String
value tag node =
    child tag node |> Maybe.map Node.value |> Maybe.withDefault ""


textOf : String -> Node -> Maybe String
textOf tag =
    child tag >> Maybe.andThen (text >> Tree.trimmedUnlessBlank)


wordsUnder : String -> Node -> List String
wordsUnder tag =
    children tag >> List.filterMap Node.words


paragraphsUnder : String -> Node -> Maybe String
paragraphsUnder tag =
    wordsUnder tag >> String.join "\n\n" >> Tree.trimmedUnlessBlank


toAbout : Bool -> Node -> List Node -> About
toAbout ours writtenHead records =
    let
        head : Node
        head =
            if ours then
                Tags.headAsImported writtenHead

            else
                writtenHead

        ( submitters, otherRecords ) =
            records
                |> List.filter (\record -> not (List.any (\tag -> hasTag tag record) [ "INDI", "FAM", "TRLR" ]))
                |> List.partition (\(Node record) -> record.tag == "SUBM" && record.xref == value "SUBM" head)

        ofSubmitter : (Node -> Maybe a) -> Maybe a
        ofSubmitter read =
            List.head submitters |> Maybe.andThen read

        ofProgram : String -> Maybe String
        ofProgram tag =
            child "SOUR" head |> Maybe.andThen (textOf tag)
    in
    { description = paragraphsUnder "NOTE" head
    , author = ofSubmitter (textOf "NAME")
    , address =
        ofSubmitter (child "ADDR")
            |> Maybe.andThen
                (\address ->
                    Tree.joinKnown "\n" (Tree.trimmedUnlessBlank (text address) :: List.map (\tag -> textOf tag address) addressParts)
                )
    , phone = ofSubmitter (textOf "PHON")
    , email = ofSubmitter (textOf "EMAIL")
    , madeWith =
        if ours then
            textOf Tags.madeWith head

        else
            Tree.joinKnown ", "
                [ Tree.joinKnown " " [ Tree.firstKnown [ ofProgram "NAME", textOf "SOUR" head ], ofProgram "VERS" ]
                , ofProgram "CORP"
                ]
    , exportedOn =
        if ours then
            textOf Tags.exportedOn head

        else
            Tree.joinKnown " "
                [ child "DATE" head |> Maybe.andThen GedcomDate.read |> Maybe.map Date.toText
                , child "DATE" head |> Maybe.andThen (textOf "TIME")
                ]
    , originalFile =
        textOf
            (if ours then
                Tags.originalFile

             else
                "FILE"
            )
            head
    , unreadGedcom =
        (head :: submitters ++ otherRecords)
            |> linesWithoutField 0 [ onlyFirst "HEAD" (headFields ours), onlyFirst "SUBM" submitterFields |> onlyIf (\record -> List.member record submitters) ]
    }


addressParts : List String
addressParts =
    [ "ADR1", "ADR2", "ADR3", "CITY", "STAE", "POST", "CTRY" ]


{-| The person, with the record of their photo if it has one.
-}
toPerson : Bool -> List Family -> Maybe Photo -> Node -> ( Person, Maybe Node )
toPerson ours families photo (Node indi) =
    let
        names : Names
        names =
            namesOf (Node indi)

        name : Name
        name =
            names.first |> Maybe.map toName |> Maybe.withDefault (splitName "")

        blank : Person
        blank =
            Tree.unnamed indi.xref

        born : Event
        born =
            event "BIRT" (Node indi)

        withoutDeath : Person
        withoutDeath =
            { blank
                | given = name.given
                , callName = name.callName
                , surname = names.married |> Maybe.map (toName >> .surname) |> Maybe.withDefault name.surname
                , birthSurname = name.surname
                , sex = toSex (value "SEX" (Node indi))
                , born = born.date
                , birthPlace = born.place
                , christening = event "CHR" (Node indi)
                , photoUrl = Maybe.map .url photo
                , occupation = textOf "OCCU" (Node indi)
                , story = paragraphsUnder "NOTE" (Node indi)
                , sources = textOf Tags.sourceCount (Node indi) |> Maybe.andThen String.toInt |> Maybe.withDefault (countSources indi.children 0)
                , sourceNotes = sourceNotes (Node indi)
                , featured = child Tags.featured (Node indi) /= Nothing
                , unreadGedcom = linesWithoutField 1 (personFields families indi.xref names photo) indi.children
            }

        buriedOrDead : Bool
        buriedOrDead =
            List.any (\tag -> child tag (Node indi) /= Nothing) [ "DEAT", "BURI" ]
    in
    ( { withoutDeath
        | death =
            -- Our own files say of everyone who has died that they have.
            -- ponytail: fixed cutoff, pass in today's year once something else needs the clock
            if not buriedOrDead && (ours || Maybe.withDefault 0 (Tree.birthYear withoutDeath) >= 1910) then
                Living

            else
                Died { death = event "DEAT" (Node indi), burial = event "BURI" (Node indi) }
      }
    , Maybe.andThen .record photo
    )


type alias Photo =
    { url : String
    , link : Node
    , record : Maybe Node
    }


{-| The first picture of the person that can be shown: one that comes with
the file, or is on the web. GEDCOM 5.5 may describe it right there instead of
in a record of its own.
-}
photoOf : (String -> Maybe Media.Path) -> Dict String Node -> Node -> Maybe Photo
photoOf pathOf mediaRecords =
    let
        photoAt : Node -> Maybe Photo
        photoAt link =
            let
                record : Maybe Node
                record =
                    Dict.get (Node.value link) mediaRecords
            in
            Maybe.withDefault link record
                |> pictureIn pathOf
                |> Maybe.map (\url -> { url = url, link = link, record = record })
    in
    children "OBJE" >> List.filterMap photoAt >> List.head


pictureIn : (String -> Maybe Media.Path) -> Node -> Maybe String
pictureIn pathOf media =
    let
        isPicture : Node -> Bool
        isPicture file =
            Tree.firstKnown [ textOf "FORM" file, textOf "FORM" media, Just (text file) ]
                |> Maybe.map (\form -> Media.isImage form || Maybe.map Media.isImage (Media.mimeType form) == Just True)
                |> Maybe.withDefault False

        canBeShown : String -> Bool
        canBeShown url =
            pathOf url /= Nothing || List.any (\start -> String.startsWith start url) [ "https://", "http://", "data:image/" ]
    in
    children "FILE" media
        |> List.filter isPicture
        |> List.map text
        |> List.filter canBeShown
        |> List.head


{-| Whether a description of a file says no more than where it is.
-}
isOnlyAFile : Node -> Bool
isOnlyAFile media =
    nodesWithoutField [ onlyFirst "FILE" [ onlyFirst "FORM" [] ], onlyFirst "FORM" [] ]
        (Node.childrenOf media)
        |> List.isEmpty


{-| Records that say no more than what is read as someone's photo, and that
nothing else points to.
-}
withoutPhotoRecords : List Node -> List Node -> List Node
withoutPhotoRecords photos records =
    let
        photoXrefs : Set String
        photoXrefs =
            photos |> List.map (\(Node photo) -> photo.xref) |> Set.fromList

        pointersBesidesPhotos : List Node -> Set String -> Set String
        pointersBesidesPhotos nodes found =
            case nodes of
                (Node node) :: rest ->
                    pointersBesidesPhotos (node.children ++ rest)
                        (if Set.member node.value photoXrefs then
                            Set.insert node.value found

                         else
                            found
                        )

                [] ->
                    found

        isPhotoLink : Node -> Bool
        isPhotoLink node =
            hasTag "OBJE" node && Set.member (Node.value node) photoXrefs

        withoutPhotoLink : Node -> List Node
        withoutPhotoLink (Node record) =
            if record.tag == "INDI" then
                let
                    ( photoLinks, others ) =
                        List.partition isPhotoLink record.children
                in
                others ++ List.drop 1 photoLinks

            else
                record.children

        pointedToElsewhere : Set String
        pointedToElsewhere =
            pointersBesidesPhotos (List.concatMap withoutPhotoLink records) Set.empty
    in
    List.filter
        (\(Node record) ->
            not (Set.member record.xref photoXrefs)
                || Set.member record.xref pointedToElsewhere
                || not (isOnlyAFile (Node record))
        )
        records


event : String -> Node -> Event
event tag =
    child tag >> eventOf


eventOf : Maybe Node -> Event
eventOf node =
    { date = node |> Maybe.andThen (child "DATE") |> Maybe.andThen GedcomDate.read
    , place = node |> Maybe.andThen (textOf "PLAC")
    }


toSex : String -> Maybe Sex
toSex sex =
    case sex of
        "F" ->
            Just Female

        "M" ->
            Just Male

        "X" ->
            Just OtherSex

        _ ->
            Nothing


type alias Name =
    { given : String
    , callName : Maybe String
    , surname : String
    , suffix : String
    }


type alias Names =
    { first : Maybe Node
    , married : Maybe Node
    }


{-| The first name is the one given at birth. A later one may say what they
were called once married.
-}
namesOf : Node -> Names
namesOf indi =
    case children "NAME" indi of
        first :: others ->
            let
                isMarriedName : Node -> Bool
                isMarriedName other =
                    (value "TYPE" other |> String.toLower |> (==) "married")
                        && ((toName other).given == (toName first).given)
                        && String.isEmpty (toName other).suffix
            in
            { first = Just first, married = List.filter isMarriedName others |> List.head }

        [] ->
            { first = Nothing, married = Nothing }


toName : Node -> Name
toName node =
    let
        name : Name
        name =
            splitName (text node)

        -- A name with a slash in it can only be told in its parts.
        partOr : String -> String -> String
        partOr whole tag =
            case textOf tag node of
                Just part ->
                    if Tags.slashesSpaced part == whole then
                        part

                    else
                        whole

                Nothing ->
                    whole
    in
    { name
        | given = partOr name.given "GIVN"
        , surname = partOr name.surname "SURN"
        , callName = Tree.firstKnown [ textOf Tags.callName node, name.callName ]
    }


{-| "Allan\* Gunnar /Jardén/" is given name "Allan Gunnar", surname
"Jardén". The star marks the name someone went by. A surname may have slashes
of its own, as in "/Berg/Dahl/".
-}
splitName : String -> Name
splitName name =
    let
        ( given, afterGiven ) =
            case String.split "/" name of
                first :: rest ->
                    ( first, rest )

                [] ->
                    ( name, [] )

        ( surname, suffix ) =
            case List.reverse afterGiven of
                last :: ((_ :: _) as reversedSurname) ->
                    ( String.join "/" (List.reverse reversedSurname), last )

                unclosed ->
                    ( String.concat unclosed, "" )

        clean : String -> String
        clean =
            String.replace "*" "" >> String.trim
    in
    { given = clean given
    , callName =
        String.words given
            |> List.filter (String.endsWith "*")
            |> List.head
            |> Maybe.andThen (clean >> Tree.trimmedUnlessBlank)
    , surname = clean surname
    , suffix = clean suffix
    }


{-| Sources written out where they are cited, one to a line, with the event
they are for: "Birth: Parish register". A source that points to a record of
its own is left among the other records.
-}
sourceNotes : Node -> Maybe String
sourceNotes indi =
    let
        citedFor : ( String, String ) -> List String
        citedFor ( tag, label ) =
            child tag indi |> Maybe.map sourcesInWords |> Maybe.withDefault [] |> List.map (\source -> label ++ ": " ++ source)
    in
    (sourcesInWords indi
        ++ List.concatMap citedFor Tags.citedFor
    )
        |> String.join "\n"
        |> Tree.trimmedUnlessBlank


sourcesInWords : Node -> List String
sourcesInWords =
    children "SOUR" >> List.filterMap sourceInWords


{-| A source with nothing more to it than words. GEDCOM 7 writes them as the
page of a source that has no record.
-}
sourceInWords : Node -> Maybe String
sourceInWords (Node source) =
    let
        ( continued, more ) =
            List.partition (\part -> hasTag "CONT" part || hasTag "CONC" part) source.children
    in
    (case ( source.value, more ) of
        ( "@VOID@", [ (Node page) as onlyPage ] ) ->
            if page.tag == "PAGE" && List.all (hasTag "CONT") page.children then
                Node.words onlyPage

            else
                Nothing

        ( _, [] ) ->
            Node.words (Node { source | children = continued })

        _ ->
            Nothing
    )
        |> Maybe.map (String.replace "\n" " ")


countSources : List Node -> Int -> Int
countSources nodes count =
    case nodes of
        (Node node) :: rest ->
            countSources (node.children ++ rest)
                (if node.tag == "SOUR" then
                    count + 1

                 else
                    count
                )

        [] ->
            count


toFamily : Node -> Family
toFamily ((Node fam) as node) =
    let
        married : Event
        married =
            event "MARR" node
    in
    { id = fam.xref
    , partners = List.filterMap (\tag -> textOf tag node) [ "HUSB", "WIFE" ]
    , marriage =
        { date = married.date
        , place = married.place
        , note = child "MARR" node |> Maybe.andThen (textOf "TYPE")
        , divorce =
            if child "DIV" node == Nothing then
                NotDivorced

            else
                Divorced (event "DIV" node).date
        }
    , children = List.map Node.value (children "CHIL" node)
    , unreadGedcom = linesWithoutField 1 familyFields fam.children
    }



-- WHAT HAS NO FIELD


type Field
    = Field
        { tag : String
        , occurrences : OccurrencesRead
        , understood : Node -> Bool
        , nested : List Field
        }


type OccurrencesRead
    = OnlyFirst
    | Every


onlyFirst : String -> List Field -> Field
onlyFirst tag nested =
    Field { tag = tag, occurrences = OnlyFirst, understood = always True, nested = nested }


every : String -> List Field -> Field
every tag nested =
    Field { tag = tag, occurrences = Every, understood = always True, nested = nested }


onlyIf : (Node -> Bool) -> Field -> Field
onlyIf condition (Field field) =
    Field { field | understood = \node -> field.understood node && condition node }


continuations : List Field
continuations =
    [ every "CONT" [], every "CONC" [] ]


dateField : List Field
dateField =
    [ onlyFirst "DATE" (firstText "PHRASE" :: continuations) |> onlyIf GedcomDate.isReadFromPhrase
    , firstText "DATE"
    ]


firstText : String -> Field
firstText tag =
    onlyFirst tag continuations


everyText : String -> Field
everyText tag =
    every tag continuations |> onlyIf (Node.value >> isPointer >> not)


everySourceInWords : Field
everySourceInWords =
    every "SOUR" (every "PAGE" continuations :: continuations) |> onlyIf (sourceInWords >> (/=) Nothing)


headFields : Bool -> List Field
headFields ours =
    howTheFileWasWritten
        ++ [ onlyFirst "SUBM" [], everyText "NOTE" ]
        ++ (if ours then
                List.map firstText [ Tags.madeWith, Tags.exportedOn, Tags.originalFile ]

            else
                [ firstText "FILE"
                , onlyFirst "DATE" [ firstText "TIME" ]
                , onlyFirst "SOUR" [ firstText "VERS", firstText "CORP", firstText Tags.treeName ] |> onlyIf (child "NAME" >> (==) Nothing)
                ]
           )


howTheFileWasWritten : List Field
howTheFileWasWritten =
    [ onlyFirst "GEDC" [ onlyFirst "VERS" [], onlyFirst "FORM" [] ]
    , onlyFirst "CHAR" [ onlyFirst "VERS" [] ]
    ]


submitterFields : List Field
submitterFields =
    [ firstText "NAME"
    , onlyFirst "ADDR" (continuations ++ List.map firstText addressParts)
    , firstText "PHON"
    , firstText "EMAIL"
    ]


personFields : List Family -> PersonId -> Names -> Maybe Photo -> List Field
personFields families id names photo =
    let
        familyLists : (Family -> List PersonId) -> Node -> Bool
        familyLists members family =
            List.any (\listed -> listed.id == Node.value family && List.member id (members listed)) families

        hasNoSuffix : Node -> Bool
        hasNoSuffix =
            Node.value >> splitName >> .suffix >> String.isEmpty

        nameParts : List Field
        nameParts =
            [ onlyFirst "GIVN" [] |> onlyIf (isPartOf .given)
            , onlyFirst "SURN" [] |> onlyIf (isPartOf .surname)
            , firstText Tags.callName
            ]

        isPartOf : (Name -> String) -> Node -> Bool
        isPartOf part node =
            List.any (toName >> part >> (==) (text node)) (List.filterMap identity [ names.first, names.married ])

        starsOneNameAtMost : Node -> Bool
        starsOneNameAtMost node =
            List.length (String.indexes "*" (Node.value node)) <= 1
    in
    [ onlyFirst "NAME" (List.filter (\_ -> names.married /= Nothing) [ onlyFirst "TYPE" [] |> onlyIf (Node.value >> (==) "BIRTH") ] ++ nameParts)
        |> onlyIf hasNoSuffix
        |> onlyIf starsOneNameAtMost
    , every "NAME" (onlyFirst "TYPE" [] :: nameParts) |> onlyIf (Just >> (==) names.married)
    , onlyFirst "SEX" [] |> onlyIf (\sex -> toSex (Node.value sex) /= Nothing || Node.value sex == "U")
    , eventField "BIRT"
    , eventField "CHR" |> onlyIf saysAnything
    , eventField "DEAT"
    , eventField "BURI" |> onlyIf saysAnything
    , onlyFirst "OCCU" (everySourceInWords :: continuations)
    , everyText "NOTE"
    , everySourceInWords
    , every "OBJE" [] |> onlyIf (\link -> Maybe.map .link photo == Just link && isPointer (Node.value link))
    , every "OBJE" [ every "FILE" [ every "FORM" [] ], every "FORM" [] ] |> onlyIf (\link -> Maybe.map .link photo == Just link && isOnlyAFile link)
    , onlyFirst Tags.featured []
    , onlyFirst Tags.sourceCount []
    , every "FAMC" [] |> onlyIf (familyLists .children)
    , every "FAMS" [] |> onlyIf (familyLists .partners)
    ]


familyFields : List Field
familyFields =
    [ firstText "HUSB"
    , firstText "WIFE"
    , every "CHIL" []
    , onlyFirst "MARR" (firstText "PLAC" :: firstText "TYPE" :: dateField)
        |> onlyIf (\marriage -> hasDateOrPlace marriage || textOf "TYPE" marriage /= Nothing)
        |> onlyIf hasNoWords
    , onlyFirst "DIV" dateField |> onlyIf hasNoWords
    ]


eventField : String -> Field
eventField tag =
    onlyFirst tag (firstText "PLAC" :: everySourceInWords :: dateField)
        |> onlyIf hasNoWords


hasNoWords : Node -> Bool
hasNoWords node =
    List.member (Node.value node) [ "", yesItHappened ]


yesItHappened : String
yesItHappened =
    "Y"


saysAnything : Node -> Bool
saysAnything node =
    hasDateOrPlace node || not (List.isEmpty (sourcesInWords node))


hasDateOrPlace : Node -> Bool
hasDateOrPlace node =
    eventOf (Just node) /= Tree.unknownEvent


linesWithoutField : Int -> List Field -> List Node -> Maybe String
linesWithoutField level fields nodes =
    nodesWithoutField fields nodes
        |> List.concatMap (Node.toLines level)
        |> String.join "\n"
        |> Tree.trimmedUnlessBlank


nodesWithoutField : List Field -> List Node -> List Node
nodesWithoutField fields nodes =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    let
        keepUnlessRead : Node -> ( List Node, Set String ) -> ( List Node, Set String )
        keepUnlessRead (Node node) ( kept, seen ) =
            let
                isRead : Field -> Bool
                isRead (Field field) =
                    (field.tag == node.tag)
                        && field.understood (Node node)
                        && (field.occurrences == Every || not (Set.member node.tag seen))

                keptOfNode : List Node
                keptOfNode =
                    case List.filter isRead fields of
                        (Field field) :: _ ->
                            nodesWithoutField field.nested node.children |> withParentIfAny (withoutReadWords (Node node))

                        [] ->
                            [ Node node ]
            in
            ( keptOfNode ++ kept, Set.insert node.tag seen )
    in
    List.foldl keepUnlessRead ( [], Set.empty ) nodes
        |> Tuple.first
        |> List.reverse


withParentIfAny : Node -> List Node -> List Node
withParentIfAny (Node parent) nested =
    if List.isEmpty nested then
        []

    else
        [ Node { parent | children = nested } ]


{-| The words of a note or a date are in the tree already. Kept here too,
they would come back once changed there.
-}
withoutReadWords : Node -> Node
withoutReadWords node =
    if hasTag "NOTE" node || hasTag "DATE" node then
        Node.mapValue (\_ -> "") node

    else
        node


{-| "C:\\Users\\Allan\\trad.ged" becomes "trad", unless the tree has a name.
-}
treeName : Node -> String
treeName head =
    let
        fileName : Maybe String
        fileName =
            value "FILE" head
                |> String.replace "\\" "/"
                |> String.split "/"
                |> List.reverse
                |> List.head
                |> Maybe.andThen (String.split "." >> List.head)
                |> Maybe.andThen Tree.trimmedUnlessBlank
    in
    Tree.firstKnown [ child "SOUR" head |> Maybe.andThen (textOf Tags.treeName), fileName ]
        |> Maybe.withDefault "Family tree"


{-| ANSEL puts a combining accent byte before the letter it sits on.
-}
ansel : String -> String
ansel s =
    composeAccents [] (String.toList s)
        |> List.reverse
        |> String.fromList


composeAccents : List Char -> List Char -> List Char
composeAccents acc chars =
    case chars of
        mark :: letter :: rest ->
            case Dict.get (String.fromList [ mark, letter ]) composed of
                Just c ->
                    composeAccents (c :: acc) rest

                Nothing ->
                    composeAccents (mark :: acc) (letter :: rest)

        _ ->
            List.reverse chars ++ acc


{-| ponytail: only the accents Swedish needs, extend from the ANSEL table
(Z39.47) when a file with others turns up.
-}
composed : Dict String Char
composed =
    let
        accent : Char -> String -> String -> List ( String, Char )
        accent mark letters results =
            List.map2 (\l r -> ( String.fromList [ mark, l ], r ))
                (String.toList letters)
                (String.toList results)
    in
    Dict.fromList
        (accent 'á' "aeiouAEIOU" "àèìòùÀÈÌÒÙ"
            ++ accent 'â' "aeiouyAEIOUY" "áéíóúýÁÉÍÓÚÝ"
            ++ accent 'è' "aeiouyAEIOU" "äëïöüÿÄËÏÖÜ"
            ++ accent 'ê' "aA" "åÅ"
        )
