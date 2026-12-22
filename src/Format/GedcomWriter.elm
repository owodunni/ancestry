module Format.GedcomWriter exposing (encode)

{-| Writes a tree as a GEDCOM 7 file. `Format.GedcomTags` has what we write
that GEDCOM has no tag for.

Lines that were read without a field for them (`unreadGedcom`) are written
back where they came from, inside the birth or name or other part of the
person they belong to. Those from an older file are first put the way GEDCOM
7 has them.

-}

import Dict exposing (Dict)
import Format.GedcomDate as GedcomDate
import Format.GedcomNode as Node exposing (Node(..), isPointer, node)
import Format.GedcomTags as Tags
import Media
import Set exposing (Set)
import Time
import Tree exposing (Death(..), Divorce(..), Event, Family, FamilyId, Person, PersonId, Sex(..), Tree)
import Url


encode : Time.Posix -> Tree -> String
encode now tree =
    let
        unreadRecords : List Node
        unreadRecords =
            Node.fromUnread 0 tree.about.unreadGedcom

        ( heads, otherRecords ) =
            List.partition (Node.hasTag "HEAD") unreadRecords

        ( submitters, records ) =
            List.partition isHeadsSubmitter otherRecords

        people : List ( Person, List Node )
        people =
            Dict.values tree.people |> List.map (\p -> ( p, Node.fromUnread 1 p.unreadGedcom ))

        families : List ( Family, List Node )
        families =
            tree.families |> List.map (\family -> ( family, Node.fromUnread 1 family.unreadGedcom ))

        context : Context
        context =
            contextOf tree submitters records (List.concatMap Tuple.second people ++ List.concatMap Tuple.second families ++ records)

        submitter : Maybe Node
        submitter =
            submitterRecord context tree submitters
    in
    List.concat
        [ [ header now tree submitter (List.concatMap (Node.childrenOf >> List.map (modernInHeader context)) heads) ]
        , List.map (personRecord context tree) people
        , List.map (familyRecord context) families
        , List.filterMap identity [ submitter ]
        , List.map (modernRecord context) records
        , context.newMedia
        , [ node "TRLR" "" [] ]
        ]
        |> List.concatMap (Node.toLines 0)
        |> List.map (\line -> line ++ "\n")
        |> String.concat


{-| What was read of the submitter includes their name.
-}
isHeadsSubmitter : Node -> Bool
isHeadsSubmitter record =
    Node.hasTag "SUBM" record && Node.child "NAME" record == Nothing


withXref : String -> Node -> Node
withXref xref (Node record) =
    Node { record | xref = xref }



-- POINTERS


type alias Context =
    { people : Dict PersonId Xref
    , families : Dict FamilyId Xref
    , records : Dict String Xref

    -- By the file they are for, as it is written in the record.
    , media : Dict String Xref

    -- Described where they were used, as GEDCOM 5.5 allows, by their lines.
    , inlineMedia : Dict String Xref
    , newMedia : List Node
    }


type alias Xref =
    String


submitterId : String
submitterId =
    "@SUBMITTER@"


contextOf : Tree -> List Node -> List Node -> List Node -> Context
contextOf tree submitters records unread =
    let
        inline : Dict String Node
        inline =
            inlineMediaIn unread Dict.empty

        filesWithRecord : Dict String String
        filesWithRecord =
            (records |> List.filter (Node.hasTag "OBJE") |> List.map (\(Node record) -> ( record.xref, mediaRecord (Node record) )))
                ++ Dict.toList inline
                |> List.concatMap (\( id, record ) -> List.map (\file -> ( Node.value file, id )) (Node.children "FILE" record))
                |> Dict.fromList

        newPhotos : List String
        newPhotos =
            Dict.values tree.people
                |> List.filterMap (.photoUrl >> Maybe.map fileReference)
                |> List.filter (\file -> not (Dict.member file filesWithRecord))
                |> Set.fromList
                |> Set.toList

        xrefs : Dict ( String, String ) Xref
        xrefs =
            assignXrefs
                (List.concat
                    [ List.map (Tuple.pair "I") (Dict.keys tree.people)
                    , List.map (.id >> Tuple.pair "F") tree.families
                    , List.map (\(Node record) -> ( "R", record.xref )) (submitters ++ records) |> List.filter (Tuple.second >> String.isEmpty >> not)
                    , [ ( "R", submitterId ) ]
                    ]
                    |> List.map (\( kind, id ) -> ( ( kind, id ), xrefName id ))
                    |> List.append (List.indexedMap (\index id -> ( ( "M", id ), "O" ++ String.fromInt (index + 1) )) (Dict.keys inline ++ newPhotos))
                )

        ofKind : String -> Dict String Xref
        ofKind kind =
            Dict.toList xrefs
                |> List.filterMap
                    (\( ( itsKind, id ), xref ) ->
                        if itsKind == kind then
                            Just ( id, xref )

                        else
                            Nothing
                    )
                |> Dict.fromList

        xrefOf : String -> String -> Maybe Xref
        xrefOf kind id =
            Dict.get ( kind, id ) xrefs

        xrefOfMedia : String -> Maybe Xref
        xrefOfMedia id =
            Tree.firstKnown [ xrefOf "R" id, xrefOf "M" id ]

        context : Context
        context =
            { people = ofKind "I"
            , families = ofKind "F"
            , records = ofKind "R"
            , media =
                Dict.toList filesWithRecord
                    ++ List.map (\file -> ( file, file )) newPhotos
                    |> List.filterMap (\( file, id ) -> xrefOfMedia id |> Maybe.map (Tuple.pair file))
                    |> Dict.fromList
            , inlineMedia = ofKind "M"
            , newMedia = []
            }

        newRecord : ( String, Node ) -> Maybe Node
        newRecord ( id, record ) =
            xrefOf "M" id |> Maybe.map (\xref -> withXref xref record)
    in
    { context
        | newMedia =
            (Dict.toList (Dict.map (\_ record -> modernRecord context record) inline)
                ++ List.map (\file -> ( file, photoRecord file )) newPhotos
            )
                |> List.filterMap newRecord
    }


{-| Ids that GEDCOM 7 allows are kept, so that the ones an imported file came
with stay the same however often it is saved. Others get one made from them.
-}
assignXrefs : List ( ( String, String ), String ) -> Dict ( String, String ) Xref
assignXrefs idsAndNames =
    let
        ( valid, invalid ) =
            List.partition (\( ( _, id ), name ) -> id == "@" ++ name ++ "@") idsAndNames

        assign : ( ( String, String ), String ) -> ( Dict ( String, String ) Xref, Set String ) -> ( Dict ( String, String ) Xref, Set String )
        assign ( key, wantedName ) ( assigned, taken ) =
            let
                name : String
                name =
                    firstFree taken wantedName
            in
            ( Dict.insert key ("@" ++ name ++ "@") assigned, Set.insert name taken )
    in
    List.foldl assign ( Dict.empty, Set.singleton "VOID" ) (valid ++ invalid)
        |> Tuple.first


firstFree : Set String -> String -> String
firstFree taken name =
    if Set.member name taken then
        firstFree taken (withNextNumber name)

    else
        name


{-| "O9" becomes "O10", and "THOMAS" becomes "THOMAS1".
-}
withNextNumber : String -> String
withNextNumber name =
    let
        digits : Int
        digits =
            String.foldr
                (\char ( count, isEnd ) ->
                    if isEnd && Char.isDigit char && count < 9 then
                        ( count + 1, True )

                    else
                        ( count, False )
                )
                ( 0, True )
                name
                |> Tuple.first
    in
    String.dropRight digits name
        ++ String.fromInt (1 + (String.right digits name |> String.toInt |> Maybe.withDefault 0))


xrefName : String -> String
xrefName id =
    let
        allowed : Char -> Char
        allowed char =
            if Char.isUpper char || Char.isDigit char then
                char

            else
                '_'

        name : String
        name =
            String.replace "@" "" id |> String.toUpper |> String.map allowed
    in
    if String.isEmpty name then
        "X"

    else
        name


void : Xref
void =
    "@VOID@"


pointTo : Context -> String -> String -> Xref
pointTo context tag id =
    Tree.firstKnown
        [ Dict.get id context.records
        , Dict.get id context.people
        , Dict.get id context.families
        , if tag == "SUBM" then
            Dict.get submitterId context.records

          else
            Nothing
        ]
        |> Maybe.withDefault void



-- LINES OF OLDER FILES


{-| A line under a record, the way GEDCOM 7 has it.
-}
modern : Context -> Node -> Node
modern context original =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    let
        (Node whole) =
            joined original

        children : List Node
        children =
            List.map (modern context) whole.children
    in
    if isPointer whole.value then
        Node
            { whole
                | value = pointTo context whole.tag whole.value
                , tag =
                    if whole.tag == "NOTE" then
                        "SNOTE"

                    else
                        whole.tag
                , children = children
            }

    else
        let
            usual : Node
            usual =
                Node { whole | children = children }
        in
        case whole.tag of
            "SOUR" ->
                node "SOUR" void (textNode "PAGE" (Node.words (Node whole)) ++ children)

            "DATE" ->
                GedcomDate.fromOldValue whole.value children

            -- "adopted" in older files, "ADOPTED" now.
            "PEDI" ->
                Node { whole | value = String.toUpper whole.value, children = children }

            "FILE" ->
                Node { whole | value = fileReference (Node.text (Node whole)), children = children }

            "OBJE" ->
                Dict.get (linesOf original) context.inlineMedia
                    |> Maybe.map (\xref -> node "OBJE" xref [])
                    |> Maybe.withDefault usual

            _ ->
                if List.member whole.tag eventTags && not (List.member whole.value [ "", "Y" ]) then
                    node whole.tag "" (node "NOTE" whole.value [] :: children)

                else
                    usual


{-| The source named in a header is the program that wrote the file.
-}
modernInHeader : Context -> Node -> Node
modernInHeader context (Node line) =
    if line.tag == "SOUR" then
        Node { line | children = List.map (modern context) line.children }

    else
        modern context (Node line)


eventTags : List String
eventTags =
    [ "BIRT", "CHR", "DEAT", "BURI", "MARR", "DIV" ]


{-| Long text is broken over several lines in older files.
-}
joined : Node -> Node
joined (Node original) =
    let
        isContinued : Node -> Bool
        isContinued child =
            Node.hasTag "CONT" child || Node.hasTag "CONC" child
    in
    Node
        { original
            | value =
                if isPointer original.value then
                    original.value

                else
                    Node.escape (Node.text (Node original))
            , children = List.filter (not << isContinued) original.children
        }


modernRecord : Context -> Node -> Node
modernRecord context (Node record) =
    let
        (Node whole) =
            if record.tag == "OBJE" then
                mediaRecord (Node record)

            else
                joined (Node record)
    in
    Node
        { whole
            | xref = Dict.get record.xref context.records |> Maybe.withDefault record.xref
            , tag =
                if whole.tag == "NOTE" then
                    "SNOTE"

                else
                    whole.tag
            , children = List.map (modern context) whole.children
        }



-- FILES


{-| Older files say the format and title of a file beside it, not under it.
-}
mediaRecord : Node -> Node
mediaRecord (Node media) =
    let
        ( ofFile, ofRecord ) =
            List.partition (\child -> Node.hasTag "FORM" child || Node.hasTag "TITL" child) media.children

        withFormat : Node -> Node
        withFormat child =
            if Node.hasTag "FILE" child then
                fileWithFormat (List.map joined ofFile) child

            else
                child
    in
    Node { media | children = List.map withFormat ofRecord }


fileWithFormat : List Node -> Node -> Node
fileWithFormat besideIt (Node file) =
    let
        ( formats, others ) =
            List.partition (Node.hasTag "FORM") (file.children ++ besideIt)

        format : String
        format =
            List.head formats |> Maybe.map Node.value |> Maybe.withDefault ""

        mimeType : String
        mimeType =
            if String.contains "/" format then
                format

            else
                Tree.firstKnown [ Media.mimeType format, Media.mimeType file.value ]
                    |> Maybe.withDefault "application/octet-stream"

        belowFormat : List Node
        belowFormat =
            List.head formats |> Maybe.map Node.childrenOf |> Maybe.withDefault []
    in
    Node { file | value = fileReference file.value, children = node "FORM" mimeType belowFormat :: others }


photoRecord : String -> Node
photoRecord file =
    node "OBJE" "" [ node "FILE" file [ node "FORM" (Media.mimeType file |> Maybe.withDefault "image/jpeg") [] ] ]


{-| A file as a URL, which is how GEDCOM 7 refers to one.
-}
fileReference : String -> String
fileReference path =
    if List.any (\scheme -> String.startsWith scheme path) [ "http://", "https://", "ftp://", "file:", "data:" ] then
        path

    else
        let
            slashed : String
            slashed =
                String.replace "\\" "/" path

            escaped : String
            escaped =
                slashed
                    |> String.split "/"
                    |> List.map (\part -> Url.percentDecode part |> Maybe.withDefault part |> Url.percentEncode)
                    |> String.join "/"
        in
        if String.startsWith "//" slashed then
            "file:" ++ escaped

        else if String.startsWith "/" slashed then
            "file://" ++ escaped

        else if String.slice 1 3 slashed == ":/" then
            "file:///" ++ String.left 2 slashed ++ String.dropLeft (String.length (Url.percentEncode (String.left 2 slashed))) escaped

        else
            escaped


{-| Every description of a file that is not in a record of its own, by its
lines, as a record.
-}
inlineMediaIn : List Node -> Dict String Node -> Dict String Node
inlineMediaIn nodes found =
    case nodes of
        (Node first) :: rest ->
            if first.tag == "OBJE" && String.isEmpty first.xref && not (isPointer first.value) then
                inlineMediaIn rest (Dict.insert (linesOf (Node first)) (mediaRecord (Node first)) found)

            else
                inlineMediaIn (first.children ++ rest) found

        [] ->
            found


linesOf : Node -> String
linesOf =
    Node.toLines 0 >> String.join "\n"



-- RECORDS


header : Time.Posix -> Tree -> Maybe Node -> List Node -> Node
header now tree submitter unread =
    let
        ( staying, leftFromImport ) =
            List.partition meansTheSameInGedcom7 unread

        aboutImport : List Node
        aboutImport =
            List.concat
                [ textNode Tags.madeWith tree.about.madeWith
                , textNode Tags.exportedOn tree.about.exportedOn
                , textNode Tags.originalFile tree.about.originalFile
                , leftFromImport
                ]
    in
    node "HEAD"
        ""
        (List.concat
            [ [ node "GEDC" "" [ node "VERS" "7.0" [] ]
              , node "SOUR" Tags.program [ node "NAME" "Ancestry" [], node Tags.treeName (Node.escape tree.name) [] ]
              , node "DATE" (dayOf now) [ node "TIME" (timeOf now) [] ]
              ]
            , submitter |> Maybe.map (\(Node { xref }) -> [ node "SUBM" xref [] ]) |> Maybe.withDefault []
            , textNode "NOTE" tree.about.description
            , staying
            , if List.isEmpty aboutImport then
                []

              else
                [ node Tags.imported "" aboutImport ]
            ]
        )


meansTheSameInGedcom7 : Node -> Bool
meansTheSameInGedcom7 (Node { tag, value }) =
    case tag of
        "LANG" ->
            -- "English" in older files, "en" now.
            String.length value <= 3 || String.contains "-" value

        _ ->
            List.member tag [ "COPR", "PLAC", "SCHMA" ]


dayOf : Time.Posix -> String
dayOf now =
    let
        month : String
        month =
            case Time.toMonth Time.utc now of
                Time.Jan ->
                    "JAN"

                Time.Feb ->
                    "FEB"

                Time.Mar ->
                    "MAR"

                Time.Apr ->
                    "APR"

                Time.May ->
                    "MAY"

                Time.Jun ->
                    "JUN"

                Time.Jul ->
                    "JUL"

                Time.Aug ->
                    "AUG"

                Time.Sep ->
                    "SEP"

                Time.Oct ->
                    "OCT"

                Time.Nov ->
                    "NOV"

                Time.Dec ->
                    "DEC"
    in
    String.join " " [ String.fromInt (Time.toDay Time.utc now), month, String.fromInt (Time.toYear Time.utc now) ]


timeOf : Time.Posix -> String
timeOf now =
    (List.map (\part -> part Time.utc now |> String.fromInt |> String.padLeft 2 '0') [ Time.toHour, Time.toMinute, Time.toSecond ]
        |> String.join ":"
    )
        ++ "Z"


submitterRecord : Context -> Tree -> List Node -> Maybe Node
submitterRecord context { about } submitters =
    let
        known : List Node
        known =
            List.concat
                [ textNode "ADDR" about.address
                , textNode "PHON" about.phone
                , textNode "EMAIL" about.email
                ]
    in
    if about.author == Nothing && List.isEmpty known && List.isEmpty submitters then
        Nothing

    else
        let
            readFrom : Maybe String
            readFrom =
                List.head submitters |> Maybe.map (\(Node { xref }) -> xref)
        in
        node "SUBM"
            ""
            (withUnread
                (node "NAME" (Maybe.withDefault "" about.author |> Node.escape) [] :: known)
                (List.concatMap Node.childrenOf submitters |> List.map (modern context))
            )
            |> withXref (Dict.get (Maybe.withDefault submitterId readFrom) context.records |> Maybe.withDefault submitterId)
            |> Just


personRecord : Context -> Tree -> ( Person, List Node ) -> Node
personRecord context tree ( p, unread ) =
    let
        ( eventSources, otherSources ) =
            sourcesOf p

        eventFor : String -> Event -> Node
        eventFor tag itsEvent =
            eventNode tag itsEvent (Dict.get tag eventSources |> Maybe.withDefault [])

        familiesAs : (Family -> List PersonId) -> List FamilyId
        familiesAs members =
            tree.families |> List.filter (members >> List.member p.id) |> List.map .id

        links : String -> List FamilyId -> List Node
        links tag =
            List.map (\id -> node tag (pointTo context tag id) [])

        ours : List Node
        ours =
            List.concat
                [ nameNodes p
                , p.sex |> Maybe.map (\sex -> [ node "SEX" (sexValue sex) [] ]) |> Maybe.withDefault []
                , [ eventFor "BIRT" { date = p.born, place = p.birthPlace }, eventFor "CHR" p.christening ]
                , case p.death of
                    Living ->
                        []

                    Died { death, burial } ->
                        [ eventFor "DEAT" death |> orItHappened, eventFor "BURI" burial ]
                , textNode "OCCU" p.occupation |> List.map (withChildren (Dict.get "OCCU" eventSources |> Maybe.withDefault []))
                , links "FAMC" (familiesAs .children)
                , links "FAMS" (familiesAs .partners)
                , textNode "NOTE" p.story
                , otherSources
                , p.photoUrl
                    |> Maybe.andThen (\url -> Dict.get (fileReference url) context.media)
                    |> Maybe.map (\xref -> [ node "OBJE" xref [] ])
                    |> Maybe.withDefault []
                , if p.featured then
                    [ node Tags.featured "Y" [] ]

                  else
                    []
                ]

        stillHolds : Node -> Bool
        stillHolds (Node line) =
            case line.tag of
                "FAMC" ->
                    List.member line.value (List.map Node.value (links "FAMC" (familiesAs .children)))

                "FAMS" ->
                    List.member line.value (List.map Node.value (links "FAMS" (familiesAs .partners)))

                _ ->
                    p.death /= Living || not (List.member line.tag [ "DEAT", "BURI" ])

        written : List Node
        written =
            List.map (modern context) unread
                |> List.filter stillHolds
                |> withUnread ours
                |> List.filter (not << isEmptyEvent)
    in
    node "INDI"
        ""
        (written
            ++ (if countSources written 0 == p.sources then
                    []

                else
                    [ node Tags.sourceCount (String.fromInt p.sources) [] ]
               )
        )
        |> withXref (Dict.get p.id context.people |> Maybe.withDefault void)


isEmptyEvent : Node -> Bool
isEmptyEvent (Node line) =
    List.member line.tag eventTags && String.isEmpty line.value && List.isEmpty line.children


countSources : List Node -> Int -> Int
countSources nodes count =
    case nodes of
        (Node first) :: rest ->
            countSources (first.children ++ rest)
                (if first.tag == "SOUR" then
                    count + 1

                 else
                    count
                )

        [] ->
            count


nameNodes : Person -> List Node
nameNodes p =
    let
        nameNode : String -> List Node -> List Node
        nameNode surname type_ =
            let
                partWithSlash : String -> String -> List Node
                partWithSlash tag part =
                    if String.contains "/" part then
                        [ node tag (Node.escape part) [] ]

                    else
                        []

                name : String
                name =
                    [ Tags.slashesSpaced p.given
                    , if String.isEmpty surname then
                        ""

                      else
                        "/" ++ Tags.slashesSpaced surname ++ "/"
                    ]
                        |> List.filter (not << String.isEmpty)
                        |> String.join " "
            in
            [ node "NAME" (Node.escape name) (type_ ++ partWithSlash "GIVN" p.given ++ partWithSlash "SURN" surname) ]
    in
    if p.surname /= p.birthSurname then
        List.map (withChildren (textNode Tags.callName p.callName)) (nameNode p.birthSurname [ node "TYPE" "BIRTH" [] ])
            ++ nameNode p.surname [ node "TYPE" "MARRIED" [] ]

    else if String.isEmpty (p.given ++ p.surname) && p.callName == Nothing then
        []

    else
        List.map (withChildren (textNode Tags.callName p.callName)) (nameNode p.surname [])


sexValue : Sex -> String
sexValue sex =
    case sex of
        Female ->
            "F"

        Male ->
            "M"

        OtherSex ->
            "X"


{-| The source notes, one source to a line, with those for an event by the
tag of the event.
-}
sourcesOf : Person -> ( Dict String (List Node), List Node )
sourcesOf p =
    let
        isWritten : String -> Bool
        isWritten tag =
            case tag of
                "OCCU" ->
                    p.occupation /= Nothing

                "BIRT" ->
                    True

                "CHR" ->
                    True

                _ ->
                    p.death /= Living

        eventOf : String -> Maybe ( String, String )
        eventOf line =
            Tags.citedFor
                |> List.filter (\( tag, label ) -> isWritten tag && String.startsWith (label ++ ": ") line)
                |> List.head
                |> Maybe.map (\( tag, label ) -> ( tag, String.dropLeft (String.length label + 2) line ))

        source : String -> Node
        source line =
            node "SOUR" void [ node "PAGE" (Node.escape line) [] ]

        sort : String -> ( Dict String (List Node), List Node ) -> ( Dict String (List Node), List Node )
        sort line ( ofEvents, others ) =
            case eventOf line of
                Just ( tag, words ) ->
                    ( Dict.update tag (Maybe.withDefault [] >> (::) (source words) >> Just) ofEvents, others )

                Nothing ->
                    ( ofEvents, source line :: others )
    in
    p.sourceNotes
        |> Maybe.withDefault ""
        |> String.lines
        |> List.filterMap Tree.trimmedUnlessBlank
        |> List.foldr sort ( Dict.empty, [] )


eventNode : String -> Event -> List Node -> Node
eventNode tag { date, place } more =
    node tag "" ((date |> Maybe.map (GedcomDate.toNode >> List.singleton) |> Maybe.withDefault []) ++ textNode "PLAC" place ++ more)


{-| Without a date or place, an event is said to have happened by a "Y".
-}
orItHappened : Node -> Node
orItHappened (Node itsEvent) =
    if List.any (\child -> Node.hasTag "DATE" child || Node.hasTag "PLAC" child) itsEvent.children then
        Node itsEvent

    else
        Node { itsEvent | value = "Y" }


textNode : String -> Maybe String -> List Node
textNode tag =
    Maybe.map (\words -> [ node tag (Node.escape words) [] ]) >> Maybe.withDefault []


withChildren : List Node -> Node -> Node
withChildren more (Node parent) =
    Node { parent | children = parent.children ++ more }


familyRecord : Context -> ( Family, List Node ) -> Node
familyRecord context ( family, unread ) =
    let
        member : String -> PersonId -> Node
        member tag id =
            node tag (pointTo context tag id) []

        children : List Node
        children =
            List.map (member "CHIL") family.children

        married : Node
        married =
            eventNode "MARR" { date = family.marriage.date, place = family.marriage.place } (textNode "TYPE" family.marriage.note)

        ours : List Node
        ours =
            List.concat
                [ List.map2 member [ "HUSB", "WIFE" ] family.partners
                , children
                , [ married ]
                , case family.marriage.divorce of
                    NotDivorced ->
                        []

                    Divorced date ->
                        [ eventNode "DIV" { date = date, place = Nothing } [] |> orItHappened ]
                ]

        stillHolds : Node -> Bool
        stillHolds line =
            not (Node.hasTag "CHIL" line) || List.member (Node.value line) (List.map Node.value children)
    in
    node "FAM"
        ""
        (List.map (modern context) unread
            |> List.filter stillHolds
            |> withUnread ours
            |> List.filter (not << isEmptyEvent)
        )
        |> withXref (Dict.get family.id context.families |> Maybe.withDefault void)



-- WRITING BACK WHAT HAS NO FIELD


{-| Lines without a field, put back in the part of the record they were read
from. What does not belong to any part we write follows on its own.
-}
withUnread : List Node -> List Node -> List Node
withUnread ours unread =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    List.foldl putBack ours unread


putBack : Node -> List Node -> List Node
putBack unread ours =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    if List.member unread ours then
        ours

    else
        case splitWhere (belongsIn unread) ours of
            Just ( before, home, after ) ->
                before ++ combined home unread :: after

            Nothing ->
                ours ++ [ unread ]


combined : Node -> Node -> Node
combined (Node home) (Node unread) =
    -- IGNORE TCO: recurses only into nested lines, a handful of levels deep
    Node
        { home
            | value =
                if String.isEmpty unread.value then
                    home.value

                else
                    unread.value
            , children = withUnread home.children unread.children
        }


splitWhere : (a -> Bool) -> List a -> Maybe ( List a, a, List a )
splitWhere isIt items =
    let
        search : List a -> List a -> Maybe ( List a, a, List a )
        search before remaining =
            case remaining of
                item :: after ->
                    if isIt item then
                        Just ( List.reverse before, item, after )

                    else
                        search (item :: before) after

                [] ->
                    Nothing
    in
    search [] items


{-| A birth with another date is another account of the birth, not more about
the one we know.
-}
belongsIn : Node -> Node -> Bool
belongsIn (Node unread) (Node home) =
    let
        saysTheSame : Node -> Bool
        saysTheSame child =
            List.any (\known -> Node.hasTag (Node.tagOf child) known && Node.value known == Node.value child) home.children

        wouldBeReadAsOurs : Node -> Bool
        wouldBeReadAsOurs child =
            List.member unread.tag eventTags
                && (List.member (Node.tagOf child) [ "DATE", "PLAC" ] || (unread.tag == "MARR" && Node.hasTag "TYPE" child))
                && (Node.value child /= "" || Node.child "PHRASE" child /= Nothing)

        sameValue : Bool
        sameValue =
            (unread.value == home.value)
                || String.isEmpty unread.value
                || (List.member unread.tag eventTags && String.isEmpty home.value)
                || (unread.tag == "NAME" && isSameName unread.value home.value)
    in
    (unread.tag == home.tag)
        && (unread.value /= void)
        && sameValue
        && List.all (\child -> not (wouldBeReadAsOurs child) || saysTheSame child) unread.children


{-| "Nils\* Erik\* /Ström/ Jr." has more to it than "Nils Erik /Ström/".
-}
isSameName : String -> String -> Bool
isSameName fuller name =
    String.startsWith name (fuller |> String.replace "*" "" |> Tags.spacesOnce)
