module MarriageDetail exposing (Detail(..), label, set, setDivorced, shown)

{-| The details of a marriage that can be edited one at a time, as text.
-}

import Date
import Tree exposing (Divorce(..), Marriage)


type Detail
    = MarriageDate
    | MarriagePlace
    | MarriageNote
    | DivorceDate


label : Detail -> String
label detail =
    case detail of
        MarriageDate ->
            "Marriage date"

        MarriagePlace ->
            "Place of marriage"

        MarriageNote ->
            "Marriage note"

        DivorceDate ->
            "Divorce date"


shown : Detail -> Marriage -> String
shown detail marriage =
    Maybe.withDefault ""
        (case detail of
            MarriageDate ->
                Maybe.map Date.toText marriage.date

            MarriagePlace ->
                marriage.place

            MarriageNote ->
                marriage.note

            DivorceDate ->
                case marriage.divorce of
                    Divorced date ->
                        Maybe.map Date.toText date

                    NotDivorced ->
                        Nothing
        )


set : Detail -> String -> Marriage -> Marriage
set detail typed marriage =
    case detail of
        MarriageDate ->
            { marriage | date = Date.fromText typed }

        MarriagePlace ->
            { marriage | place = Tree.knownText typed }

        MarriageNote ->
            { marriage | note = Tree.knownText typed }

        DivorceDate ->
            case ( marriage.divorce, Date.fromText typed ) of
                ( NotDivorced, Nothing ) ->
                    marriage

                ( _, date ) ->
                    { marriage | divorce = Divorced date }


setDivorced : Bool -> Marriage -> Marriage
setDivorced divorced marriage =
    case ( divorced, marriage.divorce ) of
        ( True, NotDivorced ) ->
            { marriage | divorce = Divorced Nothing }

        ( False, _ ) ->
            { marriage | divorce = NotDivorced }

        ( True, Divorced _ ) ->
            marriage
