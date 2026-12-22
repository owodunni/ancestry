module MarriageDetail exposing (Detail(..), field, setDivorced)

import Date exposing (Date)
import Field exposing (Field)
import Tree exposing (Divorce(..), Marriage)


type Detail
    = MarriageDate
    | MarriagePlace
    | MarriageNote
    | DivorceDate


field : Detail -> Field Marriage
field detail =
    case detail of
        MarriageDate ->
            Field.dated "Marriage date" .date (\date marriage -> { marriage | date = date })

        MarriagePlace ->
            Field.optional "Place of marriage" .place (\known marriage -> { marriage | place = known })

        MarriageNote ->
            Field.optional "Marriage note" .note (\known marriage -> { marriage | note = known })

        DivorceDate ->
            Field.dated "Divorce date" divorceDate setDivorceDate


divorceDate : Marriage -> Maybe Date
divorceDate marriage =
    case marriage.divorce of
        Divorced date ->
            date

        NotDivorced ->
            Nothing


setDivorceDate : Maybe Date -> Marriage -> Marriage
setDivorceDate date marriage =
    if marriage.divorce == NotDivorced && date == Nothing then
        marriage

    else
        { marriage | divorce = Divorced date }


setDivorced : Bool -> Marriage -> Marriage
setDivorced divorced marriage =
    { marriage
        | divorce =
            if divorced then
                Divorced (divorceDate marriage)

            else
                NotDivorced
    }
