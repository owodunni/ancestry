module History exposing (History, empty, record, redo, undo)

{-| Your own changes, to step back through. Each step is undone by writing
the earlier elements back as new versions, never by rewinding the document,
so changes merged in from other copies stay.
-}

import Document exposing (Change, Document, TieBreaker)


type alias History =
    { past : List Change
    , future : List Change
    }


empty : History
empty =
    { past = [], future = [] }


record : Change -> History -> History
record change history =
    { past = change :: history.past, future = [] }


undo : TieBreaker -> Document -> History -> Maybe ( Document, History )
undo tieBreaker document history =
    revertFirstNotOverwritten tieBreaker document history.past
        |> Maybe.map (\( reverted, past, reverse ) -> ( reverted, { past = past, future = reverse :: history.future } ))


redo : TieBreaker -> Document -> History -> Maybe ( Document, History )
redo tieBreaker document =
    swap >> undo tieBreaker document >> Maybe.map (Tuple.mapSecond swap)


swap : History -> History
swap { past, future } =
    { past = future, future = past }


revertFirstNotOverwritten : TieBreaker -> Document -> List Change -> Maybe ( Document, List Change, Change )
revertFirstNotOverwritten tieBreaker document changes =
    case changes of
        change :: rest ->
            let
                ( reverted, reverse ) =
                    Document.revertUnlessChangedSince tieBreaker change document
            in
            if nothingReverted reverse then
                revertFirstNotOverwritten tieBreaker document rest

            else
                Just ( reverted, List.map (Document.carryForward change reverse) rest, reverse )

        [] ->
            Nothing


nothingReverted : Change -> Bool
nothingReverted change =
    change.before == change.after
