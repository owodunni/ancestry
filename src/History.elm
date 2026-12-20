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


record : { before : Document, after : Document } -> History -> History
record { before, after } history =
    { past = { from = after, to = before } :: history.past, future = [] }


undo : TieBreaker -> Document -> History -> Maybe ( Document, History )
undo tieBreaker document history =
    restoreFirst tieBreaker document history.past
        |> Maybe.map (\( restored, past, reverse ) -> ( restored, { past = past, future = reverse :: history.future } ))


redo : TieBreaker -> Document -> History -> Maybe ( Document, History )
redo tieBreaker document history =
    restoreFirst tieBreaker document history.future
        |> Maybe.map (\( restored, future, reverse ) -> ( restored, { past = reverse :: history.past, future = future } ))


{-| Drops changes that another copy has since overwritten entirely.
-}
restoreFirst : TieBreaker -> Document -> List Change -> Maybe ( Document, List Change, Change )
restoreFirst tieBreaker document changes =
    case changes of
        change :: rest ->
            let
                ( restored, reverse ) =
                    Document.restore tieBreaker change document
            in
            if reverse.from == reverse.to then
                restoreFirst tieBreaker document rest

            else
                Just ( restored, rest, reverse )

        [] ->
            Nothing
