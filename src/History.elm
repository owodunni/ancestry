module History exposing (History, Step, empty, record, redo, undo)

{-| Your own changes, to step back through. Each step is undone by writing
the earlier elements back as new versions, never by rewinding the document,
so changes merged in from other copies stay.
-}

import Document exposing (Document, TieBreaker)


type alias History =
    { past : List Step
    , future : List Step
    }


type alias Step =
    { before : Document
    , after : Document
    }


empty : History
empty =
    { past = [], future = [] }


record : Step -> History -> History
record step history =
    { past = step :: history.past, future = [] }


undo : TieBreaker -> Document -> History -> Maybe ( Document, History )
undo tieBreaker document history =
    case history.past of
        step :: past ->
            Just
                ( Document.restore tieBreaker { from = step.after, to = step.before } document
                , { past = past, future = step :: history.future }
                )

        [] ->
            Nothing


redo : TieBreaker -> Document -> History -> Maybe ( Document, History )
redo tieBreaker document history =
    case history.future of
        step :: future ->
            Just
                ( Document.restore tieBreaker { from = step.before, to = step.after } document
                , { past = step :: history.past, future = future }
                )

        [] ->
            Nothing
