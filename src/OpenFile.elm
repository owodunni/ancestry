module OpenFile exposing (Draft, Focus, LayoutStyle(..), LinkForm, OpenFile, OpenPanel, Panel(..), closePanel, emptyLinkForm, exportName, howManyHidden, lowerPanel, mapPanZoom, markSaved, open, relayout, select, selectForEditing, selectedPerson, showPanel, toggleBranchKeepingCardInPlace, unlessDragged, withDocument, withMedia)

import Branch exposing (Branch(..))
import Camera
import Chart.BranchToggle
import Chart.Card
import Dict
import Document exposing (Document, LinkProblem, Relative(..))
import Format.Archive as Archive
import History exposing (History)
import Layout exposing (Layout)
import Media exposing (Media)
import PanZoom exposing (PanZoom)
import Set exposing (Set)
import Sheet
import Tree exposing (FamilyId, Lineage, PersonId, Tree)
import TreeLayout exposing (Stub)


type alias OpenFile =
    { name : String
    , document : Document
    , media : Media
    , history : History

    -- Cached: slow to compute for a big tree.
    , tree : Tree
    , treeWithPhotos : Tree
    , layout : Layout
    , generationCount : Int
    , focus : Maybe Focus
    , hiddenBranches : List Branch
    , branchToggles : List Chart.BranchToggle.Toggle
    , layoutStyle : LayoutStyle

    -- Who the hourglass is drawn around: the one it first picked, unless
    -- someone else was chosen.
    , hourglassCentre : Maybe PersonId
    , unfolded : Set FamilyId
    , stubs : List Stub
    , openPanel : Maybe OpenPanel

    -- As last imported or exported, to tell whether there are changes to lose.
    , savedTree : Tree
    , unsaved : Bool
    , treeOnItsWayToDrive : Maybe Tree
    , panZoom : PanZoom
    }


{-| The hourglasses are prototypes, kept beside the rows by birth year to
compare them.
-}
type LayoutStyle
    = Rows
    | Hourglass TreeLayout.Shape


type alias OpenPanel =
    { about : Panel
    , height : Sheet.Height

    -- What is typed in a field until it is left, so that a redraw meanwhile keeps it.
    , draft : Maybe Draft
    , linkForm : LinkForm
    , photoProblem : Maybe String
    }


type Panel
    = PersonPanel PersonId
    | TreePanel


type alias Focus =
    { on : PersonId
    , lineage : Lineage
    }


type alias Draft =
    { field : String
    , text : String
    }


type alias LinkForm =
    { relative : Relative
    , typedName : String
    , highlightedSuggestion : Int
    , other : Maybe PersonId
    , problem : Maybe LinkProblem
    }


emptyLinkForm : LinkForm
emptyLinkForm =
    { relative = Spouse, typedName = "", highlightedSuggestion = 0, other = Nothing, problem = Nothing }


selectedPerson : OpenFile -> Maybe PersonId
selectedPerson file =
    case Maybe.map .about file.openPanel of
        Just (PersonPanel id) ->
            Just id

        _ ->
            Nothing


open : String -> ( Document, Media ) -> OpenFile
open name ( document, media ) =
    let
        tree : Tree
        tree =
            Document.toTree document

        layout : Layout
        layout =
            layoutOf tree tree
    in
    { name = name
    , document = document
    , media = media
    , history = History.empty
    , tree = tree
    , treeWithPhotos = Media.withPhotos media tree
    , layout = layout
    , generationCount = Layout.generationCount tree
    , focus = Nothing
    , hiddenBranches = []
    , branchToggles = Chart.BranchToggle.all { whole = tree, hidden = [], layout = layout }
    , layoutStyle = Rows
    , hourglassCentre = Nothing
    , unfolded = Set.empty
    , stubs = []
    , openPanel = Nothing
    , savedTree = tree
    , unsaved = False
    , treeOnItsWayToDrive = Nothing
    , panZoom = PanZoom.initial
    }


markSaved : Tree -> OpenFile -> OpenFile
markSaved tree file =
    { file | savedTree = tree, unsaved = file.tree /= tree }


withMedia : Media -> OpenFile -> OpenFile
withMedia media file =
    { file | media = media, treeWithPhotos = Media.withPhotos media file.tree }


withDocument : Document -> OpenFile -> OpenFile
withDocument document file =
    let
        tree : Tree
        tree =
            Document.toTree document
    in
    forgetWhoIsGone { file | document = document, tree = tree, treeWithPhotos = Media.withPhotos file.media tree, unsaved = tree /= file.savedTree }


forgetWhoIsGone : OpenFile -> OpenFile
forgetWhoIsGone file =
    let
        stillThere : PersonId -> Bool
        stillThere id =
            Dict.member id file.tree.people

        isAboutSomeoneThere : OpenPanel -> Bool
        isAboutSomeoneThere { about } =
            case about of
                PersonPanel id ->
                    stillThere id

                TreePanel ->
                    True

        fits : LinkForm -> Bool
        fits { other, relative } =
            (Maybe.map stillThere other /= Just False)
                && (case relative of
                        ChildIn family ->
                            List.any (\f -> f.id == family) file.tree.families

                        HalfSiblingThrough parent ->
                            stillThere parent

                        _ ->
                            True
                   )

        withFittingLinkForm : OpenPanel -> OpenPanel
        withFittingLinkForm panel =
            if fits panel.linkForm then
                panel

            else
                { panel | linkForm = emptyLinkForm }
    in
    { file
        | openPanel = file.openPanel |> keepIf isAboutSomeoneThere |> Maybe.map withFittingLinkForm
        , focus = keepIf (.on >> stillThere) file.focus
    }


keepIf : (a -> Bool) -> Maybe a -> Maybe a
keepIf keep =
    Maybe.andThen
        (\a ->
            if keep a then
                Just a

            else
                Nothing
        )


select : PersonId -> OpenFile -> OpenFile
select id file =
    if selectedPerson file == Just id then
        closePanel file

    else
        file
            |> reveal id
            |> showPanel (PersonPanel id)
                (if selectedPerson file == Nothing then
                    Sheet.Peeking

                 else
                    Maybe.map .height file.openPanel |> Maybe.withDefault Sheet.Peeking
                )


selectForEditing : PersonId -> OpenFile -> OpenFile
selectForEditing id file =
    if Dict.member id file.tree.people then
        relayout (reveal id (showPanel (PersonPanel id) Sheet.FillingTheScreen file))

    else
        file


reveal : PersonId -> OpenFile -> OpenFile
reveal id file =
    let
        focusShowingThem : Maybe Focus
        focusShowingThem =
            if Dict.member id (focusedTree file).people then
                file.focus

            else
                Nothing

        stillHidden : List Branch
        stillHidden =
            Branch.withoutThoseHiding id (focusedTree { file | focus = focusShowingThem }) file.hiddenBranches
    in
    if focusShowingThem == file.focus && stillHidden == file.hiddenBranches then
        file

    else
        relayout { file | focus = focusShowingThem, hiddenBranches = stillHidden }


unlessDragged : (OpenFile -> OpenFile) -> OpenFile -> OpenFile
unlessDragged onClick file =
    if PanZoom.wasDragged file.panZoom then
        file

    else
        onClick file


showPanel : Panel -> Sheet.Height -> OpenFile -> OpenFile
showPanel about height file =
    { file | openPanel = Just { about = about, height = height, draft = Nothing, linkForm = emptyLinkForm, photoProblem = Nothing } }


closePanel : OpenFile -> OpenFile
closePanel file =
    { file | openPanel = Nothing }


lowerPanel : OpenFile -> OpenFile
lowerPanel file =
    case file.openPanel of
        Just panel ->
            if panel.about == TreePanel || panel.height == Sheet.Peeking then
                closePanel file

            else
                { file | openPanel = Just { panel | height = Sheet.Peeking, draft = Nothing } }

        Nothing ->
            file


toggleBranchKeepingCardInPlace : Branch -> OpenFile -> OpenFile
toggleBranchKeepingCardInPlace branch file =
    let
        toggled : OpenFile
        toggled =
            relayout
                { file
                    | hiddenBranches =
                        if List.member branch file.hiddenBranches then
                            List.filter ((/=) branch) file.hiddenBranches

                        else
                            file.hiddenBranches ++ [ branch ]
                }

        partners : List PersonId
        partners =
            case branch of
                AncestorsOf id ->
                    [ id ]

                DescendantsOf familyId ->
                    file.tree.families |> List.filter (\family -> family.id == familyId) |> List.concatMap .partners

        cardMoved : Maybe ( Float, Float )
        cardMoved =
            partners
                |> List.filterMap
                    (\id ->
                        Maybe.map2 (\before after -> ( after.x - before.x, after.y - before.y ))
                            (Dict.get id file.layout.boxes)
                            (Dict.get id toggled.layout.boxes)
                    )
                |> List.head

        ( dx, dy ) =
            Maybe.withDefault ( 0, 0 ) cardMoved

        selectedIsHidden : Bool
        selectedIsHidden =
            Maybe.map (\id -> Dict.member id file.layout.boxes && not (Dict.member id toggled.layout.boxes)) (selectedPerson file)
                |> Maybe.withDefault False
    in
    toggled
        |> mapPanZoom (\panZoom -> { panZoom | camera = Camera.panBy (-dx * panZoom.camera.zoom) (-dy * panZoom.camera.zoom) panZoom.camera })
        |> (if selectedIsHidden then
                closePanel

            else
                identity
           )


relayout : OpenFile -> OpenFile
relayout file =
    let
        focused : Tree
        focused =
            focusedTree file

        shown : Tree
        shown =
            Branch.hideAll file.hiddenBranches focused
    in
    case ( file.layoutStyle, hourglassCentre shown file ) of
        ( Hourglass shape, Just centre ) ->
            let
                hourglass : TreeLayout.Hourglass
                hourglass =
                    TreeLayout.layout shape (Chart.Card.sizeOf file.tree) file.unfolded centre shown
            in
            { file
                | layout = hourglass.layout
                , stubs = hourglass.stubs
                , hourglassCentre = Just centre
                , generationCount = Layout.generationCount file.tree
                , branchToggles =
                    if shape == TreeLayout.PackedStaircase then
                        Chart.BranchToggle.all { whole = focused, hidden = file.hiddenBranches, layout = hourglass.layout }
                            |> List.filter (keepsCentre (lineUpFrom centre focused) focused)

                    else
                        []
            }

        _ ->
            let
                layout : Layout
                layout =
                    layoutOf file.tree shown
            in
            { file
                | layout = layout
                , stubs = []
                , generationCount = Layout.generationCount file.tree
                , branchToggles = Chart.BranchToggle.all { whole = focused, hidden = file.hiddenBranches, layout = layout }
            }


{-| The centre, their partners and all their ancestors.
-}
lineUpFrom : PersonId -> Tree -> Set PersonId
lineUpFrom centre tree =
    let
        couple : List PersonId
        couple =
            centre :: List.concatMap .partners (Tree.familiesAsPartner centre tree)
    in
    List.foldl (\id -> Set.union (Tree.ancestorsOf id tree)) (Set.fromList couple) couple


{-| Whether hiding the branch of `toggle` leaves the centre in the
staircase: hiding the ancestors of someone off the `line` up from the
centre would cut the centre away.
-}
keepsCentre : Set PersonId -> Tree -> Chart.BranchToggle.Toggle -> Bool
keepsCentre line tree toggle =
    case toggle.branch of
        AncestorsOf id ->
            Set.member id line

        DescendantsOf familyId ->
            tree.families
                |> List.filter (\family -> family.id == familyId)
                |> List.concatMap .children
                |> List.all (\child -> not (Set.member child line))


hourglassCentre : Tree -> OpenFile -> Maybe PersonId
hourglassCentre shown file =
    case List.filter (\id -> Dict.member id shown.people) (List.filterMap identity [ Maybe.map .on file.focus, file.hourglassCentre ]) of
        chosen :: _ ->
            Just chosen

        [] ->
            TreeLayout.mainPerson shown


focusedTree : OpenFile -> Tree
focusedTree { focus, tree } =
    case focus of
        Just { on, lineage } ->
            Tree.focus lineage on tree

        Nothing ->
            tree


{-| Cards are sized from the whole tree, so that a card shows the same facts
whether or not the people they mention are hidden.
-}
layoutOf : Tree -> Tree -> Layout
layoutOf wholeTree =
    Layout.layout (Chart.Card.sizeOf wholeTree)


mapPanZoom : (PanZoom -> PanZoom) -> OpenFile -> OpenFile
mapPanZoom f file =
    { file | panZoom = f file.panZoom }


howManyHidden : OpenFile -> Maybe String
howManyHidden file =
    if List.isEmpty file.hiddenBranches then
        Nothing

    else
        case Dict.size (Dict.diff (focusedTree file).people file.layout.boxes) of
            0 ->
                Nothing

            count ->
                Just (String.fromInt count ++ " hidden")


exportName : String -> String
exportName name =
    (case List.reverse (String.indexes "." name) of
        lastDot :: _ ->
            String.left lastDot name

        [] ->
            name
    )
        ++ Archive.extension
