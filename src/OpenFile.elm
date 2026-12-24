module OpenFile exposing (Draft, Drawing, FilterChoice(..), Focus, LayoutStyle(..), LinkForm, OpenFile, OpenPanel, Panel(..), centreLayoutOn, chooseFilter, closePanel, emptyLinkForm, exportName, foldSideBranches, howManyHidden, lowerPanel, mapPanZoom, markSaved, nameWithoutExtension, open, pictureOf, refocus, relayout, select, selectForEditing, selectedPerson, showPanel, toggleBranchKeepingCardInPlace, unfold, unlessDragged, useLayout, withDocument, withMedia)

import Branch exposing (Branch(..))
import Camera
import Chart.BranchToggle
import Chart.Card
import Dict
import Document exposing (Document, LinkProblem, Relative(..))
import Format.Archive as Archive
import History exposing (History)
import Layout exposing (Layout)
import Layout.Block exposing (Chip, LaidOut)
import Layout.Hourglass as Hourglass
import Layout.Staircase as Staircase
import Media exposing (Media)
import NameSearch
import PanZoom exposing (PanZoom)
import Picture
import Set exposing (Set)
import Sheet
import Tree exposing (FamilyId, Lineage, PersonId, Tree)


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

    -- What is typed to find someone else to filter by, until they are chosen.
    , filterSearch : Maybe NameSearch.Search
    , hiddenBranches : List Branch
    , branchToggles : List Chart.BranchToggle.Toggle
    , layoutStyle : LayoutStyle
    , layoutCentre : Maybe PersonId
    , unfolded : Set FamilyId
    , chips : List Chip
    , openPanel : Maybe OpenPanel

    -- As last imported or exported, to tell whether there are changes to lose.
    , savedTree : Tree
    , unsaved : Bool
    , treeOnItsWayToDrive : Maybe Tree
    , panZoom : PanZoom
    }


type LayoutStyle
    = Rows
    | Hourglass
    | SidewaysHourglass
    | PackedStaircase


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
    , generationsAway : Maybe Int
    }


{-| One at a time, so that two made before the page is redrawn both count.
-}
type FilterChoice
    = ChooseLineage (Maybe Lineage)
    | ChooseRelativesOf PersonId
    | ChooseGenerationsAway (Maybe Int)


type alias Draft =
    { field : String
    , text : String
    }


type alias LinkForm =
    { relative : Relative
    , search : NameSearch.Search
    , other : Maybe PersonId
    , problem : Maybe LinkProblem
    }


emptyLinkForm : LinkForm
emptyLinkForm =
    { relative = Spouse, search = NameSearch.startingWith "", other = Nothing, problem = Nothing }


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
    , filterSearch = Nothing
    , hiddenBranches = []
    , branchToggles = Chart.BranchToggle.all { whole = tree, hidden = [], layout = layout }
    , layoutStyle = Rows
    , layoutCentre = Nothing
    , unfolded = Set.empty
    , chips = []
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
    in
    toggled
        |> mapPanZoom (\panZoom -> { panZoom | camera = Camera.panBy (-dx * panZoom.camera.zoom) (-dy * panZoom.camera.zoom) panZoom.camera })
        |> closePanelOfSomeoneHiddenSince file


closePanelOfSomeoneHiddenSince : OpenFile -> OpenFile -> OpenFile
closePanelOfSomeoneHiddenSince before after =
    let
        isHiddenNow : PersonId -> Bool
        isHiddenNow id =
            Dict.member id before.layout.boxes && not (Dict.member id after.layout.boxes)
    in
    if Maybe.map isHiddenNow (selectedPerson after) == Just True then
        closePanel after

    else
        after


refocus : Maybe Focus -> OpenFile -> OpenFile
refocus focus file =
    let
        refocused : OpenFile
        refocused =
            { file | focus = focus, filterSearch = Nothing }

        hiddenBranches : List Branch
        hiddenBranches =
            case focus of
                Just { on } ->
                    Branch.withoutThoseHiding on (focusedTree refocused) file.hiddenBranches

                Nothing ->
                    file.hiddenBranches
    in
    relayout { refocused | hiddenBranches = hiddenBranches }
        |> closePanelOfSomeoneHiddenSince file


chooseFilter : FilterChoice -> OpenFile -> OpenFile
chooseFilter choice file =
    case choice of
        ChooseLineage Nothing ->
            refocus Nothing file

        ChooseLineage (Just lineage) ->
            refocus
                (case file.focus of
                    Just focus ->
                        Just { focus | lineage = lineage }

                    Nothing ->
                        firstIn file.tree [ selectedPerson file, file.layoutCentre ]
                            |> Maybe.map (\person -> { on = person, lineage = lineage, generationsAway = Nothing })
                )
                file

        ChooseRelativesOf person ->
            refocus (Maybe.map (\focus -> { focus | on = person }) file.focus) file

        ChooseGenerationsAway generations ->
            refocus (Maybe.map (\focus -> { focus | generationsAway = generations }) file.focus) file


relayout : OpenFile -> OpenFile
relayout file =
    let
        focused : Tree
        focused =
            focusedTree file

        shown : Tree
        shown =
            Branch.hideAll file.hiddenBranches focused

        centre : Maybe PersonId
        centre =
            centreToLayoutAround shown file

        laidOut : LaidOut
        laidOut =
            layOut file centre file.tree shown

        toggles : List Chart.BranchToggle.Toggle
        toggles =
            case ( file.layoutStyle, centre ) of
                ( Hourglass, Just _ ) ->
                    []

                ( SidewaysHourglass, Just _ ) ->
                    []

                ( PackedStaircase, Just person ) ->
                    allToggles |> Chart.BranchToggle.keepingShown person focused

                _ ->
                    allToggles

        allToggles : List Chart.BranchToggle.Toggle
        allToggles =
            Chart.BranchToggle.all { whole = focused, hidden = file.hiddenBranches, layout = laidOut.layout }
    in
    { file
        | layout = laidOut.layout
        , chips = laidOut.chips
        , layoutCentre =
            if centre == Nothing then
                file.layoutCentre

            else
                centre
        , generationCount = Layout.generationCount file.tree
        , branchToggles = toggles
    }


{-| `wholeTree` sizes the cards, so that a card shows the same facts whether
or not the people they mention are shown.
-}
layOut : OpenFile -> Maybe PersonId -> Tree -> Tree -> LaidOut
layOut { layoutStyle, unfolded } centre wholeTree shown =
    case ( layoutStyle, centre ) of
        ( Hourglass, Just person ) ->
            Hourglass.downwards (Chart.Card.sizeOf wholeTree) unfolded person shown

        ( SidewaysHourglass, Just person ) ->
            Hourglass.sideways (Chart.Card.sizeOf wholeTree) unfolded person shown

        ( PackedStaircase, Just person ) ->
            Staircase.layout (Chart.Card.sizeOf wholeTree) person shown

        _ ->
            { layout = layoutOf wholeTree shown, chips = [] }


type alias Drawing =
    { tree : Tree
    , layout : Layout
    , chips : List Chip
    }


pictureOf : Picture.Options -> OpenFile -> Drawing
pictureOf { cards } file =
    case cards of
        Picture.FullCards ->
            { tree = file.treeWithPhotos, layout = file.layout, chips = file.chips }

        Picture.SmallCards ->
            let
                shown : Tree
                shown =
                    Branch.hideAll file.hiddenBranches (focusedTree file)

                { layout, chips } =
                    layOut file (centreToLayoutAround shown file) (Picture.namesAndDatesOnly file.tree) (Picture.namesAndDatesOnly shown)
            in
            { tree = Picture.namesAndDatesOnly file.treeWithPhotos, layout = layout, chips = chips }


firstIn : Tree -> List (Maybe PersonId) -> Maybe PersonId
firstIn tree candidates =
    case candidates |> List.filterMap identity |> List.filter (\id -> Dict.member id tree.people) of
        chosen :: _ ->
            Just chosen

        [] ->
            Tree.youngestWithLongestAncestry tree


centreToLayoutAround : Tree -> OpenFile -> Maybe PersonId
centreToLayoutAround shown file =
    if file.layoutStyle == Rows then
        Nothing

    else
        firstIn shown [ Maybe.map .on file.focus, file.layoutCentre ]


useLayout : LayoutStyle -> OpenFile -> OpenFile
useLayout style file =
    relayout { file | layoutStyle = style }


centreLayoutOn : PersonId -> OpenFile -> OpenFile
centreLayoutOn id file =
    relayout { file | layoutCentre = Just id, focus = Nothing, unfolded = Set.empty }


unfold : FamilyId -> OpenFile -> OpenFile
unfold family file =
    relayout { file | unfolded = Set.insert family file.unfolded }


foldSideBranches : OpenFile -> OpenFile
foldSideBranches file =
    relayout { file | unfolded = Set.empty }


focusedTree : OpenFile -> Tree
focusedTree { focus, tree } =
    case focus of
        Just { on, lineage, generationsAway } ->
            Tree.focusWithin generationsAway lineage on tree

        Nothing ->
            tree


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
    nameWithoutExtension name ++ Archive.extension


nameWithoutExtension : String -> String
nameWithoutExtension name =
    case List.reverse (String.indexes "." name) of
        lastDot :: _ ->
            String.left lastDot name

        [] ->
            name
