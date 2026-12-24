# Tasks

Roughly in order. Each task ships with tests (`tests/` for logic and views,
`e2e/` for what a visitor sees).

## Foundations

- [x] Data model, first cut: people, families, birth, death, occupation,
      marriage year, photo, story, source count (`src/Tree.elm`).
- [x] Data model for everything in `trad.ged`: whole dates in any wording
      (`src/Date.elm`), sex, the name someone goes by, christening, burial,
      place and note of a marriage, divorce, source notes, and details of the
      tree itself. Imported GEDCOM lines with no field of their own are kept
      on the person, family or tree as `unreadGedcom`, for the GEDCOM writer
      to write back.
- [ ] Data model, full: any number of events, places and sources as records
      (a second occupation or divorce, and sources that point to a record,
      are only in `unreadGedcom` so far).
- [x] Sample tree (five generations) for tests
      (`tests/Sample.elm`, and `e2e/fixtures/hartley.ged` as a file).
- [x] Layout: generations in rows, couples side by side, children centred
      under parents (`src/Layout.elm`).
- [x] Layout for big trees (`trad.ged`, 1052 people): rows by birth year,
      separate families apart, rows reordered so families sit together,
      least-squares placement; era bands labelled "born c. 1760".
- [x] Couples joined edge to edge, with their marriage (and divorce) hung
      below them. Someone who remarried stands between their partners, so
      half siblings hang from their own parents; a third partner and on
      stands apart, joined by a line below the cards.
- [ ] Layout: multiple marriages, pedigree collapse, keeping wide trees
      compact. Done by the layered layout below, which replaces
      `Layout.layout` but keeps its output (boxes and connectors).
      "Children sit below their parents" in `tests/LayoutTest.elm` holds
      only for `Fuzzers.treeWithOneMarriageEach`; switch it to
      `Fuzzers.tree` once this is done. Its counterexample: someone who
      marries a parent and later that parent's child is drawn in the same
      row as both, so the child sits level with the parent.

### Layered layout

A layered (Sugiyama-style) layout that knows about families, so trees of
20+ generations and linked houses read like a hand-drawn dynasty chart.

Parked until trees with a wider mix of card sizes need it. A prototype
on a real 1,052-person GEDCOM halved the width (69k to 37k px) but
nearly doubled the height, and lines at their own heights between rows
looked like circuit wiring. What helped: rows by birth year instead of
generation count (one long line and short families no longer mix eras),
and stacking childless, unmarried siblings in a column under their
parents (the biggest width win). elkjs out of the box was no narrower
than the current layout (62–69k px).

- [ ] Family graph: a node for each family as well as each person;
      partners join at the family node, children hang from it. A person
      with several marriages sits between their partners.
- [ ] Layers: generations as now, with an option to place rows by birth
      year so houses with different generation lengths line up.
- [ ] Pass-through points: a line that skips generations gets a point in
      each row it crosses, so it routes around cards instead of through
      them.
- [ ] Fewer crossings: order each row by the median position of
      relatives above and below, sweeping up and down; move couples as one
      block and keep each house together.
- [ ] Positions: Brandes–Köpf coordinate assignment, so main lines run
      straight down and wide trees stay compact.
- [ ] Row heights: let small cards sit close to large ones instead of
      every row being as tall as its tallest card.
- [ ] Line routing: each family's line across at its own height between
      rows, small hops where lines cross, rounded corners.
- [ ] Manual adjustments: pin a card, choose which house goes left or
      right; saved in the file, in tags of our own.
- [ ] Reference: compare against elkjs's layered layout on a large real
      GEDCOM to judge the result.

## Rendering

- [x] Person card: photo, name, née, dates, places, occupation, story.
- [x] Connectors for marriages and descent, drawn in SVG.
- [x] Zoom: buttons, Ctrl+wheel and pinch around the pointer, Fit; cards
      show less the further out (names, then blocks in family colours).
- [x] Smooth pan and zoom, like a whiteboard: the chart moves under a
      camera (one CSS transform) instead of CSS zoom and scrolling. Drag or
      wheel to pan, Ctrl+wheel or pinch to zoom around the pointer; cards
      change detail and text redraws sharp only once a gesture settles.
- [x] Focus on a person; choose ancestors, descendants or both. "Filter" in
      the toolbar opens a sheet to find the person by typing their name, and
      choose which relatives, up to how many generations away
      (`src/View/Filter.elm`).
- [x] Hide branches: a minus on the line above someone married hides the
      family they came from, one below a couple hides their descendants, and
      a plus shows them again (`src/Branch.elm`). Choosing someone hidden
      shows their branch.
- [ ] Remember hidden branches when the page is reloaded.
- [ ] Visual style: palette, typography, ornaments, optional family shields
      (CK3-inspired, original art).
- [x] Importance levels from how much is known (dates, places, occupation,
      marriage, photo, story, sources), plus a "feature" checkbox per person
      (`src/Knowledge.elm`).
- [x] Theme in Tailwind (`@theme` in `src/style.css`), with dark mode.
- [x] On a wide screen, a one-line header: a File menu that drops down, with
      the places to import from and export to beside it, the tree's name, and
      Share. It works from the keyboard too.
- [x] On a phone, a one-line header: a smaller title beside a menu button.
      The menu, and where to import from or export to, open as a sheet from
      the bottom. Adding a person,
      undo and redo are icons in the toolbar over the chart, with zoom.
- [x] On a phone, choosing someone shows their name in a sheet peeking up
      from the bottom, the chart still in view; pull it up or tap it for
      their details, down to put it away.
- [x] Highlight the selected person's direct line; fade the rest.
- [ ] Highlight a surname or people needing research; fade the rest.
- [ ] Line style for children born outside marriage.
- [ ] More chart styles: ancestor fan, hourglass, lifetime timeline, lineage
      scroll.
- [ ] Hourglass prototype: the centre's children are centred under the
      couple without checking the parents' unfolded brothers and sisters
      in the row below; pack them by outline if they overlap.
- [ ] Right-to-left names and layout; patronymic names; non-Gregorian
      calendars.
- [x] Save the chart as a PDF or an SVG from the File menu: a dialog with a
      preview, white, paper or dark colours whatever the page looks like,
      with or without the background (`src/View/SavePicture.elm`). The PDF
      comes from the browser's print window; the SVG is plain shapes and
      text with its fonts and photos inside (`src/svgDrawing.ts`).
- [x] Print on standard paper: A0 to A4 and US sizes, on one sheet or
      split over several to trim and join, turned the way that shows the
      chart largest, saying how small the text gets (`src/Paper.elm`). For
      a big tree: only the people the chart is filtered to, and cards with
      only names and dates.
- [ ] Print: a stylesheet for printing the page itself, without the dialog.
- [ ] Print: cut between cards rather than through them, and fold a very
      wide tree into strips below each other (a thousand people in rows
      need 75 sheets of A4 side by side to be readable).

## Files

- [x] Import and Export in the family header: import a file by picker,
      export it back as a download under the same name.
- [x] Import a file by drag and drop.
- [x] Welcome screen when no tree is open: the usual header and an
      outlined "John Doe" card where the tree would be; choosing the card
      starts a new tree with its first person. An empty tree shows the same
      card, which adds the first person.
- [x] Keep the open tree in the tab's session storage, so reloading the
      page carries on where it left off, unsaved changes still marked
      unsaved (`src/Session.elm`). Each tab keeps its own; a new tab starts
      afresh. Undo history, selection and camera start afresh too. A stored
      tree that cannot be opened is offered to download until the next tree
      opened replaces it.
- [x] Photos: "Choose photo…" in the editor. A photo is made smaller in
      the browser (longest side 512 px, JPEG) and named after its content
      (`media/<hash>.jpg`), which a person's `photoUrl` then holds
      (`src/Media.elm`). Photos outlive a reload in IndexedDB, forgotten
      after a month unused.
- [x] Every tree exports as a GEDZIP (`<name>.gdz`): a zip of `gedcom.ged`
      in GEDCOM 7 and the `media/` files the tree refers to
      (`src/Format/Archive.elm`). `.ged`, `.gdz` and `.gedzip` files
      open, from other programs too, with their photos. So does a `.zip`
      dropped on the page, though the import picker does not offer it.
- [ ] Source documents as files: scans, PDFs and other records kept in the
      `.gdz` file beside photos, once sources are records of their own.
- [ ] Media for big trees: a small thumbnail for cards beside the full
      photo, so a chart of hundreds of photos stays light.
- [x] Name a tree: clicking the title opens the details of the tree, to see
      and to edit: name, description, author and contact details, and the file
      it was imported from (`src/TreeDetail.elm`).
- [ ] Save in place with the File System Access API.
- [x] GEDCOM write, as GEDCOM 7 (`src/Format/GedcomWriter.elm`): lines kept
      from an imported file go back where they were, put the way GEDCOM 7
      has them. What GEDCOM has no tag for is in `src/Format/GedcomTags.elm`.
- [ ] GEDCOM 5.5.1 read. Still lost: lines without a level, lines nested too
      deep, and a second person with the same id, or a member of a family
      who is missing from the file. Files in UTF-16 do not open.
- [ ] GEDCOM 7 write: tags of older files that GEDCOM 7 dropped (`AFN`,
      `RFN`, `RIN`) and values it has as fixed words (`ROLE`, `MEDI`,
      `AGE`) are written as they were.
- [ ] GEDCOM X (JSON, XML) read and write.
- [ ] Gramps XML read and write.
- [x] Native JSON (`src/Format/Json.elm`), for reloads and live sharing only,
      not a file to open or save.
- [ ] Round-trip tests for every format against real-world sample files.

## Merge-free document

Stored the way Excalidraw stores a drawing, so that two copies of a tree
can always be combined without asking anyone. This is the basis for undo,
for merging copies of a file, and later for editing together.

- [x] Elements: each person, family and child's place in a family has an
      id, a version raised on every change, a random tie-breaker and a deleted
      mark. Two copies reconcile element by element, the later change
      winning (`src/Document.elm`). Families have ids in the native JSON.
- [x] Native JSON saves the document (format version 2), versions and
      deleted elements included, so a tree kept for a reload or shared live can be
      reconciled with another copy of it. Exported GEDCOM files hold the tree
      without its versions. Imports start every element at version 1 with no
      tie-breaker, so two imports of the same file are the same document; version
      1 files still open.
- [ ] Events, places and sources from the full data model as elements of
      their own.
- [ ] Merge copies on save: saving in place or to Drive reads the stored
      copy and reconciles it with the open tree before writing, so changes
      made elsewhere since it was opened are kept. GEDCOM files have no
      versions, so compare both with the tree as it was opened.
- [ ] Children ordered by fractional indices, so two people reordering
      siblings at once do not collide.
- [x] Editing together, live: "Share" in the family header makes a link;
      everyone with it edits the same tree. A small relay (`worker/`, a
      Durable Object per room) forwards each change, encrypted with a key
      kept in the link's `#` part so the relay never sees the tree. It
      stores nothing: copies reconcile when they meet (`src/Room.elm`,
      `src/room.ts`). Photos go once each, when they are new or someone
      joins, rather than with every change.
- [ ] Send only the elements that changed, not the whole tree, once trees
      are big enough for it to matter.
- [ ] Show who else has the shared tree open, and where they are.

## Editing

- [x] Select a person and edit their details in a side panel: "Edit
      details" turns the panel into fields, each one step to undo when it
      is left (`src/PersonDetail.elm`).
- [x] Add someone with no relatives yet ("Add person"), such as the first
      person in a new tree.
- [x] Add parent, spouse, child or sibling from the tree; the new person
      gets random ids so copies never collide, and opens for editing.
- [x] Link two people already in the tree as parent, spouse, sibling or
      child, refusing links that would make someone their own ancestor or
      marry them into their own line (`Tree.tangles`).
- [x] Find the person to link by typing their name: suggestions as you
      type, chosen by click or the arrow keys and Enter (`src/NameSearch.elm`).
- [x] Half siblings: add or link a parent of only one child, moving them
      out of the family they share with their siblings; a half sibling
      through either parent; and a child with someone unknown for someone
      already married.
- [x] Delete people and relationships: a deleted person, or one unlinked
      from a family, takes with them any family left joining nobody.
- [x] Undo and redo as a log of element changes: undo writes the earlier
      element back as a new version, so it only reverts your own changes
      (`src/History.elm`). Header buttons, Ctrl/⌘+Z and Ctrl/⌘+Shift+Z.
- [x] Warn before leaving with unsaved changes (since the last import or
      export), through a `beforeunload` port.

## Google Drive

- [x] Google sign-in with the `drive.file` scope only (`src/drive.ts`).
- [x] Import a file from Drive with the Google Picker.
- [x] Export to Drive, as a new file each time.
- [ ] Save back to the same file in Drive (see "Merge copies on save").
