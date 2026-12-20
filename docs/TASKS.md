# Tasks

Roughly in order. Each task ships with tests (`tests/` for logic and views,
`e2e/` for what a visitor sees).

## Foundations

- [x] Data model, first cut: people, families, birth, death, occupation,
      marriage year, photo, story, source count (`src/Tree.elm`).
- [ ] Data model, full: events, places, sources as records, plus a bag for
      unknown records so round-trips are lossless.
- [x] Sample tree (five generations) for tests
      (`tests/Sample.elm`, and `e2e/fixtures/hartley.json` as a file).
- [x] Layout: generations in rows, couples side by side, children centred
      under parents (`src/Layout.elm`).
- [x] Layout for big trees (`trad.ged`, 1052 people): rows by birth year,
      separate families apart, rows reordered so families sit together,
      least-squares placement; era bands labelled "born c. 1760".
- [ ] Layout: multiple marriages, pedigree collapse, keeping wide trees
      compact. Done by the layered layout below, which replaces
      `Layout.layout` but keeps its output (boxes and connectors).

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
      right, collapse side branches; saved in the native JSON.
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
- [ ] Focus on a person; choose ancestors, descendants or both.
- [ ] Visual style: palette, typography, ornaments, optional family shields
      (CK3-inspired, original art).
- [x] Importance levels from how much is known (dates, places, occupation,
      marriage, photo, story, sources), plus a "feature" checkbox per person
      (`src/Knowledge.elm`).
- [x] Theme in Tailwind (`@theme` in `src/style.css`), with dark mode.
- [ ] Highlight a direct line, a surname or people needing research; fade
      the rest. Tried and taken out for now; revisit once the chart settles.
- [ ] Line style for children born outside marriage.
- [ ] More chart styles: ancestor fan, hourglass, lifetime timeline, lineage
      scroll.
- [ ] Right-to-left names and layout; patronymic names; non-Gregorian
      calendars.
- [ ] Print: print stylesheet, page size choice, multi-page split, SVG/PDF
      export.

## Files

- [x] Import and Export in the family header: import a file by picker,
      export it back as a download under the same name.
- [x] Import a file by drag and drop.
- [ ] Welcome screen when no tree is open: its own layout in place of the
      empty family header, with instructions on getting started.
- [ ] Save in place with the File System Access API.
- [ ] GEDCOM 5.5.1 read and write.
- [ ] GEDCOM 7 and GEDZIP read and write.
- [ ] GEDCOM X (JSON, XML) read and write.
- [ ] Gramps XML read and write.
- [x] Native JSON, first cut (`src/Format/Json.elm`).
- [ ] Native JSON with layout and style.
- [ ] Round-trip tests for every format against real-world sample files.

## Editing

- [ ] Select a person and edit their details in a side panel.
- [ ] Add parent, spouse, child or sibling from the tree.
- [ ] Delete people and relationships.
- [ ] Undo and redo.
- [ ] Warn before leaving with unsaved changes.

## Google Drive

- [ ] Google sign-in with the `drive.file` scope only.
- [ ] Open a file from Drive with the Google Picker.
- [ ] Save and save-as to Drive.
