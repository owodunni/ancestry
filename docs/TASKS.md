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
- [ ] Layout: multiple marriages, pedigree collapse, keeping wide trees
      compact.

## Rendering

- [x] Person card: photo, name, née, dates, places, occupation, story.
- [x] Connectors for marriages and descent, drawn in SVG.
- [ ] Pan and zoom; focus on a person; choose ancestors, descendants or both.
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
- [ ] Import a file by drag and drop.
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
