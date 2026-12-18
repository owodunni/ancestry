# Tasks

Roughly in order. Each task ships with tests (`tests/` for logic and views,
`e2e/` for what a visitor sees).

## Foundations

- [ ] Data model: people, families, events, places, sources, plus a bag for
      unknown records so round-trips are lossless.
- [ ] Sample tree (three or four generations) bundled for development and
      tests.
- [ ] Layout: place generations in rows, couples side by side, children
      centred under parents; handle multiple marriages and pedigree collapse.

## Rendering

- [ ] Person card: portrait frame, name, dates, title.
- [ ] Connectors for marriages and descent, drawn in SVG.
- [ ] Pan and zoom; focus on a person; choose ancestors, descendants or both.
- [ ] Visual style: palette, typography, ornaments, house shields
      (CK3-inspired, original art).
- [ ] Importance levels (title holder, notable, other, married in), set
      automatically from titles and editable per person.
- [ ] Highlight a bloodline, a house or the title holders; fade the rest.
- [ ] Line styles: descent, marriage, born outside marriage; marks for
      killed or murdered.
- [ ] More chart styles: ancestor fan, hourglass, lifetime timeline, lineage
      scroll.
- [ ] Right-to-left names and layout; patronymic names; non-Gregorian
      calendars.
- [ ] Print: print stylesheet, page size choice, multi-page split, SVG/PDF
      export.

## Files

- [ ] Open a file by picker or drag and drop.
- [ ] Save to the computer (File System Access API, download as fallback).
- [ ] GEDCOM 5.5.1 read and write.
- [ ] GEDCOM 7 and GEDZIP read and write.
- [ ] GEDCOM X (JSON, XML) read and write.
- [ ] Gramps XML read and write.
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
