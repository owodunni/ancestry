# Product

Ancestry is a website for viewing, editing and printing family trees. It
should make the most beautiful family trees on the web: something you want to
frame and hang on a wall.

## Goals

1. **Beautiful trees.** Visual style inspired by the dynasty trees in Crusader
   Kings III: each person a framed portrait card with name and dates.
2. **Many chart styles.** The same family can be drawn in different styles,
   each a separate look over the same data: dynasty tree, ancestor
   fan, hourglass, lifetime timeline, and a vertical lineage scroll inspired by
   illuminated Ottoman and Persian genealogy scrolls (silsilename), with one
   main line of medallions running down an ornamented page.
3. **Family trees for ordinary families.** Most family trees are about ordinary
   people, not titles. Each person is drawn according to how much is known
   about them (dates, places, photo, story, sources): a full card with
   photo for the well documented, name, dates and places for the middle, a
   small name for the sparse. Titles and coats of arms are optional
   extras for families that have them.
4. **Every culture's names and dates.** Names in any script, including
   right-to-left Arabic and Hebrew; patronymic name chains (ibn, bin, ap,
   -son); Julian, Hebrew, Hijri and other calendars alongside Gregorian.
5. **Printable.** Every view prints well: print stylesheets, page sizes from
   A4 to poster, large trees split across pages or exported as one SVG/PDF,
   legible in black and white.
6. **Editable.** Add, edit and remove people, relationships, events and
   sources directly on the tree, with undo.
7. **Many formats.** Open and save the common genealogy formats without losing
   data we do not understand. We save in the standard format, GEDCOM 7 in a
   GEDZIP with the photos, so that a tree opens in other programs too:
   - GEDCOM 5.5.1 and GEDCOM 7 (including GEDZIP)
   - GEDCOM X (JSON and XML)
   - Gramps XML
   - our own JSON (lossless, includes layout and style choices)
8. **Your files, your storage.** No account and no server-side storage. Upload
   a file or drag it onto the page; save it back to your computer or to Google
   Drive.

## Approach

- Render the tree with the DOM (HTML and CSS, SVG for connectors and shields).
  No WebGL for now. This keeps text crisp, accessible, selectable and
  printable. Revisit only if very large trees become too slow.
- Elm for the model, parsing, layout and views. Small TypeScript ports for the
  browser APIs Elm lacks: file pickers, the File System Access API and Google
  Drive.
- Tailwind CSS. Each chart style is a stylesheet over the same markup, and fonts are
  served from the site itself.
- One internal data model. Each format has a parser into it and a writer out
  of it. Records and tags we do not model are kept and written back.
- The model is merge-free, like Excalidraw's: small elements with ids and
  versions, so two copies always combine without conflicts. Undo, merging
  copies of a file and, later, editing together all build on it.
- Layout is a pure function from the model to positions, so it can be tested
  and reused for screen and print.

## Non-goals for now

- Accounts, or a server that stores trees. Editing together will need at
  most a relay that passes encrypted changes along and keeps nothing.
- Syncing with online services such as FamilySearch or Ancestry.com.
- WebGL or canvas rendering.
