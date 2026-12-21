import "@fontsource/eb-garamond/400.css";
import "@fontsource/eb-garamond/400-italic.css";
import "@fontsource/eb-garamond/600.css";
import "@fontsource/eb-garamond/700.css";
import "@fontsource/inter/400.css";
import "@fontsource/inter/500.css";
import "@fontsource/inter/600.css";
import "./style.css";
import { Elm } from "./Main.elm";
import { forgetUnusedMedia, loadMedia, storeMedia } from "./mediaStore.ts";
import { resizePhoto } from "./photos.ts";

const sessionKey = "ancestry-session";

// Session storage, not local storage: each tab keeps its own tree, so tabs
// never overwrite each other's. It is gone once the tab is closed.
// Storage can be turned off or full; the page still works without it, only
// forgetting the tree on reload.
function unlessStorageFails<T>(use: () => T): T | null {
  try {
    return use();
  } catch {
    return null;
  }
}

const app = Elm.Main.init({
  node: document.getElementById("app"),
  flags: {
    randomSeed: crypto.getRandomValues(new Int32Array(1))[0] ?? 0,
    storedSession: unlessStorageFails(() => sessionStorage.getItem(sessionKey)),
  },
});

app.ports.storeSession.subscribe((session) => {
  unlessStorageFails(() => {
    sessionStorage.setItem(sessionKey, session);
  });
});

// Like session storage, IndexedDB can be turned off; photos are then only
// forgotten on reload.
void forgetUnusedMedia().catch(() => undefined);

app.ports.storeMedia.subscribe((files) => {
  void storeMedia(files).catch(() => undefined);
});

app.ports.loadMedia.subscribe((paths) => {
  void loadMedia(paths)
    .then((files) => {
      app.ports.mediaLoaded.send(files);
    })
    .catch(() => undefined);
});

app.ports.resizePhoto.subscribe(({ person, dataUrl }) => {
  void resizePhoto(dataUrl).then((photo) => {
    app.ports.photoResized.send({ person, ...photo });
  });
});

let unsavedChanges = false;
app.ports.warnBeforeLeaving.subscribe((unsaved) => {
  unsavedChanges = unsaved;
});
addEventListener("beforeunload", (event) => {
  if (unsavedChanges) {
    event.preventDefault();
  }
});

// Elm cannot capture a pointer, and without capture a mouse outruns the
// sheet it pulls and drops it. Touch is captured by the browser already.
addEventListener("pointerdown", (event) => {
  if (event.target instanceof Element) {
    event.target.closest(".sheet-handle")?.setPointerCapture(event.pointerId);
  }
});
