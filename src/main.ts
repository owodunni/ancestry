import "@fontsource/eb-garamond/400.css";
import "@fontsource/eb-garamond/400-italic.css";
import "@fontsource/eb-garamond/600.css";
import "@fontsource/eb-garamond/700.css";
import "@fontsource/inter/400.css";
import "@fontsource/inter/500.css";
import "@fontsource/inter/600.css";
import "./style.css";
import { Elm } from "./Main.elm";

const sessionKey = "ancestry-session";

// Storage can be turned off or full; the page still works without it, only
// forgetting the tree on reload.
function storedSession(): string | null {
  try {
    return localStorage.getItem(sessionKey);
  } catch {
    return null;
  }
}

const app = Elm.Main.init({
  node: document.getElementById("app"),
  flags: {
    randomSeed: crypto.getRandomValues(new Int32Array(1))[0] ?? 0,
    session: storedSession(),
  },
});

app.ports.storeSession.subscribe((session) => {
  try {
    localStorage.setItem(sessionKey, session);
  } catch {
    // Full or turned off: see storedSession.
  }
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
