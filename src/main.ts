import "@fontsource/eb-garamond/400.css";
import "@fontsource/eb-garamond/400-italic.css";
import "@fontsource/eb-garamond/600.css";
import "@fontsource/eb-garamond/700.css";
import "@fontsource/inter/400.css";
import "@fontsource/inter/500.css";
import "@fontsource/inter/600.css";
import "./style.css";
import {
  DriveProblem,
  driveKeys,
  exportFile,
  pickFile,
  prepareDrive,
  signIn,
  type DriveKeys,
} from "./drive.ts";
import { Elm } from "./Main.elm";
import { forgetUnusedMedia, loadMedia, storeMedia } from "./mediaStore.ts";
import { resizePhoto } from "./photos.ts";
import {
  connect,
  joinRoom,
  newRoom,
  roomIn,
  type Connection,
  type Room,
} from "./room.ts";

// A shared tree is kept apart from the tab's own, so that opening a link
// to one does not replace the tree the tab had open.
const ownSessionKey = "ancestry-session";
const sessionKeyFor = (room: { id: string } | null): string =>
  room === null ? ownSessionKey : `${ownSessionKey}:${room.id}`;
const linkedRoom = roomIn(location.hash);
let sessionKey = sessionKeyFor(linkedRoom);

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

const googleKeys = driveKeys();

const app = Elm.Main.init({
  node: document.getElementById("app"),
  flags: {
    randomSeed: crypto.getRandomValues(new Int32Array(1))[0] ?? 0,
    storedSession: unlessStorageFails(() => sessionStorage.getItem(sessionKey)),
    room: linkedRoom === null ? null : location.href,
    driveAvailable: googleKeys !== null,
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
    app.ports.photoResized.send({ person, photo });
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

let connection: Connection | null = null;

function enter(room: Room): void {
  connection = connect(
    room,
    () => {
      app.ports.joinedRoom.send(room.link);
    },
    (text) => {
      app.ports.receivedFromRoom.send(text);
    },
  );
}

function moveSessionTo(key: string): void {
  const session = unlessStorageFails(() => sessionStorage.getItem(sessionKey));
  sessionKey = key;
  if (session !== null) {
    unlessStorageFails(() => {
      sessionStorage.setItem(key, session);
    });
  }
}

if (linkedRoom !== null) {
  void joinRoom(linkedRoom.id, linkedRoom.keyText).then(enter);
}

app.ports.shareTree.subscribe(() => {
  void newRoom().then((room) => {
    history.replaceState(null, "", room.link);
    moveSessionTo(sessionKeyFor(room));
    enter(room);
  });
});

app.ports.stopSharing.subscribe(() => {
  connection?.close();
  connection = null;
  history.replaceState(null, "", location.pathname + location.search);
  moveSessionTo(ownSessionKey);
});

app.ports.sendToRoom.subscribe((texts) => {
  texts.forEach((text) => connection?.send(text));
});

app.ports.copyToClipboard.subscribe((text) => {
  navigator.clipboard.writeText(text).catch(() => {
    // The link is still there to select and copy by hand.
  });
});

// Elm cannot open a dialog as modal. It closes at once, because nothing
// behind an open one can take the focus. It opens on the next frame, after
// Elm has drawn what is in it.
app.ports.showDialog.subscribe((shown) => {
  const dialog = document.querySelector("dialog");
  if (!shown) {
    dialog?.close();
    return;
  }
  requestAnimationFrame(() => {
    if (dialog?.open === true) {
      dialog.querySelector<HTMLElement>("[autofocus]")?.focus();
    } else {
      dialog?.showModal();
    }
  });
});

function withDrive(use: (keys: DriveKeys) => Promise<void>): void {
  if (googleKeys !== null) {
    use(googleKeys).catch((error: unknown) => {
      app.ports.driveStopped.send(
        error instanceof DriveProblem
          ? error.message
          : "Google Drive did not answer as expected.",
      );
    });
  }
}

app.ports.prepareDrive.subscribe(() => {
  if (googleKeys !== null) {
    void prepareDrive().catch(() => {
      // Choosing Google Drive tries again, and says so if that fails too.
    });
  }
});

app.ports.openFromDrive.subscribe(() => {
  withDrive(async (keys) => {
    const file = await pickFile(keys);
    if (file === null) {
      app.ports.driveStopped.send(null);
    } else {
      app.ports.fileFromDrive.send(file);
    }
  });
});

app.ports.signInToDrive.subscribe(() => {
  withDrive(async (keys) => {
    if ((await signIn(keys)) === null) {
      app.ports.driveStopped.send(null);
    } else {
      app.ports.signedInToDrive.send(null);
    }
  });
});

app.ports.exportToDrive.subscribe(({ name, dataUrl }) => {
  withDrive(async () => {
    app.ports.exportedToDrive.send(await exportFile(name, dataUrl));
  });
});

// Following a link to another room in this tab opens that room.
addEventListener("hashchange", () => {
  location.reload();
});
