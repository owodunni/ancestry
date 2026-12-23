import "@fontsource/eb-garamond/400.css";
import "@fontsource/eb-garamond/400-italic.css";
import "@fontsource/eb-garamond/600.css";
import "@fontsource/eb-garamond/700.css";
import "@fontsource/inter/400.css";
import "@fontsource/inter/500.css";
import "@fontsource/inter/600.css";
import "./style.css";
import {
  createFile,
  keysBuiltIntoPage,
  loadDriveScripts,
  pickFile,
  ProblemToShow,
  signIn,
  type DriveKeys,
} from "./drive.ts";
import { Elm } from "./Main.elm";
import { forgetUnusedMedia, loadMedia, storeMedia } from "./mediaStore.ts";
import { resizePhoto } from "./photos.ts";
import {
  definePicturePreview,
  printPicture,
  savePictureAsSvg,
} from "./picture.ts";
import {
  keepConnected,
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

const googleKeys = keysBuiltIntoPage();

definePicturePreview();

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
  connection = keepConnected(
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

let sharing = linkedRoom !== null;

app.ports.shareTree.subscribe(() => {
  if (sharing) {
    return;
  }
  sharing = true;
  void newRoom().then((room) => {
    history.replaceState(null, "", room.link);
    moveSessionTo(sessionKeyFor(room));
    enter(room);
  });
});

app.ports.stopSharing.subscribe(() => {
  connection?.close();
  connection = null;
  sharing = false;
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

app.ports.savePictureAsSvg.subscribe((name) => {
  void savePictureAsSvg(name);
});

app.ports.printPicture.subscribe(({ name, pages }) => {
  printPicture(name, pages);
});

// Closes at once, though the message to close can arrive after Elm has
// tried to focus something behind the dialog: Elm hears when it has closed.
// Opens on the next frame, once Elm has drawn what is in it.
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

document.addEventListener(
  "close",
  (event) => {
    if (event.target instanceof HTMLDialogElement) {
      app.ports.dialogClosed.send(null);
    }
  },
  true,
);

function connectDrive(keys: DriveKeys): void {
  const answer = <T>(
    asked: Promise<T | null>,
    send: (value: T) => void,
  ): void => {
    asked
      .then((value) => {
        if (value === null) {
          app.ports.driveStopped.send({ problem: null });
        } else {
          send(value);
        }
      })
      .catch((error: unknown) => {
        app.ports.driveStopped.send({
          problem:
            error instanceof ProblemToShow
              ? error.message
              : "Google Drive did not answer as expected.",
        });
      });
  };

  app.ports.loadDriveScripts.subscribe(() => {
    loadDriveScripts().catch(() => {
      // Choosing Google Drive tries again, and says so if that fails too.
    });
  });
  app.ports.openFromDrive.subscribe(() => {
    answer(pickFile(keys), app.ports.fileFromDrive.send);
  });
  app.ports.signInToDrive.subscribe(() => {
    answer(signIn(keys), () => {
      app.ports.signedInToDrive.send(null);
    });
  });
  app.ports.exportToDrive.subscribe(({ name, dataUrl }) => {
    answer(createFile(name, dataUrl), app.ports.exportedToDrive.send);
  });
}

if (googleKeys !== null) {
  connectDrive(googleKeys);
}

addEventListener("hashchange", () => {
  location.reload();
});
