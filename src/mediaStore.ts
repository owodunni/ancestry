// Photos for the trees open in this browser's tabs, so that reloading a page
// still shows them. Session storage holds the tree itself but is too small
// for photos, so they are kept in IndexedDB, which every tab shares. That is
// safe because a path is named after its content: two tabs storing the same
// path store the same photo.
//
// Nothing says when a tab is closed for good, so a file not stored or loaded
// for a month is forgotten.

const forgetAfterMs = 30 * 24 * 60 * 60 * 1000;
const storeName = "files";

interface StoredFile {
  readonly dataUrl: string;
  readonly used: number;
}

export type Files = Record<string, string>;

let opened: Promise<IDBDatabase> | null = null;

function database(): Promise<IDBDatabase> {
  opened ??= new Promise((resolve, reject) => {
    const request = indexedDB.open("ancestry-media", 1);
    request.onupgradeneeded = (): void => {
      request.result.createObjectStore(storeName);
    };
    request.onsuccess = (): void => {
      resolve(request.result);
    };
    request.onerror = (): void => {
      reject(request.error ?? new Error("IndexedDB did not open"));
    };
  });
  return opened;
}

async function inStore(
  mode: IDBTransactionMode,
  use: (store: IDBObjectStore) => void,
): Promise<void> {
  const transaction = (await database()).transaction(storeName, mode);
  use(transaction.objectStore(storeName));
  await new Promise<void>((resolve, reject) => {
    transaction.oncomplete = (): void => {
      resolve();
    };
    transaction.onerror = (): void => {
      reject(transaction.error ?? new Error("IndexedDB failed"));
    };
  });
}

export async function storeMedia(files: Files): Promise<void> {
  const used = Date.now();
  await inStore("readwrite", (store) => {
    for (const [path, dataUrl] of Object.entries(files)) {
      store.put({ dataUrl, used } satisfies StoredFile, path);
    }
  });
}

export async function loadMedia(paths: readonly string[]): Promise<Files> {
  const found: Files = {};
  const used = Date.now();
  await inStore("readwrite", (store) => {
    for (const path of paths) {
      const request = store.get(path);
      request.onsuccess = (): void => {
        const file = request.result as StoredFile | undefined;
        if (file !== undefined) {
          found[path] = file.dataUrl;
          store.put({ dataUrl: file.dataUrl, used } satisfies StoredFile, path);
        }
      };
    }
  });
  return found;
}

export async function forgetUnusedMedia(): Promise<void> {
  const before = Date.now() - forgetAfterMs;
  await inStore("readwrite", (store) => {
    const request = store.openCursor();
    request.onsuccess = (): void => {
      const cursor = request.result;
      if (cursor === null) {
        return;
      }
      if ((cursor.value as StoredFile).used < before) {
        cursor.delete();
      }
      cursor.continue();
    };
  });
}
