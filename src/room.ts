// A shared tree's link is `#room=<id>,<key>`, as in Excalidraw. The part
// after `#` never leaves the browser, so the relay sees the room's id but
// not the key, and passes on only what it cannot read.

export interface Room {
  readonly id: string;
  readonly key: CryptoKey;
  readonly link: string;
}

const hashPrefix = "#room=";
const ivLength = 12;

function toBase64url(bytes: Uint8Array): string {
  return btoa(String.fromCharCode(...bytes))
    .replaceAll("+", "-")
    .replaceAll("/", "_")
    .replace(/=+$/, "");
}

function fromBase64url(text: string): Uint8Array<ArrayBuffer> {
  const binary = atob(text.replaceAll("-", "+").replaceAll("_", "/"));
  return Uint8Array.from(binary, (char) => char.charCodeAt(0));
}

function linkTo(id: string, keyText: string): string {
  return new URL(`${hashPrefix}${id},${keyText}`, location.href).href;
}

export async function newRoom(): Promise<Room> {
  const id = toBase64url(crypto.getRandomValues(new Uint8Array(16)));
  const key = await crypto.subtle.generateKey(
    { name: "AES-GCM", length: 128 },
    true,
    ["encrypt", "decrypt"],
  );
  const keyText = toBase64url(
    new Uint8Array(await crypto.subtle.exportKey("raw", key)),
  );
  return { id, key, link: linkTo(id, keyText) };
}

/** The room in a link such as `location.hash`, if it names one. */
export function roomIn(hash: string): { id: string; keyText: string } | null {
  const match = /^#room=([\w-]+),([\w-]+)$/.exec(hash);
  return match?.[1] !== undefined && match[2] !== undefined
    ? { id: match[1], keyText: match[2] }
    : null;
}

export async function joinRoom(id: string, keyText: string): Promise<Room> {
  const key = await crypto.subtle.importKey(
    "raw",
    fromBase64url(keyText),
    "AES-GCM",
    false,
    ["encrypt", "decrypt"],
  );
  return { id, key, link: linkTo(id, keyText) };
}

export interface Connection {
  readonly send: (text: string) => void;
  readonly close: () => void;
}

/** Keeps a room's socket open, reopening it when it drops, until closed. */
export function connect(
  room: Room,
  onOpen: () => void,
  onMessage: (text: string) => void,
): Connection {
  let socket: WebSocket;
  let closed = false;
  // Encrypting and decrypting take their own time, so each waits for the one
  // before it: a photo must not overtake the tree it belongs to.
  let sent = Promise.resolve();
  let received = Promise.resolve();

  const open = (): void => {
    socket = new WebSocket(
      new URL(`/rooms/${room.id}`, location.href.replace(/^http/, "ws")),
    );
    socket.binaryType = "arraybuffer";
    socket.addEventListener("open", onOpen);
    socket.addEventListener("message", (event: MessageEvent<ArrayBuffer>) => {
      const decrypted = decrypt(room.key, event.data);
      received = received.then(() =>
        decrypted.then(onMessage, () => {
          // Not from someone with the key; ignored.
        }),
      );
    });
    socket.addEventListener("close", () => {
      if (!closed) {
        setTimeout(open, 2000);
      }
    });
  };
  open();

  return {
    send: (text): void => {
      const encrypted = encrypt(room.key, text);
      sent = sent.then(() =>
        encrypted.then((data) => {
          // Sent while reconnecting is lost; the greeting on reopening
          // brings everyone up to date.
          if (socket.readyState === WebSocket.OPEN) {
            socket.send(data);
          }
        }),
      );
    },
    close: (): void => {
      closed = true;
      socket.close();
    },
  };
}

async function encrypt(
  key: CryptoKey,
  text: string,
): Promise<Uint8Array<ArrayBuffer>> {
  const iv = crypto.getRandomValues(new Uint8Array(ivLength));
  const sealed = await crypto.subtle.encrypt(
    { name: "AES-GCM", iv },
    key,
    new TextEncoder().encode(text),
  );
  const data = new Uint8Array(ivLength + sealed.byteLength);
  data.set(iv);
  data.set(new Uint8Array(sealed), ivLength);
  return data;
}

async function decrypt(key: CryptoKey, data: ArrayBuffer): Promise<string> {
  const opened = await crypto.subtle.decrypt(
    { name: "AES-GCM", iv: new Uint8Array(data, 0, ivLength) },
    key,
    new Uint8Array(data, ivLength),
  );
  return new TextDecoder().decode(opened);
}
