// Google Drive, straight from the browser: nothing passes through a server
// of ours. The `drive.file` scope reaches only files picked in Google's own
// Picker or made here, never the rest of someone's Drive.
const scope = "https://www.googleapis.com/auth/drive.file";
const signInScript = "https://accounts.google.com/gsi/client";
const pickerScript = "https://apis.google.com/js/api.js";
const filesUrl = "https://www.googleapis.com/drive/v3/files";
const uploadUrl =
  "https://www.googleapis.com/upload/drive/v3/files?uploadType=resumable&fields=name,webViewLink";

export interface DriveKeys {
  readonly clientId: string;
  readonly apiKey: string;
}

export interface ExportedFile {
  readonly name: string;
  readonly link: string;
}

/** A failure worded for the person at the screen. */
export class DriveProblem extends Error {}

/** The keys the site was built with, if it was given any. */
export function driveKeys(): DriveKeys | null {
  const clientId = metaContent("google-client-id");
  const apiKey = metaContent("google-api-key");
  return clientId === null || apiKey === null ? null : { clientId, apiKey };
}

function metaContent(name: string): string | null {
  return (
    document.querySelector<HTMLMetaElement>(`meta[name="${name}"]`)?.content ??
    null
  );
}

const scripts = new Map<string, Promise<void>>();

function loadScript(url: string): Promise<void> {
  const known = scripts.get(url);
  if (known !== undefined) {
    return known;
  }
  const loading = new Promise<void>((resolve, reject) => {
    const script = document.createElement("script");
    script.src = url;
    script.onload = (): void => {
      resolve();
    };
    script.onerror = (): void => {
      scripts.delete(url);
      script.remove();
      reject(new DriveProblem("Google Drive could not be reached."));
    };
    document.head.append(script);
  });
  scripts.set(url, loading);
  return loading;
}

async function loadPicker(): Promise<void> {
  await loadScript(pickerScript);
  await new Promise<void>((resolve, reject) => {
    gapi.load("picker", {
      callback: resolve,
      onerror: () => {
        reject(new DriveProblem("Google Drive could not be reached."));
      },
    });
  });
}

/** Browsers only let a click open the sign-in window if it opens at once, so
the scripts have to be there before the click. */
export async function prepareDrive(): Promise<void> {
  await Promise.all([loadScript(signInScript), loadPicker()]);
}

let token: { readonly value: string; readonly expiresAt: number } | null = null;

/** Null when the person changed their mind. */
export async function signIn({ clientId }: DriveKeys): Promise<string | null> {
  if (token !== null && Date.now() < token.expiresAt) {
    return token.value;
  }
  await loadScript(signInScript);
  return new Promise((resolve, reject) => {
    google.accounts.oauth2
      .initTokenClient({
        client_id: clientId,
        scope,
        callback: (response) => {
          if (response.access_token) {
            const aMinuteEarly = (Number(response.expires_in) - 60) * 1000;
            token = {
              value: response.access_token,
              expiresAt: Date.now() + aMinuteEarly,
            };
            resolve(token.value);
          } else if (response.error === "access_denied") {
            resolve(null);
          } else {
            reject(new DriveProblem("Signing in to Google did not work."));
          }
        },
        error_callback: ({ type }) => {
          if (type === "popup_closed") {
            resolve(null);
          } else {
            reject(
              new DriveProblem(
                "The Google sign-in window could not open. Allow pop-ups for this site and try again.",
              ),
            );
          }
        },
      })
      .requestAccessToken();
  });
}

/** Null when the person changed their mind. */
export async function pickFile(keys: DriveKeys): Promise<File | null> {
  const signedIn = await signIn(keys);
  if (signedIn === null) {
    return null;
  }
  await loadPicker();
  const picked = await showPicker(keys, signedIn);
  if (picked === null) {
    return null;
  }
  const response = await request(
    `${filesUrl}/${encodeURIComponent(picked.id)}?alt=media&supportsAllDrives=true`,
    {},
    `${picked.name} could not be read from Google Drive.`,
  );
  return new File([await response.blob()], picked.name);
}

function showPicker(
  { clientId, apiKey }: DriveKeys,
  signedIn: string,
): Promise<{ id: string; name: string } | null> {
  return new Promise((resolve, reject) => {
    new google.picker.PickerBuilder()
      .addView(
        new google.picker.DocsView(google.picker.ViewId.DOCS)
          .setIncludeFolders(true)
          .setMode(google.picker.DocsViewMode.LIST),
      )
      .setOAuthToken(signedIn)
      .setDeveloperKey(apiKey)
      // A client id starts with the number of the Cloud project it is in.
      .setAppId(clientId.split("-")[0] ?? "")
      .setCallback(({ action, docs }) => {
        const file = docs?.[0];
        if (action === "picked" && file !== undefined) {
          resolve({ id: file.id, name: file.name ?? "Untitled" });
        } else if (action === "cancel") {
          resolve(null);
        } else if (action === "error") {
          reject(new DriveProblem("Google Drive could not show its files."));
        }
      })
      .build()
      .setVisible(true);
  });
}

/** Makes a new file, leaving any other of the same name as it is. */
export async function exportFile(
  name: string,
  dataUrl: string,
): Promise<ExportedFile> {
  const failure = `${name} could not be saved to Google Drive.`;
  const content = await (await fetch(dataUrl)).blob();
  // Resumable, because the other kinds of upload stop at 5 MB.
  const started = await request(
    uploadUrl,
    {
      method: "POST",
      headers: { "Content-Type": "application/json; charset=UTF-8" },
      body: JSON.stringify({ name, mimeType: content.type }),
    },
    failure,
  );
  const session = started.headers.get("Location");
  if (session === null) {
    throw new DriveProblem(failure);
  }
  const saved = await request(
    session,
    { method: "PUT", body: content },
    failure,
  );
  const file = (await saved.json()) as { name: string; webViewLink: string };
  return { name: file.name, link: file.webViewLink };
}

async function request(
  url: string,
  options: {
    method?: string;
    headers?: Record<string, string>;
    body?: BodyInit;
  },
  failure: string,
): Promise<Response> {
  const response = await fetch(url, {
    ...options,
    headers: {
      ...options.headers,
      Authorization: `Bearer ${token?.value ?? ""}`,
    },
  }).catch(() => {
    throw new DriveProblem(failure);
  });
  if (response.status === 401) {
    token = null;
    throw new DriveProblem("Google has signed you out. Try again to sign in.");
  }
  if (!response.ok) {
    throw new DriveProblem(failure);
  }
  return response;
}
