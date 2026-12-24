// Photos are made small enough to keep many in one file: a portrait on a
// card or a printed chart never needs more than this.
const longestSide = 512;
const jpegQuality = 0.85;

export interface ResizedPhoto {
  readonly path: string;
  readonly dataUrl: string;
}

export async function resizePhoto(
  dataUrl: string,
): Promise<ResizedPhoto | null> {
  try {
    const original = await (await fetch(dataUrl)).blob();
    const bitmap = await createImageBitmap(original);
    const scale = Math.min(
      1,
      longestSide / Math.max(bitmap.width, bitmap.height),
    );
    const canvas = new OffscreenCanvas(
      Math.max(1, Math.round(bitmap.width * scale)),
      Math.max(1, Math.round(bitmap.height * scale)),
    );
    const context = canvas.getContext("2d");
    if (context === null) {
      return null;
    }
    // JPEG has no transparency; without this, see-through parts turn black.
    context.fillStyle = "#fff";
    context.fillRect(0, 0, canvas.width, canvas.height);
    context.drawImage(bitmap, 0, 0, canvas.width, canvas.height);
    bitmap.close();
    const jpeg = await canvas.convertToBlob({
      type: "image/jpeg",
      quality: jpegQuality,
    });
    return {
      path: `media/${await contentName(jpeg)}.jpg`,
      dataUrl: await asDataUrl(jpeg),
    };
  } catch {
    return null;
  }
}

async function contentName(blob: Blob): Promise<string> {
  const digest = await crypto.subtle.digest(
    "SHA-256",
    await blob.arrayBuffer(),
  );
  return Array.from(new Uint8Array(digest).slice(0, 16), (byte) =>
    byte.toString(16).padStart(2, "0"),
  ).join("");
}

/** Null when the site does not answer, or does not let others read it. */
export async function fetchAsDataUrl(
  url: string | URL,
): Promise<string | null> {
  try {
    const answer = await fetch(url);
    return answer.ok ? await asDataUrl(await answer.blob()) : null;
  } catch {
    return null;
  }
}

function asDataUrl(blob: Blob): Promise<string> {
  return new Promise((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = (): void => {
      if (typeof reader.result === "string") {
        resolve(reader.result);
      } else {
        reject(new Error("not read as text"));
      }
    };
    reader.onerror = (): void => {
      reject(reader.error ?? new Error("unreadable"));
    };
    reader.readAsDataURL(blob);
  });
}
