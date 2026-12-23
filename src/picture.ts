import { drawAsSvg } from "./svgDrawing.ts";

const margin = 12;

// A big tree is not shrunk past recognition; the preview scrolls instead.
const smallestScale = 0.2;

function propertyInPixels(element: HTMLElement, name: string): number {
  return Number(getComputedStyle(element).getPropertyValue(name));
}

function sizeOf(sheet: HTMLElement): { width: number; height: number } {
  return {
    width: propertyInPixels(sheet, "--picture-width"),
    height: propertyInPixels(sheet, "--picture-height"),
  };
}

class PicturePreview extends HTMLElement {
  #fitted = false;
  readonly #resized = new ResizeObserver(() => {
    this.#fit();
  });

  connectedCallback(): void {
    this.#resized.observe(this);
    // The picture changes size when someone editing the same tree adds to it.
    const picture = this.querySelector(".picture");
    if (picture !== null) {
      this.#resized.observe(picture);
    }
  }

  disconnectedCallback(): void {
    this.#resized.disconnect();
  }

  #fit(): void {
    const sheet = this.querySelector<HTMLElement>(".picture-sheet");
    if (sheet === null) {
      return;
    }
    const { width, height } = sizeOf(sheet);
    const fitting = Math.min(
      1,
      (this.clientWidth - 2 * margin) / width,
      (this.clientHeight - 2 * margin) / height,
    );
    this.style.setProperty(
      "--picture-scale",
      String(Math.max(smallestScale, fitting)),
    );
    // A tree wider than the preview often has nobody at its left edge.
    if (!this.#fitted) {
      this.#fitted = true;
      this.scrollLeft = (this.scrollWidth - this.clientWidth) / 2;
    }
  }
}

export function definePicturePreview(): void {
  customElements.define("picture-preview", PicturePreview);
}

export async function savePicture(
  format: "PDF" | "SVG",
  name: string,
): Promise<void> {
  const sheet = document.querySelector<HTMLElement>(
    "picture-preview .picture-sheet",
  );
  if (sheet === null) {
    return;
  }
  if (format === "PDF") {
    print(sheet, name);
  } else {
    await downloadSvg(sheet, name);
  }
}

function copyOntoPage(sheet: HTMLElement, scale: number): HTMLElement {
  const copy = document.createElement("div");
  copy.className = "picture-copy";
  copy.inert = true;
  copy.style.setProperty("--picture-scale", String(scale));
  copy.append(sheet.cloneNode(true));
  document.body.append(copy);
  return copy;
}

// PDF readers show no page larger than 200 inches, 96 pixels each.
const longestPageSide = 200 * 96;

function print(sheet: HTMLElement, name: string): void {
  const { width, height } = sizeOf(sheet);
  const scale = Math.min(1, longestPageSide / Math.max(width, height));
  document.querySelector(".picture-copy")?.remove();
  const copy = copyOntoPage(sheet, scale);

  // Rounded up, or the last fraction of a pixel spills onto a second page.
  const pageSize = [width, height]
    .map((side) => `${String(Math.ceil(side * scale))}px`)
    .join(" ");
  const page = document.createElement("style");
  page.textContent = `@page { size: ${pageSize}; margin: 0; }`;
  copy.append(page);

  // Browsers suggest the title of the page as the name of the file.
  const title = document.title;
  document.title = name;
  addEventListener(
    "afterprint",
    () => {
      copy.remove();
      document.title = title;
    },
    { once: true },
  );
  window.print();
}

async function downloadSvg(sheet: HTMLElement, name: string): Promise<void> {
  const copy = copyOntoPage(sheet, 1);
  try {
    const picture = copy.querySelector<HTMLElement>(".picture");
    if (picture === null) {
      return;
    }
    const svg = await drawAsSvg(picture, name);
    const url = URL.createObjectURL(new Blob([svg], { type: "image/svg+xml" }));
    const link = document.createElement("a");
    link.href = url;
    link.download = `${name}.svg`;
    link.click();
    setTimeout(() => {
      URL.revokeObjectURL(url);
    }, 60_000);
  } finally {
    copy.remove();
  }
}
