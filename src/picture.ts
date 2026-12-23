import { drawAsSvg } from "./svgDrawing.ts";

const margin = 12;

// A big tree is not shrunk past recognition; the preview scrolls instead.
// Paper always shows whole, as what matters is how it fills the sheets.
const smallestScale = 0.2;
const smallestScaleOnPaper = 0;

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
      String(
        Math.max(
          sheet.classList.contains("picture-sheet--paper")
            ? smallestScaleOnPaper
            : smallestScale,
          fitting,
        ),
      ),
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

function sheetInPreview(): HTMLElement | null {
  return document.querySelector<HTMLElement>("picture-preview .picture-sheet");
}

export async function savePictureAsSvg(name: string): Promise<void> {
  const sheet = sheetInPreview();
  if (sheet !== null) {
    await downloadSvg(sheet, name);
  }
}

function copyAtFullSize(sheet: HTMLElement): HTMLElement {
  const copy = document.createElement("div");
  copy.className = "picture-copy";
  copy.inert = true;
  copy.style.setProperty("--picture-scale", "1");
  copy.append(sheet.cloneNode(true));
  document.body.append(copy);
  return copy;
}

// In millimetres, as arranged by Paper.elm.
interface Pages {
  pageWidth: number;
  pageHeight: number;
  trim: number;
  columns: number;
  rows: number;
}

const partsOfThePicture = ".card, .chip, .marriage, .connector";

// Every sheet shows a part of the same picture. A big tree on many sheets
// would be slow to print if each held all of it.
function windowsOnto(whole: HTMLElement, pages: Pages): HTMLElement[] {
  const { left, top, width, height } = whole.getBoundingClientRect();
  const paneWidth = width / pages.columns;
  const paneHeight = height / pages.rows;
  const boxes = [...whole.querySelectorAll(partsOfThePicture)].map((part) =>
    part.getBoundingClientRect(),
  );
  // Rings, shadows and thick lines reach a little outside their boxes.
  const spill = 8;

  return Array.from({ length: pages.rows * pages.columns }, (_, index) => {
    const paneLeft = left + (index % pages.columns) * paneWidth;
    const paneTop = top + Math.floor(index / pages.columns) * paneHeight;
    const view = whole.cloneNode(true) as HTMLElement;
    view.querySelectorAll(partsOfThePicture).forEach((part, partIndex) => {
      const box = boxes[partIndex];
      if (
        box !== undefined &&
        (box.right + spill < paneLeft ||
          box.left - spill > paneLeft + paneWidth ||
          box.bottom + spill < paneTop ||
          box.top - spill > paneTop + paneHeight)
      ) {
        part.remove();
      }
    });
    view.style.left = `${String(left - paneLeft)}px`;
    view.style.top = `${String(top - paneTop)}px`;
    const pane = document.createElement("div");
    pane.className = "picture-pane";
    pane.style.inset = `${String(pages.trim)}mm`;
    pane.append(view);
    return pane;
  });
}

function pageWith(pane: HTMLElement, index: number, pages: Pages): HTMLElement {
  const page = document.createElement("div");
  page.className = "picture-page";
  page.style.width = `${String(pages.pageWidth)}mm`;
  page.style.height = `${String(pages.pageHeight)}mm`;
  page.append(pane);
  if (pages.rows * pages.columns > 1) {
    pane.classList.add("picture-pane--to-trim");
    const place = document.createElement("p");
    place.className = "picture-page-place";
    const row = Math.floor(index / pages.columns) + 1;
    const column = (index % pages.columns) + 1;
    place.textContent = `Row ${String(row)}, column ${String(column)}`;
    page.append(place);
  }
  return page;
}

export function printPicture(name: string, pages: Pages): void {
  const sheet = sheetInPreview();
  if (sheet === null) {
    return;
  }
  document.querySelector(".picture-copy")?.remove();
  const copy = copyAtFullSize(sheet);
  const whole = copy.querySelector<HTMLElement>(".picture-sheet");
  if (whole === null) {
    return;
  }
  const page = document.createElement("style");
  page.textContent = `@page { size: ${String(pages.pageWidth)}mm ${String(pages.pageHeight)}mm; margin: 0; }`;
  copy.replaceChildren(
    page,
    ...windowsOnto(whole, pages).map((pane, index) =>
      pageWith(pane, index, pages),
    ),
  );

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
  const copy = copyAtFullSize(sheet);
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
