import { drawAsSvg } from "./svgDrawing.ts";

const margin = 12;

// A big tree is not shrunk past recognition; the preview scrolls instead.
const smallestScale = 0.2;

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
    endPrinting();
  }

  #fit(): void {
    const picture = this.querySelector<HTMLElement>(".picture");
    if (picture === null) {
      return;
    }
    const fitting = Math.min(
      1,
      (this.clientWidth - 2 * margin) / picture.offsetWidth,
      (this.clientHeight - 2 * margin) / picture.offsetHeight,
    );
    // Paper always shows whole, as what matters is how it fills the sheets.
    const smallest = this.querySelector(".picture-sheet--paper")
      ? 0
      : smallestScale;
    this.style.setProperty(
      "--picture-scale",
      String(Math.max(smallest, fitting)),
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

function copyOfPreview(): { copy: HTMLElement; sheet: HTMLElement } | null {
  const sheet = document
    .querySelector("picture-preview .picture-sheet")
    ?.cloneNode(true);
  if (!(sheet instanceof HTMLElement)) {
    return null;
  }
  const copy = document.createElement("div");
  copy.className = "picture-copy";
  copy.inert = true;
  copy.append(sheet);
  document.body.append(copy);
  return { copy, sheet };
}

export async function savePictureAsSvg(name: string): Promise<void> {
  const copied = copyOfPreview();
  const picture = copied?.sheet.querySelector<HTMLElement>(".picture");
  if (!copied || !picture) {
    return;
  }
  try {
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
    copied.copy.remove();
  }
}

/** Sizes in millimetres, as arranged by Paper.elm. */
interface Pages {
  readonly pageWidth: number;
  readonly pageHeight: number;
  readonly trim: number;
  readonly columns: number;
  readonly rows: number;
}

const partsOfThePicture = ".card, .chip, .marriage, .connector";

// Rings, shadows and thick lines reach a little outside their boxes.
const spill = 8;

function pagesShowing(sheet: HTMLElement, pages: Pages): HTMLElement[] {
  const { left, top, width, height } = sheet.getBoundingClientRect();
  const boxes = [...sheet.querySelectorAll(partsOfThePicture)].map((part) =>
    part.getBoundingClientRect(),
  );
  const paneWidth = width / pages.columns;
  const paneHeight = height / pages.rows;

  return Array.from({ length: pages.rows * pages.columns }, (_, index) => {
    const row = Math.floor(index / pages.columns);
    const column = index % pages.columns;
    const pane = new DOMRect(
      left + column * paneWidth,
      top + row * paneHeight,
      paneWidth,
      paneHeight,
    );
    const view = sheet.cloneNode(true) as HTMLElement;
    // A big tree on many sheets would be slow to print if each held all of it.
    view.querySelectorAll(partsOfThePicture).forEach((part, partIndex) => {
      const box = boxes[partIndex];
      if (box !== undefined && !overlaps(box, pane)) {
        part.remove();
      }
    });
    view.style.left = `${String(left - pane.left)}px`;
    view.style.top = `${String(top - pane.top)}px`;
    return pageWith(
      view,
      `Row ${String(row + 1)}, column ${String(column + 1)}`,
      pages,
    );
  });
}

function overlaps(part: DOMRect, pane: DOMRect): boolean {
  return (
    part.right + spill >= pane.left &&
    part.left - spill <= pane.right &&
    part.bottom + spill >= pane.top &&
    part.top - spill <= pane.bottom
  );
}

function pageWith(view: HTMLElement, place: string, pages: Pages): HTMLElement {
  const page = document.createElement("div");
  page.className = "picture-page";
  page.style.width = `${String(pages.pageWidth)}mm`;
  page.style.height = `${String(pages.pageHeight)}mm`;
  const pane = document.createElement("div");
  pane.className = "picture-pane";
  pane.style.inset = `${String(pages.trim)}mm`;
  pane.append(view);
  page.append(pane);
  if (pages.trim > 0) {
    pane.classList.add("picture-pane--to-trim");
    const label = document.createElement("p");
    label.className = "picture-page-place";
    label.textContent = place;
    page.append(label);
  }
  return page;
}

let printing: { copy: HTMLElement; pageTitle: string } | null = null;

export function printPicture(name: string, pages: Pages): void {
  endPrinting();
  const copied = copyOfPreview();
  if (copied === null) {
    return;
  }
  const { copy, sheet } = copied;
  const pageSize = document.createElement("style");
  pageSize.textContent = `@page { size: ${String(pages.pageWidth)}mm ${String(pages.pageHeight)}mm; margin: 0; }`;
  copy.replaceChildren(pageSize, ...pagesShowing(sheet, pages));

  // Browsers suggest the title of the page as the name of the file.
  printing = { copy, pageTitle: document.title };
  document.title = name;
  window.print();
}

// Not on "afterprint": some browsers send it before they have printed, or
// only once the next print has started.
function endPrinting(): void {
  if (printing !== null) {
    printing.copy.remove();
    document.title = printing.pageTitle;
    printing = null;
  }
}
