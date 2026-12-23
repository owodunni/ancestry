// Draws a part of the page as an SVG of plain shapes, text and images, which
// drawing programs open too, unlike an SVG with HTML inside. It reads what
// the browser has laid out, so any chart style looks as it does on the page.
// It knows only the CSS that the chart uses.

import { FontsUsed } from "./embeddedFonts.ts";
import { asDataUrl } from "./photos.ts";
import { textLines, truncationOf, type Truncation } from "./textLines.ts";

const svgNamespace = "http://www.w3.org/2000/svg";

interface Box {
  readonly left: number;
  readonly top: number;
  readonly right: number;
  readonly bottom: number;
}

/** Top left, top right, bottom right, bottom left. */
type Radii = readonly [number, number, number, number];

interface Drawing {
  readonly origin: { readonly x: number; readonly y: number };
  readonly fonts: FontsUsed;
  readonly photos: ReadonlyMap<Element, string>;
}

export async function drawAsSvg(
  picture: HTMLElement,
  title: string,
): Promise<string> {
  await document.fonts.ready;
  const { left, top, width, height } = picture.getBoundingClientRect();
  const drawing: Drawing = {
    origin: { x: left, y: top },
    fonts: new FontsUsed(),
    photos: await photosIn(picture),
  };
  const svg = shape("svg", {
    width,
    height,
    viewBox: `0 0 ${String(width)} ${String(height)}`,
  });
  const titleElement = shape("title", {});
  titleElement.textContent = title;
  const drawn = drawElement(picture, null, drawing);
  const fontFaces = shape("style", {});
  fontFaces.textContent = await drawing.fonts.embedded();
  svg.append(titleElement, fontFaces, ...drawn);
  return new XMLSerializer().serializeToString(svg);
}

function shape(
  name: string,
  attributes: Record<string, string | number>,
): SVGElement {
  const element = document.createElementNS(svgNamespace, name);
  for (const [attribute, value] of Object.entries(attributes)) {
    element.setAttribute(attribute, String(value));
  }
  return element;
}

async function photosIn(picture: HTMLElement): Promise<Map<Element, string>> {
  const embedded = await Promise.all(
    [...picture.querySelectorAll("img")].map(
      async (image) => [image, await embeddedPhoto(image.src)] as const,
    ),
  );
  return new Map(embedded);
}

// A photo on a site that does not let others read it stays a link.
async function embeddedPhoto(url: string): Promise<string> {
  if (url.startsWith("data:")) {
    return url;
  }
  try {
    const answer = await fetch(url);
    return answer.ok ? await asDataUrl(await answer.blob()) : url;
  } catch {
    return url;
  }
}

function drawElement(
  element: Element,
  outerTruncation: Truncation | null,
  drawing: Drawing,
): SVGElement[] {
  const style = getComputedStyle(element);
  if (style.display === "none" || element.classList.contains("sr-only")) {
    return [];
  }
  const box = boxOf(element, drawing);
  if (element instanceof SVGSVGElement) {
    return [copyOfSvg(element, box)];
  }
  const photo = drawing.photos.get(element);
  if (photo !== undefined) {
    return drawPhoto(photo, box, style);
  }
  const truncation = truncationOf(element, style) ?? outerTruncation;
  const inside = inPaintingOrder(element).flatMap((node) =>
    node instanceof Text
      ? drawText(node, style, truncation, drawing)
      : drawElement(node, truncation, drawing),
  );
  return [...drawBox(box, style), ...inside];
}

function boxOf(element: Element, { origin }: Drawing): Box {
  const { left, top, right, bottom } = element.getBoundingClientRect();
  return {
    left: left - origin.x,
    top: top - origin.y,
    right: right - origin.x,
    bottom: bottom - origin.y,
  };
}

function inPaintingOrder(parent: Element): (Element | Text)[] {
  const level = (node: Element | Text): number =>
    node instanceof Text ? 0 : Number(getComputedStyle(node).zIndex) || 0;
  return [...parent.childNodes]
    .filter((node) => node instanceof Element || node instanceof Text)
    .map((node) => ({ node, level: level(node) }))
    .sort((a, b) => a.level - b.level)
    .map(({ node }) => node);
}

function copyOfSvg(original: SVGSVGElement, box: Box): SVGElement {
  const copy = shape("svg", {
    x: box.left,
    y: box.top,
    width: box.right - box.left,
    height: box.bottom - box.top,
    viewBox: original.getAttribute("viewBox") ?? "",
  });
  for (const part of original.children) {
    const partCopy = document.createElementNS(svgNamespace, part.tagName);
    for (const name of ["d", "cx", "cy", "r"]) {
      const value = part.getAttribute(name);
      if (value !== null) {
        partCopy.setAttribute(name, value);
      }
    }
    const style = getComputedStyle(part);
    for (const name of ["fill", "stroke", "stroke-width", "stroke-linejoin"]) {
      partCopy.setAttribute(name, style.getPropertyValue(name));
    }
    copy.append(partCopy);
  }
  return copy;
}

let clipCount = 0;

function drawPhoto(
  href: string,
  box: Box,
  style: CSSStyleDeclaration,
): SVGElement[] {
  clipCount += 1;
  const id = `photo-${String(clipCount)}`;
  const outline = outlineOf(box, radiiOf(style, box));
  const clip = shape("clipPath", { id });
  clip.append(shape("path", { d: outline }));
  return [
    shape("path", { d: outline, fill: style.backgroundColor }),
    clip,
    shape("image", {
      href,
      x: box.left,
      y: box.top,
      width: box.right - box.left,
      height: box.bottom - box.top,
      preserveAspectRatio: "xMidYMid slice",
      "clip-path": `url(#${id})`,
    }),
  ];
}

function drawText(
  text: Text,
  style: CSSStyleDeclaration,
  truncation: Truncation | null,
  { origin, fonts }: Drawing,
): SVGElement[] {
  return textLines(text, style, truncation).map((line) => {
    fonts.add(
      {
        families: style.fontFamily,
        weight: style.fontWeight,
        style: style.fontStyle,
      },
      line.text,
    );
    const element = shape("text", {
      x: line.left - origin.x,
      y: line.baseline - origin.y,
      fill: style.color,
      "font-family": style.fontFamily,
      "font-size": style.fontSize,
      "font-weight": style.fontWeight,
      "font-style": style.fontStyle,
      ...(style.fontVariantNumeric !== "normal" && {
        style: `font-variant-numeric: ${style.fontVariantNumeric}`,
      }),
    });
    element.textContent = line.text;
    return element;
  });
}

function drawBox(box: Box, style: CSSStyleDeclaration): SVGElement[] {
  const radii = radiiOf(style, box);
  const shadows = shadowsOf(style);
  const border = parseFloat(style.borderBottomWidth) || 0;
  const insideBorder = resized(
    box,
    -border,
    -(parseFloat(style.borderTopWidth) || 0),
  );
  const innerRadii = radii.map((radius) =>
    Math.max(0, radius - border),
  ) as unknown as Radii;

  return [
    ...shadows
      // A soft shadow is left out: few drawing programs show one.
      .filter(({ inset, blur }) => !inset && blur === 0)
      .map((shadow) =>
        shape("path", {
          d: outlineOf(
            moved(resized(box, shadow.spread, shadow.spread), shadow),
            radii,
          ),
          fill: shadow.colour,
        }),
      ),
    ...(isSeen(style.backgroundColor)
      ? [
          shape("path", {
            d: outlineOf(box, radii),
            fill: style.backgroundColor,
          }),
        ]
      : []),
    ...shadows
      .filter(({ inset }) => inset)
      .map((shadow) => {
        const hole = overlap(
          moved(resized(insideBorder, -shadow.spread, -shadow.spread), shadow),
          insideBorder,
        );
        return shape("path", {
          d: `${outlineOf(insideBorder, innerRadii)} ${outlineOf(hole, [0, 0, 0, 0])}`,
          "fill-rule": "evenodd",
          fill: shadow.colour,
        });
      }),
    ...(border > 0 && isSeen(style.borderBottomColor)
      ? [drawBorder(box, radii, border, style)]
      : []),
  ];
}

/** All sides alike, or none at the top. */
function drawBorder(
  box: Box,
  radii: Radii,
  width: number,
  style: CSSStyleDeclaration,
): SVGElement {
  const topIsOpen = parseFloat(style.borderTopWidth) === 0;
  const middle = resized(box, -width / 2, topIsOpen ? 0 : -width / 2);
  const line = topIsOpen
    ? { ...middle, bottom: box.bottom - width / 2 }
    : middle;
  return shape("path", {
    d: topIsOpen ? outlineBelow(line, radii) : outlineOf(line, radii),
    fill: "none",
    stroke: style.borderBottomColor,
    "stroke-width": width,
    ...(style.borderBottomStyle === "dashed" && {
      "stroke-dasharray": `${String(3 * width)} ${String(2 * width)}`,
    }),
  });
}

function isSeen(colour: string): boolean {
  return colour !== "transparent" && !colour.endsWith(", 0)");
}

interface Shadow {
  readonly colour: string;
  readonly x: number;
  readonly y: number;
  readonly blur: number;
  readonly spread: number;
  readonly inset: boolean;
}

/** The last one first, as each is painted over the ones after it. */
function shadowsOf(style: CSSStyleDeclaration): Shadow[] {
  return [
    ...style.boxShadow.matchAll(
      /(\w+\([^)]*\)) (\S+)px (\S+)px (\S+)px ([^\s,]+)px( inset)?/g,
    ),
  ]
    .map(([, colour = "", x, y, blur, spread, inset]) => ({
      colour,
      x: Number(x),
      y: Number(y),
      blur: Number(blur),
      spread: Number(spread),
      inset: inset !== undefined,
    }))
    .reverse();
}

function resized(box: Box, sideways: number, upAndDown: number): Box {
  return {
    left: box.left - sideways,
    top: box.top - upAndDown,
    right: box.right + sideways,
    bottom: box.bottom + upAndDown,
  };
}

function moved(box: Box, by: { x: number; y: number }): Box {
  return {
    left: box.left + by.x,
    top: box.top + by.y,
    right: box.right + by.x,
    bottom: box.bottom + by.y,
  };
}

function overlap(a: Box, b: Box): Box {
  return {
    left: Math.max(a.left, b.left),
    top: Math.max(a.top, b.top),
    right: Math.min(a.right, b.right),
    bottom: Math.min(a.bottom, b.bottom),
  };
}

function radiiOf(style: CSSStyleDeclaration, box: Box): Radii {
  const largest = Math.min(box.right - box.left, box.bottom - box.top) / 2;
  const radius = (value: string): number =>
    Math.min(largest, parseFloat(value) || 0);
  return [
    radius(style.borderTopLeftRadius),
    radius(style.borderTopRightRadius),
    radius(style.borderBottomRightRadius),
    radius(style.borderBottomLeftRadius),
  ];
}

function path(...steps: (string | number)[]): string {
  return steps.join(" ");
}

function outlineOf(
  { left, top, right, bottom }: Box,
  [topLeft, topRight, bottomRight, bottomLeft]: Radii,
): string {
  return path(
    ...["M", left + topLeft, top, "H", right - topRight],
    ...["A", topRight, topRight, 0, 0, 1, right, top + topRight],
    ...["V", bottom - bottomRight],
    ...["A", bottomRight, bottomRight, 0, 0, 1, right - bottomRight, bottom],
    ...["H", left + bottomLeft],
    ...["A", bottomLeft, bottomLeft, 0, 0, 1, left, bottom - bottomLeft],
    ...["V", top + topLeft],
    ...["A", topLeft, topLeft, 0, 0, 1, left + topLeft, top, "Z"],
  );
}

function outlineBelow(
  { left, top, right, bottom }: Box,
  [, , bottomRight, bottomLeft]: Radii,
): string {
  return path(
    ...["M", left, top, "V", bottom - bottomLeft],
    ...["A", bottomLeft, bottomLeft, 0, 0, 0, left + bottomLeft, bottom],
    ...["H", right - bottomRight],
    ...["A", bottomRight, bottomRight, 0, 0, 0, right, bottom - bottomRight],
    ...["V", top],
  );
}
