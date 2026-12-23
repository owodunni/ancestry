export interface TextLine {
  readonly text: string;
  readonly left: number;
  readonly baseline: number;
}

/** Where text that does not fit is cut off, with an ellipsis. */
export interface Truncation {
  readonly right: number;
  readonly bottom: number;
  readonly cutsLines: boolean;
  readonly cutsWithinLine: boolean;
  ellipsisDrawn: boolean;
}

export function truncationOf(
  element: Element,
  style: CSSStyleDeclaration,
): Truncation | null {
  const clamps = !["", "none"].includes(style.webkitLineClamp);
  if (!clamps && style.textOverflow !== "ellipsis") {
    return null;
  }
  const { right, bottom } = element.getBoundingClientRect();
  return {
    right:
      right -
      (parseFloat(style.borderRightWidth) || 0) -
      (parseFloat(style.paddingRight) || 0),
    bottom,
    cutsLines: clamps && element.scrollHeight > element.clientHeight + 1,
    cutsWithinLine: element.scrollWidth > element.clientWidth,
    ellipsisDrawn: false,
  };
}

interface MeasuredLine {
  text: string;
  left: number;
  right: number;
  readonly top: number;
  readonly height: number;
}

const measuring = document.createElement("canvas").getContext("2d");

export function textLines(
  node: Text,
  style: CSSStyleDeclaration,
  truncation: Truncation | null,
): TextLine[] {
  if (measuring === null || node.data.trim() === "") {
    return [];
  }
  measuring.font = `${style.fontStyle} ${style.fontWeight} ${style.fontSize} ${style.fontFamily}`;
  const ascent = measuring.measureText("x").fontBoundingBoxAscent;
  const ellipsisWidth = measuring.measureText("…").width;

  const lines: MeasuredLine[] = [];
  let cutAt: DOMRect | null = null;
  for (const { character, rect } of charactersOf(node)) {
    if (truncation !== null && isCut(rect, truncation, ellipsisWidth)) {
      cutAt ??= rect;
    } else {
      addToLines(lines, character, rect);
    }
  }

  const drawn = lines.map(({ text, left, top }) => ({
    text: text.trimEnd(),
    left,
    baseline: top + ascent,
  }));
  if (truncation !== null && cutAt !== null && !truncation.ellipsisDrawn) {
    truncation.ellipsisDrawn = true;
    const last = lines.at(-1);
    drawn.push({
      text: "…",
      left: last?.right ?? truncation.right - ellipsisWidth,
      baseline: (last?.top ?? cutAt.top) + ascent,
    });
  }
  return drawn;
}

function* charactersOf(
  node: Text,
): Generator<{ character: string; rect: DOMRect }> {
  const range = document.createRange();
  let start = 0;
  for (const character of node.data) {
    range.setStart(node, start);
    start += character.length;
    range.setEnd(node, start);
    const rect = range.getClientRects()[0];
    // Spaces that the browser collapsed take no room.
    if (rect !== undefined && (rect.width > 0 || character.trim() !== "")) {
      yield { character, rect };
    }
  }
}

function isCut(
  rect: DOMRect,
  { right, bottom, cutsLines, cutsWithinLine }: Truncation,
  ellipsisWidth: number,
): boolean {
  const isHidden = cutsLines && rect.top + rect.height / 2 > bottom;
  const isOnLastLine = cutsLines && rect.bottom + rect.height / 2 > bottom;
  return (
    isHidden ||
    ((cutsWithinLine || isOnLastLine) && rect.right > right - ellipsisWidth)
  );
}

function addToLines(
  lines: MeasuredLine[],
  character: string,
  { left, right, top, height }: DOMRect,
): void {
  const line = lines.at(-1);
  const isSpace = character.trim() === "";
  if (line !== undefined && Math.abs(line.top - top) < height / 2) {
    // Line breaks in the text are drawn as spaces; other control characters
    // are not allowed in XML.
    line.text += character.replace(/\p{Cc}/u, " ");
    if (!isSpace) {
      line.left = Math.min(line.left, left);
      line.right = Math.max(line.right, right);
    }
  } else if (!isSpace) {
    lines.push({
      text: character.replace(/\p{Cc}/u, ""),
      left,
      right,
      top,
      height,
    });
  }
}
