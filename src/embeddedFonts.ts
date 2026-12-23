import { asDataUrl } from "./photos.ts";

export interface FontUse {
  readonly families: string;
  readonly weight: string;
  readonly style: string;
}

/** The characters drawn in each font. */
export class FontsUsed {
  readonly #uses = new Map<string, FontUse & { characters: Set<number> }>();

  add({ families, weight, style }: FontUse, text: string): void {
    const key = [families, weight, style].join("|");
    const use = this.#uses.get(key) ?? {
      families,
      weight,
      style,
      characters: new Set<number>(),
    };
    for (const character of text) {
      use.characters.add(character.codePointAt(0) ?? 0);
    }
    this.#uses.set(key, use);
  }

  /** The page's own fonts among them, as CSS that needs no other files. */
  async embedded(): Promise<string> {
    const uses = [...this.#uses.values()];
    const faces = fontFacesOnPage().filter(({ style }) =>
      uses.some(
        (use) =>
          familyNames(use.families).includes(
            familyNames(style.getPropertyValue("font-family"))[0] ?? "",
          ) &&
          style.getPropertyValue("font-weight") === use.weight &&
          style.getPropertyValue("font-style") === use.style &&
          coversAnyOf(use.characters, style.getPropertyValue("unicode-range")),
      ),
    );
    return (await Promise.all(faces.map(withFontInside))).join("\n");
  }
}

interface FontFace {
  readonly style: CSSStyleDeclaration;
  readonly baseUrl: string;
}

function fontFacesOnPage(): FontFace[] {
  return [...document.styleSheets].flatMap((sheet) =>
    rulesOf(sheet)
      .filter((rule) => rule instanceof CSSFontFaceRule)
      .map(({ style }) => ({ style, baseUrl: sheet.href ?? document.baseURI })),
  );
}

// Style sheets from other sites, such as Google's, may not be read.
function rulesOf(sheet: CSSStyleSheet): CSSRule[] {
  try {
    return [...sheet.cssRules];
  } catch {
    return [];
  }
}

function familyNames(families: string): string[] {
  return families
    .split(",")
    .map((family) => family.trim().replace(/^["']|["']$/g, ""));
}

function coversAnyOf(characters: Set<number>, unicodeRange: string): boolean {
  if (unicodeRange === "") {
    return true;
  }
  const ranges = unicodeRange.split(",").map((range) => {
    const [first = "", last = first] = range
      .trim()
      .replace(/^U\+/i, "")
      .split("-");
    return { first: parseInt(first, 16), last: parseInt(last, 16) };
  });
  return [...characters].some((character) =>
    ranges.some(({ first, last }) => first <= character && character <= last),
  );
}

// Without the font, whatever opens the drawing falls back to a similar one.
async function withFontInside({ style, baseUrl }: FontFace): Promise<string> {
  const source = /url\("?([^")]+)"?\)/.exec(style.getPropertyValue("src"))?.[1];
  if (source === undefined) {
    return "";
  }
  try {
    const answer = await fetch(new URL(source, baseUrl));
    if (!answer.ok) {
      return "";
    }
    const descriptors = [
      "font-family",
      "font-weight",
      "font-style",
      "unicode-range",
    ]
      .map((name) => [name, style.getPropertyValue(name)] as const)
      .filter(([, value]) => value !== "")
      .map(([name, value]) => `${name}: ${value};`)
      .join(" ");
    return `@font-face { ${descriptors} src: url("${await asDataUrl(await answer.blob())}"); }`;
  } catch {
    return "";
  }
}
