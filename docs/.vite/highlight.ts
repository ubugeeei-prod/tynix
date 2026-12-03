// Code block post-processing for the built docs site.
//
// Ox Content 3 highlights fenced code with its native tree-sitter engine. That
// engine has no tynix grammar and no way to register one, so this pass runs
// over the generated HTML after the SSG step:
//
// 1. Highlights `tynix`, `d.tynix` and `nix` blocks with the TextMate grammar
//    the VS Code extension ships (editors/vscode/syntaxes, generated and
//    tested by editors/vscode/scripts/build-grammar.mjs), so the docs colour
//    code exactly as the editor scopes it. Nix goes through the same grammar
//    (tynix is a superset), so a `.tynix` block and the `.nix` it compiles to
//    are painted by the same rules. `tynix-type` blocks hold bare types such
//    as `Int -> Int` and start in the grammar's type context.
// 2. Maps scopes to the `--octc-syntax-*` tokens in `scopeRules` below. Type
//    names are Annotation Amber; the rest of the type syntax is coloured like
//    value code (keywords, parameters, punctuation).
// 3. Renders any other block the native engine declined (for example `ebnf`)
//    as plain foreground text so it still sits on the themed surface.
// 4. Wraps every block in a `.tx-code` frame with a filename/language bar and
//    a copy button (wired up by `themeJs` in brand.ts).
import { readdir, readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";
import {
  createHighlighterCore,
  type HighlighterCore,
  type ThemedTokenExplanation,
} from "@shikijs/core";
import { createJavaScriptRegexEngine } from "@shikijs/engine-javascript";
import tynixGrammar from "../../editors/vscode/syntaxes/tynix.tmLanguage.json" with { type: "json" };
import { processNavigation } from "./navigation.ts";

export type TokenVar =
  | "foreground"
  | "token-comment"
  | "token-keyword"
  | "token-string"
  | "token-string-expression"
  | "token-constant"
  | "token-function"
  | "token-parameter"
  | "token-punctuation"
  | "token-annotation";
export type Paint = { color: TokenVar; italic?: boolean; bold?: boolean };

// The same repository, entered at its `type` rule: for blocks that show a
// type on its own (`Int -> Int`, `{ name :: String; }`).
const typeGrammar = {
  ...tynixGrammar,
  name: "tynix-type",
  scopeName: "source.tynix-type",
  patterns: [{ include: "#comments" }, { include: "#type" }],
};

/** Fence languages this pass highlights itself, and the grammar for each. */
export const grammarFor: Record<string, string> = {
  tynix: "tynix",
  "d.tynix": "tynix",
  nix: "tynix",
  "tynix-type": "tynix-type",
};

let highlighter: Promise<HighlighterCore> | undefined;
function getHighlighter(): Promise<HighlighterCore> {
  highlighter ??= createHighlighterCore({
    themes: [{ name: "scopes", type: "dark", settings: [] }],
    langs: [tynixGrammar as never, typeGrammar as never],
    engine: createJavaScriptRegexEngine(),
  });
  return highlighter;
}

// Scope (without its `.tynix` suffix) to paint, tried from the innermost
// scope outwards. Type-level syntax gets the same structure as value code:
// type names are amber, type-level keywords are keywords, type variables
// are parameters, and `::`, `->`, `|` are punctuation.
const scopeRules: [RegExp, Paint][] = [
  [/^keyword\.control\.directive$/, { color: "token-function", bold: true }],
  [
    /^(?:comment|punctuation\.definition\.comment)\b/,
    { color: "token-comment", italic: true },
  ],
  [/^meta\.embedded\.interpolation$/, { color: "foreground" }],
  [/^punctuation\.section\.embedded/, { color: "token-punctuation" }],
  [/^constant\.character\.escape/, { color: "token-string-expression" }],
  [/^(?:string|punctuation\.definition\.string)\b/, { color: "token-string" }],
  // Types.
  [
    /^support\.type\.primitive\.gradual$/,
    { color: "token-annotation", italic: true },
  ],
  [
    /^(?:entity\.name\.type(?:\.alias)?|support\.type\.(?:primitive|builtin|effect|kind|fragment))$/,
    { color: "token-annotation" },
  ],
  [
    /^(?:entity\.name\.type\.parameter|variable\.other\.capture|variable\.other\.metavariable)$/,
    { color: "token-parameter", italic: true },
  ],
  [/^entity\.name\.function\.macro$/, { color: "token-function" }],
  [
    /^(?:storage\.type\.(?:type|macro)|storage\.modifier\.(?:opaque|declare|extends|rec)|keyword\.other\.forall|keyword\.operator\.expression\.infer|keyword\.control\.as|keyword\.operator\.or)$/,
    { color: "token-keyword" },
  ],
  [/^storage\.modifier\.linear$/, { color: "token-keyword" }],
  // Values.
  [/^(?:constant\.numeric|constant\.language)\b/, { color: "token-constant" }],
  [
    /^(?:entity\.other\.attribute-name|entity\.name\.function|variable\.other\.property|variable\.language\.builtins|support\.function\.builtin)$/,
    { color: "token-constant" },
  ],
  [/^variable\.parameter$/, { color: "token-parameter" }],
  [
    /^(?:keyword\.operator|punctuation|storage\.type\.function\.arrow)\b/,
    { color: "token-punctuation" },
  ],
  [/^keyword\./, { color: "token-keyword" }],
  [/^variable\./, { color: "foreground" }],
];

/**
 * Pick the paint for one token from its scope stack (outermost first).
 * `declaration` says whether a signature's name declares a binding
 * (`name :: T;`, painted like the binding) or is the subject of an
 * ascription (`(expr :: T)`, an ordinary variable); see `isDeclarationName`.
 */
export function classify(scopeStack: string[], declaration = true): Paint {
  const scopes = scopeStack.map((s) => s.replace(/\.tynix$/, ""));
  const inner = scopes[scopes.length - 1] ?? "";
  if (
    inner === "entity.name.function" &&
    scopes.includes("meta.signature") &&
    !declaration
  )
    return { color: "foreground" };
  for (let i = scopes.length - 1; i >= 0; i--)
    for (const [pattern, paint] of scopeRules)
      if (pattern.test(scopes[i])) return paint;
  return { color: "foreground" };
}

// A signature name is a declaration (erased with its line) when nothing but
// whitespace, `{`, `;` or `let` precedes it on the line; otherwise it is the
// subject of an ascription such as `(builtins.fromJSON text :: T)`.
const isDeclarationName = (before: string) =>
  /(?:^|[{;]|\blet)\s*$/.test(before);

const escapeHtml = (text: string) =>
  text
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
const decodeHtml = (html: string) =>
  html
    .replace(/<[^>]+>/g, "")
    .replace(/&lt;/g, "<")
    .replace(/&gt;/g, ">")
    .replace(/&quot;/g, '"')
    .replace(/&#39;|&#x27;/g, "'")
    .replace(/&amp;/g, "&");

const preStyle =
  "background-color:var(--octc-syntax-background);color:var(--octc-syntax-foreground)";

function span(text: string, paint: Paint): string {
  const styles = [`color:var(--octc-syntax-${paint.color})`];
  if (paint.italic) styles.push("font-style:italic");
  if (paint.bold) styles.push("font-weight:600");
  return `<span style="${styles.join(";")}">${escapeHtml(text)}</span>`;
}

// Line annotations (`{2,4-5}`, `// [!code ...]`) arrive as classes on
// per-line spans; keep them when a block is re-highlighted.
const lineClasses = (inner: string) =>
  inner
    .split("\n")
    .map(
      (line) => line.match(/^<span class="(line(?:\s[^"]*)?)"/)?.[1] ?? "line",
    );

/** Tokenize `code` with one of the grammars and paint each token. */
export async function highlightLines(
  code: string,
  lang: string,
): Promise<{ text: string; paint: Paint }[][]> {
  const hl = await getHighlighter();
  const { tokens } = hl.codeToTokens(code.replace(/\n$/, ""), {
    lang: grammarFor[lang] ?? "tynix",
    theme: "scopes",
    includeExplanation: "scopeName",
  });
  return tokens.map((line) => {
    const out: { text: string; paint: Paint }[] = [];
    let before = "";
    for (const token of line) {
      for (const part of (token.explanation ??
        []) as ThemedTokenExplanation[]) {
        const scopes = part.scopes.map((s) => s.scopeName);
        const paint = classify(scopes, isDeclarationName(before));
        const last = out[out.length - 1];
        if (
          last &&
          last.paint.color === paint.color &&
          last.paint.italic === paint.italic &&
          last.paint.bold === paint.bold
        )
          last.text += part.content;
        else out.push({ text: part.content, paint });
        before += part.content;
      }
    }
    return out;
  });
}

// Small languages the native engine gets wrong or skips. Each rule is a
// sticky regex tried in order at the current position.
type Rule = [RegExp, Paint | ((match: RegExpExecArray) => Paint)];
const rulesFor: Record<string, Rule[]> = {
  // docs/grammar.md: `name = alternative | "literal" ( group )* -- comment`
  ebnf: [
    [/--.*/y, { color: "token-comment", italic: true }],
    [/"[^"]*"|'[^']*'/y, { color: "token-string" }],
    [/<[^>\n]+>/y, { color: "token-string-expression" }],
    [/(?<=^\s*)[A-Za-z_][A-Za-z0-9_]*(?=\s*=)/my, { color: "token-constant" }],
    [/[A-Za-z_][A-Za-z0-9_]*/y, { color: "foreground" }],
    [/\.\.\.|[=|*+?()[\]{}]/y, { color: "token-punctuation" }],
  ],
  // The native engine paints keys like values and leaves `{ } [ ] , :`
  // unstyled; keys read as keys here, as they do in YAML.
  json: [
    [/"(?:[^"\\]|\\.)*"(?=\s*:)/y, { color: "token-constant" }],
    [/"(?:[^"\\]|\\.)*"/y, { color: "token-string" }],
    [
      /-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?|\b(?:true|false|null)\b/y,
      { color: "token-constant" },
    ],
    [/[{}[\],:]/y, { color: "token-punctuation" }],
  ],
  lua: [
    [/--.*/y, { color: "token-comment", italic: true }],
    [/"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*'/y, { color: "token-string" }],
    [
      /\b(?:and|break|do|else|elseif|end|for|function|goto|if|in|local|not|or|repeat|return|then|until|while)\b/y,
      { color: "token-keyword" },
    ],
    [/\b(?:nil|true|false)\b|\b\d+(?:\.\d+)?\b/y, { color: "token-constant" }],
    [/[A-Za-z_][A-Za-z0-9_]*(?=\s*=(?!=))/y, { color: "token-constant" }],
    [/[A-Za-z_][A-Za-z0-9_]*(?=\s*\()/y, { color: "token-function" }],
    [/[A-Za-z_][A-Za-z0-9_]*/y, { color: "foreground" }],
    [/[=.,;:(){}[\]+\-*/<>~#]+/y, { color: "token-punctuation" }],
  ],
};

/** Tokenize one line with a small rule table (see `rulesFor`). */
export function ruleLine(
  line: string,
  rules: Rule[],
): { text: string; paint: Paint }[] {
  const out: { text: string; paint: Paint }[] = [];
  let i = 0;
  let plain = "";
  const flush = () => {
    if (plain) out.push({ text: plain, paint: { color: "foreground" } });
    plain = "";
  };
  while (i < line.length) {
    let matched = false;
    for (const [pattern, paint] of rules) {
      pattern.lastIndex = i;
      const m = pattern.exec(line);
      if (!m || m[0] === "") continue;
      flush();
      out.push({
        text: m[0],
        paint: typeof paint === "function" ? paint(m) : paint,
      });
      i += m[0].length;
      matched = true;
      break;
    }
    if (!matched) plain += line[i++];
  }
  flush();
  return out;
}

async function highlight(
  code: string,
  lang: string,
  classesByLine: string[],
): Promise<string> {
  return paintLines(await highlightLines(code, lang), classesByLine);
}

const paintLines = (
  lines: { text: string; paint: Paint }[][],
  classesByLine: string[],
) =>
  lines
    .map(
      (line, i) =>
        `<span class="${classesByLine[i] ?? "line"}">${line.map((t) => span(t.text, t.paint)).join("")}</span>`,
    )
    .join("\n");

const plainLines = (code: string, classesByLine: string[]) =>
  code
    .replace(/\n$/, "")
    .split("\n")
    .map(
      (line, i) =>
        `<span class="${classesByLine[i] ?? "line"}">${line ? span(line, { color: "foreground" }) : ""}</span>`,
    )
    .join("\n");

const attr = (attrs: string, name: string) =>
  attrs.match(new RegExp(`\\s${name}="([^"]*)"`))?.[1];
const classes = (attrs: string) =>
  (attr(attrs, "class") ?? "").split(/\s+/).filter(Boolean);
const langLabels: Record<string, string> = {
  "d.tynix": "tynix",
  "tynix-type": "tynix",
  text: "",
  plaintext: "",
  sh: "shell",
  bash: "shell",
};

function frame(pre: string, preAttrs: string, lang: string): string {
  const title = attr(preAttrs, "data-code-title");
  const label = langLabels[lang] ?? lang;
  const copy =
    '<button type="button" class="tx-copy" aria-label="Copy code"><span>Copy</span></button>';
  const bar = title
    ? `<div class="tx-code__bar"><span class="tx-code__title">${title}</span>${label ? `<span class="tx-code__lang">${label}</span>` : ""}${copy}</div>`
    : `<div class="tx-code__float">${label ? `<span class="tx-code__lang">${label}</span>` : ""}${copy}</div>`;
  return `<div class="tx-code${title ? " tx-code--titled" : ""}" data-lang="${lang}">${bar}${pre}</div>`;
}

const PRE = /<pre(\s[^>]*)?>\s*<code(\s[^>]*)?>([\s\S]*?)<\/code>\s*<\/pre>/g;

/** Rewrite every code block in one HTML page. */
export async function processCodeBlocks(html: string): Promise<string> {
  const jobs: Promise<string>[] = [];
  const matches = [...html.matchAll(PRE)];
  for (const match of matches) {
    jobs.push(
      (async () => {
        const [whole, preAttrs = "", codeAttrs = "", inner] = match;
        const codeClasses = classes(codeAttrs);
        const lang =
          attr(preAttrs, "data-language") ??
          codeClasses.find((c) => c.startsWith("language-"))?.slice(9) ??
          "text";
        // The frame renders the title, so drop Ox Content's own title strip.
        const preClasses = classes(preAttrs).filter(
          (c) => c !== "ox-code-block--with-title",
        );
        let body = inner;
        // Re-highlight our own languages even when the native engine already
        // did (it knows Nix), so Nix and tynix share one set of rules.
        if (
          lang in grammarFor ||
          lang in rulesFor ||
          !preClasses.includes("ox-highlight")
        ) {
          const code = decodeHtml(inner);
          const perLine = lineClasses(inner);
          body =
            lang in grammarFor
              ? await highlight(code, lang, perLine)
              : lang in rulesFor
                ? paintLines(
                    code
                      .replace(/\n$/, "")
                      .split("\n")
                      .map((line) => ruleLine(line, rulesFor[lang])),
                    perLine,
                  )
                : plainLines(code, perLine);
          if (!preClasses.includes("ox-highlight"))
            preClasses.unshift("ox-highlight", "css-variables");
        }
        // The native engine leaves an empty line for the fence's final newline.
        body = body.replace(/\n?<span class="line"><\/span>\s*$/, "");
        const keptAttrs = preAttrs
          .replace(
            /\s(class|style|tabindex|data-language|data-code-title)="[^"]*"/g,
            "",
          )
          .trim();
        const pre =
          `<pre class="${preClasses.join(" ")}" style="${preStyle}" tabindex="0" data-language="${lang}"${keptAttrs ? ` ${keptAttrs}` : ""}>` +
          `<code class="language-${lang}" data-language="${lang}">${body}</code></pre>`;
        return frame(pre, preAttrs, lang);
      })(),
    );
  }
  const replaced = await Promise.all(jobs);
  let index = 0;
  return html.replace(PRE, () => replaced[index++]);
}

async function* htmlFiles(dir: string): AsyncGenerator<string> {
  for (const entry of await readdir(dir, { withFileTypes: true })) {
    const path = join(dir, entry.name);
    if (entry.isDirectory()) yield* htmlFiles(path);
    else if (entry.name.endsWith(".html")) yield path;
  }
}

/** Post-process every generated page under `outDir`. */
export async function processSite(outDir: string): Promise<number> {
  let count = 0;
  for await (const file of htmlFiles(outDir)) {
    const html = await readFile(file, "utf8");
    const next = processNavigation(await processCodeBlocks(html));
    if (next !== html) {
      await writeFile(file, next);
      count++;
    }
  }
  return count;
}
