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
// 2. Maps scopes to the `--octc-syntax-*` tokens in `classify` below. Every
//    piece of syntax the compiler erases (annotations, signatures, aliases,
//    declarations, casts, macros) is painted Annotation Amber.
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
  | "token-annotation"
  | "token-annotation-punctuation";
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

// Contexts the compiler erases as a whole. Scope names are compared without
// the `.tynix` suffix.
const erasedContext =
  /^(?:meta\.(?:type-alias|declare|macro|signature|cast|type\.annotation|type\.(?:record|field|list|paren)|parameter\.typed)|source\.tynix-type)$/;

/**
 * Pick the paint for one token from its scope stack (outermost first).
 * `erasedName` says whether a signature's name is a declaration that
 * disappears (`name :: T;`) or the subject of an ascription that stays
 * (`(expr :: T)`); see `isDeclarationName`.
 */
export function classify(scopeStack: string[], erasedName = true): Paint {
  // A `tynix-type` block is a type from its first character.
  const scopes = scopeStack.map((s) =>
    s === "source.tynix-type" ? s : s.replace(/\.tynix$/, ""),
  );
  const inner = scopes[scopes.length - 1] ?? "";

  if (inner === "keyword.control.directive")
    return { color: "token-function", bold: true };
  if (scopes.some((s) => s.startsWith("comment.")))
    return { color: "token-comment", italic: true };

  // Macro calls expand away; their arguments stay ordinary code.
  if (
    inner === "entity.name.function.macro" ||
    inner === "punctuation.definition.macro"
  )
    return { color: "token-annotation" };

  const erasedAt = scopes.findIndex((s) => erasedContext.test(s));
  if (erasedAt >= 0) {
    const context = scopes[erasedAt];
    const nested = scopes.slice(erasedAt + 1);
    const typeNested = nested.some((s) => erasedContext.test(s));
    // `(x :: T)` and `{ x :: T, y ? d }`: the binder itself stays.
    if (context === "meta.parameter.typed" && !typeNested) {
      if (inner === "variable.parameter") return { color: "token-parameter" };
      if (inner === "keyword.operator.default")
        return { color: "token-punctuation" };
    }
    if (
      context === "meta.signature" &&
      !typeNested &&
      inner === "entity.name.function" &&
      !erasedName
    )
      return { color: "foreground" };
    if (inner === "support.type.primitive.gradual")
      return { color: "token-annotation", italic: true };
    // Literal types keep their quotes in the type colour.
    if (nested.some((s) => s.startsWith("string.")))
      return { color: "token-annotation" };
    if (
      inner.startsWith("punctuation.") ||
      inner === "keyword.operator.assignment"
    )
      return { color: "token-annotation-punctuation" };
    return { color: "token-annotation" };
  }

  // Value code: walk from the innermost scope outwards; the first scope with
  // a rule decides.
  for (let i = scopes.length - 1; i >= 0; i--) {
    const scope = scopes[i];
    if (scope === "meta.embedded.interpolation") return { color: "foreground" };
    if (scope.startsWith("punctuation.section.embedded"))
      return { color: "token-punctuation" };
    if (scope.startsWith("punctuation.definition.string"))
      return { color: "token-string" };
    if (scope.startsWith("constant.character.escape"))
      return { color: "token-string-expression" };
    if (scope.startsWith("string.")) return { color: "token-string" };
    if (
      scope.startsWith("constant.numeric") ||
      scope.startsWith("constant.language")
    )
      return { color: "token-constant" };
    if (
      scope === "entity.other.attribute-name" ||
      scope === "entity.name.function" ||
      scope === "variable.other.property" ||
      scope === "variable.language.builtins" ||
      scope === "support.function.builtin"
    )
      return { color: "token-constant" };
    if (scope === "variable.parameter") return { color: "token-parameter" };
    if (scope === "keyword.operator.or") return { color: "token-keyword" };
    if (
      scope.startsWith("keyword.operator") ||
      scope.startsWith("punctuation.") ||
      scope === "storage.type.function.arrow"
    )
      return { color: "token-punctuation" };
    if (scope.startsWith("keyword.") || scope === "storage.modifier.rec")
      return { color: "token-keyword" };
    if (scope.startsWith("variable.")) return { color: "foreground" };
  }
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
