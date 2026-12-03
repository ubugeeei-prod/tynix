import assert from "node:assert/strict";
import { test } from "node:test";
import { highlightLines, processCodeBlocks, ruleLine } from "./highlight.ts";

// Paint of the first token whose text is exactly `text`.
async function paintOf(code: string, text: string, lang = "tynix", nth = 0) {
  const tokens = (await highlightLines(code, lang))
    .flat()
    .flatMap((t) =>
      // highlightLines merges neighbours with the same paint; split on spaces
      // so a test can name one word.
      t.text.split(/(\s+)/u).map((part) => ({ text: part, paint: t.paint })),
    )
    .filter((t) => t.text === text);
  assert.ok(tokens[nth], `${JSON.stringify(text)} not found in ${code}`);
  return tokens[nth].paint.color;
}

test("type syntax is coloured by role, with type names in amber", async () => {
  const src = `type User a = { name :: String; tag :: a; };
let
  greet :: forall a. User a -> String;
  greet = (user :: User Int): user.name;
in greet { name = "Ada"; }`;
  assert.equal(await paintOf(src, "type"), "token-keyword");
  assert.equal(await paintOf(src, "User"), "token-annotation");
  assert.equal(await paintOf(src, "String"), "token-annotation");
  assert.equal(await paintOf(src, "a"), "token-parameter");
  assert.equal(await paintOf(src, "name"), "token-constant");
  assert.equal(await paintOf(src, "::"), "token-punctuation");
  assert.equal(await paintOf(src, "forall"), "token-keyword");
  assert.equal(await paintOf(src, "->"), "token-punctuation");
  // A signature names the binding it declares: both read alike.
  assert.equal(await paintOf(src, "greet"), "token-constant");
  assert.equal(await paintOf(src, "greet", "tynix", 1), "token-constant");
  assert.equal(await paintOf(src, "user"), "token-parameter");
  assert.equal(await paintOf(src, "let"), "token-keyword");
  assert.equal(await paintOf(src, '"Ada"'), "token-string");
});

test("typed lambda formals keep the body as ordinary code", async () => {
  const src = '{ port :: Int, host ? "localhost" }: { inherit port; b = 2; }';
  assert.equal(await paintOf(src, "port"), "token-parameter");
  assert.equal(await paintOf(src, "Int"), "token-annotation");
  assert.equal(await paintOf(src, "host"), "token-parameter");
  assert.equal(await paintOf(src, "b"), "token-constant");
  assert.equal(await paintOf(src, "2"), "token-constant");
});

test("the subject of an ascription stays a value", async () => {
  const src = "(builtins.fromJSON text :: { port :: Int; })";
  assert.equal(await paintOf(src, "text"), "foreground");
  assert.equal(await paintOf(src, "Int"), "token-annotation");
});

test("tynix-type blocks start in the type context", async () => {
  const src = 'forall a. a -> Vec 3 Int | "x"';
  const paints = {
    forall: "token-keyword",
    a: "token-parameter",
    Vec: "token-annotation",
    Int: "token-annotation",
    "3": "token-constant",
    '"x"': "token-string",
  };
  for (const [word, color] of Object.entries(paints))
    assert.equal(await paintOf(src, word, "tynix-type"), color, word);
  assert.equal(
    await paintOf("Get { a :: Int; } # Int", "#", "tynix-type"),
    "token-comment",
  );
});

test("Nix uses the same rules as tynix", async () => {
  const src = "{ inputs, ... }: { x = -3; y = inputs.self; z = cfg.${key}; }";
  assert.equal(await paintOf(src, "inputs", "nix"), "token-parameter");
  assert.equal(await paintOf(src, "3", "nix"), "token-constant");
  assert.equal(await paintOf(src, "self", "nix"), "token-constant");
  assert.equal(await paintOf(src, "key", "nix"), "foreground");
});

test("macro calls expand away but their arguments stay code", async () => {
  const src = 'enum!(red, "x")';
  assert.equal(await paintOf(src, "enum"), "token-function");
  assert.equal(await paintOf(src, '"x"'), "token-string");
});

test("small languages use their rule tables", () => {
  const ebnf = ruleLine('alias = "type" name* -- note', [
    [/--.*/y, { color: "token-comment" }],
    [/"[^"]*"/y, { color: "token-string" }],
  ]);
  assert.deepEqual(
    ebnf.map((t) => t.paint.color),
    ["foreground", "token-string", "foreground", "token-comment"],
  );
});

test("every block is framed and fully highlighted", async () => {
  const html = await processCodeBlocks(
    '<pre><code class="language-json">{ "a": 1 }</code></pre>' +
      '<pre data-language="tynix-type"><code>Int -&gt; Int</code></pre>',
  );
  assert.ok(html.includes("token-constant"), html);
  assert.ok(html.includes('data-lang="json"'), html);
  assert.ok(html.includes('<span class="tx-code__lang">tynix</span>'), html);
  assert.ok(
    html.includes('color:var(--octc-syntax-token-annotation)">Int</span>'),
    html,
  );
});
