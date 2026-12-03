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

test("everything the compiler erases is painted as an annotation", async () => {
  const src = `type User = { name :: String; };
let
  greet :: User -> String;
  greet = (user :: User): user.name;
in greet { name = "Ada"; }`;
  assert.equal(await paintOf(src, "type"), "token-annotation");
  assert.equal(await paintOf(src, "User"), "token-annotation");
  // The signature line disappears, its name included.
  assert.equal(await paintOf(src, "greet"), "token-annotation");
  // The binding stays: its name is an attribute, the binder a parameter.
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
  assert.equal(await paintOf(src, "port"), "token-annotation");
});

test("tynix-type blocks start in the type context", async () => {
  for (const word of ["forall", "a", "Int", "Vec", "3"])
    assert.equal(
      await paintOf("forall a. a -> Vec 3 Int", word, "tynix-type"),
      "token-annotation",
    );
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
  assert.equal(await paintOf(src, "enum!"), "token-annotation");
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
    html.includes('color:var(--octc-syntax-token-annotation)">Int -&gt; Int'),
    html,
  );
});
