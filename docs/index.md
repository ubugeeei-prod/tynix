---
layout: entry
title: Gradual types for Nix
description: Add types where they help, keep the rest dynamic, and ship plain .nix with zero runtime. tynix is a gradual, structural type system for Nix.
---

<div class="tx-home">
<section class="tx-bento">
<div class="tx-tile tx-span-7 tx-hero">
<div>
<h1>Gradual types for Nix.</h1>
<p class="tx-hero__lede">Add types where they help, keep the rest dynamic, and ship plain <code>.nix</code> with zero runtime.</p>
</div>
<p class="tx-actions"><a class="tx-button tx-button--primary" href="./tutorial/index.md">Start the tutorial</a><a class="tx-button" href="./language-reference.md">Language reference</a></p>
</div>
<div class="tx-tile tx-span-5 tx-install">
<h2>Install tynix</h2>
<div class="tx-install__cmd"><span class="tx-install__label">Shell installer</span><code>curl -fsSL https://tynix.dev/install.sh | sh</code><button type="button" class="tx-copy" data-copy="curl -fsSL https://tynix.dev/install.sh | sh" aria-label="Copy the installer command"><span>Copy</span></button></div>
<div class="tx-install__cmd"><span class="tx-install__label">Nix flake</span><code>nix profile install github:ubugeeei-prod/tynix</code><button type="button" class="tx-copy" data-copy="nix profile install github:ubugeeei-prod/tynix" aria-label="Copy the nix profile command"><span>Copy</span></button></div>
<p class="tx-install__help">See <a href="./tutorial/install.md">installation</a> for supported platforms and verification.</p>
</div>
<div class="tx-tile tx-example">
<div class="tx-example__panes">
<div>

```tynix [greet.tynix]
type User = { name :: String; admin :: Bool; };

let
  greet :: User -> String;
  greet = (user :: User):
    if user.admin
    then "Welcome back, ${user.name}."
    else "Hello, ${user.name}!";
in greet { name = "Ada"; admin = true; }
```

</div>
<div>

```nix [greet.nix]
let
  greet = user: if user.admin
  then "Welcome back, ${user.name}."
  else "Hello, ${user.name}!";
in greet {
  name = "Ada";
  admin = true;
}
```

</div>
</div>
<p class="tx-example__caption">Types appear in amber. <code>tynix compile</code> checks the annotations and erases them, leaving ordinary Nix. A misspelling such as <code>user.nmae</code> produces <code>[TC0009] missing field `nmae`</code>.</p>
</div>
</section>

<section class="tx-group">
<header class="tx-group__head"><h2>The type system</h2><p>Nix syntax and evaluation, with a type layer you can adopt one file at a time.</p></header>
<div class="tx-bento">
<a class="tx-tile tx-span-6" href="./tutorial/attrsets.md"><h3>Structural records</h3><p>Compare attribute sets by shape. Use width subtyping, literal types and unions, with diagnostics that name the field.</p></a>
<a class="tx-tile tx-span-6" href="./tutorial/gradual.md"><h3>Gradual typing</h3><p>Choose <code>dynamic</code>, <code>unknown</code> or <code>any</code> at an untyped boundary. Add annotations as the surrounding code becomes known.</p></a>
<a class="tx-tile tx-span-6" href="./tutorial/declarations.md"><h3>Existing .nix files</h3><p>Describe modules with <code>.d.tynix</code> declarations without rewriting their implementation.</p></a>
<a class="tx-tile tx-span-6" href="./reference/advanced-types.md"><h3>Advanced types</h3><p>Higher-rank and higher-kinded types, effect rows, linear arrows, dependent and opaque types, and hygienic typed macros.</p></a>
</div>
</section>

<section class="tx-group">
<header class="tx-group__head"><h2>Working with a project</h2><p>One toolchain for the command line, your editor and CI.</p></header>
<div class="tx-bento">
<div class="tx-tile tx-span-7">
<h3>Command line</h3>
<ul class="tx-wells">
<li><code>tynix init</code><span>Create the project configuration.</span></li>
<li><code>tynix check-project</code><span>Check sources and report diagnostics.</span></li>
<li><code>tynix build</code><span>Emit plain <code>.nix</code> and type declarations.</span></li>
<li><code>tynix ide install</code><span>Set up the language server.</span></li>
</ul>
</div>
<div class="tx-tile tx-span-5">
<h3>Editors and CI</h3>
<p>The language server provides hover, inlay hints and diagnostics in VS Code, Cursor, VSCodium, Zed, Neovim and Helix. The same checker gates pull requests.</p>
<p class="tx-actions"><a class="tx-button" href="./editors.md">Editor support</a><a class="tx-button" href="./tutorial/ci.md">Run the checker in CI</a></p>
</div>
</div>
</section>

<section class="tx-group">
<header class="tx-group__head"><h2>Documentation</h2></header>
<div class="tx-bento">
<a class="tx-tile tx-span-4" href="./tutorial/index.md"><h3>Tutorial</h3><p>Install the tools, annotate a first file, and work through a checked flake.</p></a>
<a class="tx-tile tx-span-4" href="./language-reference.md"><h3>Language reference</h3><p>Look up syntax, annotations, declarations and type-system behavior.</p></a>
<a class="tx-tile tx-span-4" href="./support-matrix.md"><h3>Support matrix</h3><p>Check supported features and current limitations before adopting tynix.</p></a>
</div>
</section>
</div>
