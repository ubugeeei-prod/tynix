---
title: Brand
description: The tynix brand system, covering positioning, voice, name usage, logo, color, typography and code theme.
---

# Brand

This page is the source of truth for how tynix looks and sounds. The tokens on
this page are implemented in
[`docs/.vite/brand.ts`](https://github.com/ubugeeei-prod/tynix/blob/main/docs/.vite/brand.ts),
and the asset files live in
[`docs/public/brand/`](https://github.com/ubugeeei-prod/tynix/tree/main/docs/public/brand).
Change both together.

## Positioning

**Gradual types for Nix.** Add types where they help, keep the rest dynamic,
and ship plain `.nix` with zero runtime.

tynix is for people who already write Nix and are tired of finding attribute
typos at evaluation time. It takes the approach TypeScript took with
JavaScript: an optional, gradual, structural type layer with first-class editor
support, which compiles away completely.

| Aspect | Description |
| --- | --- |
| **Category** | gradual type system and toolchain for Nix |
| **Audience** | Nix users maintaining flakes, packages, modules and shared libraries |
| **Promise** | catch shape errors before evaluation, without changing what Nix runs |
| **Proof points** | erasure-only compiler, structural records, `.d.tynix` declarations, LSP, stable diagnostic codes |
| **Not** | a new Nix, a runtime contract system, or a replacement for the module system's option types |

### Taglines

- Headline: **Gradual types for Nix.**
- Supporting line: *Add types where they help, keep the rest dynamic, and ship
  plain `.nix` with zero runtime.*
- Short: **Type your Nix. Ship plain Nix.**

Use the headline with the supporting line on the home page, the README and the
OG image, and the headline alone in package descriptions and page titles. The
short one fits badges, social bios and slide footers. "TypeScript-like" is fine
as a comparison in body copy that explains the approach; it is not a tagline.

## Voice and tone

tynix speaks like a careful senior engineer reviewing your pull request:
precise, calm, and on your side.

- **Concrete over clever.** Show the code and the exact diagnostic. "Selecting
  `pkg.pname` from an unannotated parameter fails with `TC0009`" beats "tynix
  catches tricky bugs".
- **Honest about limits.** Say what is not supported yet and what to do
  instead. Mark upcoming features as upcoming.
- **Respect Nix.** tynix adds to Nix; it does not fix it. Never frame Nix as
  broken or tynix as a replacement.
- **Short sentences, active voice, second person.** "Annotate the parameter",
  not "the parameter should be annotated by the user".
- **No hype words.** Avoid "blazing", "magical", "revolutionary",
  "seamless". Measurable claims only.
- **Diagnostics are part of the voice.** Error messages state what was found and
  what was expected, in that order, with the code first:
  `[TC0013] type mismatch: 42 vs String`.

## Name usage

- The name is always lowercase **`tynix`**, including at the start of a
  sentence and in titles: "tynix checks records structurally."
- Never `TyNix`, `TYNIX`, `Ty-Nix` or `Tynix`. Not abbreviated, not pluralized.
- Pronounce it "tie-nix": **ty**ped **Nix**.
- In running text, use plain `tynix`. Use code formatting (`` `tynix` ``) only
  when you mean the command or the binary.
- File types are written with their dot: `.tynix`, `.d.tynix`, `.nix`.
- Nix is capitalized when you mean the language or package manager, as the Nix
  project does.

## Logo

The mark brings together the two languages tynix sits between:

- **Nix**: six lambdas interlock into a hexagonal ring, after the Nix lambda
  snowflake. They are woven, each lying over the next, so the ring has no
  start or end.
- **Haskell**: every stroke is cut flat, like the slanted bars of the Haskell
  logo, and the arms alternate Nix blues with Haskell purples.
- **tynix**: the ring holds `::`, the type annotation tynix shares with Haskell,
  drawn as two slanted bars in Annotation Amber, the color the docs use for
  type names.

The geometry lives in `scripts/generate-brand.ts`; edit it there and run
`vp run generate:brand` to regenerate every SVG and PNG below.

<div class="tx-logos">
<figure class="on-light"><img src="/brand/tynix-logo.svg" alt="tynix logo, color, for light backgrounds"><figcaption>tynix-logo.svg</figcaption></figure>
<figure class="on-dark"><img src="/brand/tynix-logo-dark.svg" alt="tynix logo, color, for dark backgrounds"><figcaption>tynix-logo-dark.svg</figcaption></figure>
<figure class="on-light"><img src="/brand/tynix-logo-mono.svg" alt="tynix logo, single color ink"><figcaption>tynix-logo-mono.svg</figcaption></figure>
<figure class="on-dark"><img src="/brand/tynix-logo-white.svg" alt="tynix logo, single color white"><figcaption>tynix-logo-white.svg</figcaption></figure>
<figure class="on-light"><img src="/brand/tynix-mark.svg" alt="tynix mark, color"><figcaption>tynix-mark.svg</figcaption></figure>
<figure class="on-dark"><img src="/brand/tynix-mark-dark.svg" alt="tynix mark, color, for dark backgrounds"><figcaption>tynix-mark-dark.svg</figcaption></figure>
<figure class="on-dark"><img src="/brand/tynix-mark-white.svg" alt="tynix mark, white"><figcaption>tynix-mark-white.svg</figcaption></figure>
<figure class="on-light"><img src="/brand/tynix-app-icon.svg" alt="tynix app icon"><figcaption>tynix-app-icon.svg</figcaption></figure>
</div>

| File | Use |
| --- | --- |
| `brand/tynix-logo.svg` | default lockup on light backgrounds |
| `brand/tynix-logo-dark.svg` | lockup on dark backgrounds |
| `brand/tynix-logo-mono.svg`, `brand/tynix-logo-white.svg` | one-color print, embossing, single-color UIs |
| `brand/tynix-mark.svg`, `brand/tynix-mark-dark.svg` | the mark alone on light / dark backgrounds |
| `brand/tynix-mark-mono.svg`, `brand/tynix-mark-white.svg` | one-color mark |
| `brand/tynix-app-icon.svg` | the mark on its ink tile: app icons, the docs header, the favicon |
| `brand/tynix-wordmark.svg` | the wordmark alone, where the mark already appears nearby |
| `brand/tynix-mark-512.png` | raster app icon for places that do not accept SVG |
| `favicon.svg`, `apple-touch-icon.png` | browser and home-screen icons |
| `og-image.png` (source `brand/og-image.svg`) | 1200 × 630 social preview |

Rules:

- Keep clear space around the logo of at least one stroke width on all
  sides. Do not place it on busy imagery.
- Minimum size: 16 px for the app icon, 24 px for the bare mark, 20 px tall
  for the lockup.
- Do not recolor, rotate, outline, add shadows to, or re-typeset the wordmark.
  The wordmark is drawn, not set in a font; use the files.
- On photos or saturated backgrounds, use the white one-color version.

## Color

tynix's colour is **Annotation Amber**, the colour of everything tynix adds to
Nix and the compiler erases. It is the only hue in the interface: type
annotations in code, the primary button, link underlines and text selection.
Everything else is ink and paper. Buttons, links and the current page are ink
on paper in light mode and paper on ink in dark mode, on neutral glass tiles.
Do not add a blue interface accent: blue is Nix's colour, not tynix's. The
mark keeps its own Nix blues and Haskell purples; they belong to the logo
files, not to the interface.

### Signal and status

<div class="tx-swatches">
<div class="tx-swatch"><i style="background:#F2B441"></i><b>Annotation Amber</b><code>#F2B441</code></div>
<div class="tx-swatch"><i style="background:#E3A12A"></i><b>Amber Hover</b><code>#E3A12A</code></div>
<div class="tx-swatch"><i style="background:#8A5A00"></i><b>Amber 700</b><code>#8A5A00</code></div>
<div class="tx-swatch"><i style="background:#276B54"></i><b>Sage (tip)</b><code>#276B54</code></div>
<div class="tx-swatch"><i style="background:#B0432C"></i><b>Ember (important)</b><code>#B0432C</code></div>
</div>

### Neutrals

<div class="tx-swatches">
<div class="tx-swatch"><i style="background:#0B0D11"></i><b>Ink 950</b><code>#0B0D11</code></div>
<div class="tx-swatch"><i style="background:#0E1117"></i><b>Ink 900 (code)</b><code>#0E1117</code></div>
<div class="tx-swatch"><i style="background:#141820"></i><b>Ink 850</b><code>#141820</code></div>
<div class="tx-swatch"><i style="background:#262C38"></i><b>Ink 700</b><code>#262C38</code></div>
<div class="tx-swatch"><i style="background:#545B69"></i><b>Slate 600</b><code>#545B69</code></div>
<div class="tx-swatch"><i style="background:#A3A9B5"></i><b>Slate 300</b><code>#A3A9B5</code></div>
<div class="tx-swatch"><i style="background:#D5DAE2"></i><b>Line</b><code>#D5DAE2</code></div>
<div class="tx-swatch"><i style="background:#F5F6F8"></i><b>Mist</b><code>#F5F6F8</code></div>
<div class="tx-swatch"><i style="background:#FFFFFF"></i><b>Paper</b><code>#FFFFFF</code></div>
</div>

### Theme tokens

| Token | Light | Dark |
| --- | --- | --- |
| `primary` | text `#0F1218` | text `#E7E9EE` |
| `primaryHover` | Ink 700 `#262C38` | Paper `#FFFFFF` |
| `background` | Paper `#FFFFFF` | Ink 950 `#0B0D11` |
| `backgroundAlt` | Mist `#F5F6F8` | Ink 850 `#141820` |
| `text` | `#0F1218` | `#E7E9EE` |
| `textMuted` | Slate 600 `#545B69` | Slate 300 `#A3A9B5` |
| `border` | Line `#D5DAE2` | Ink 700 `#262C38` |
| `codeBackground` | Ink 900 `#0E1117` | Ink 900 `#0E1117` |

### Glass

Surfaces are tiles. In light mode the page is plain white Paper with no tint
or gradient; tiles are white with a hairline edge and a soft shadow, and the
header frosts the content that scrolls under it. In dark mode the page is Ink
950 under three faint, desaturated fields of light (two grey, one sand) that
the dark glass refracts; the fields never form a visible shape.

| Token | Light | Dark | Use |
| --- | --- | --- | --- |
| `--tx-glass` | white 80% | `#181C24` 58% | header, sidebar, article, section index, home tiles |
| `--tx-glass-strong` | white | `#1C2029` 82% | search dialog, hovered tiles, phone drawer |
| `--tx-raised` | white | white 8.5% | diagram boxes, copy buttons |
| `--tx-well` | ink 4% | white 4.5% | anything grouped inside a tile: chapters, commands, callouts, tables |
| `--tx-edge` | ink 8% | white 7% | the 1 px edge on each tile |

Tiles float at a 12 px gap (8 px on phones) with a 10 px radius, inside one
centred frame at most 1480 px wide so the sidebar and section index stay
close to the article on wide displays. Wells and code
blocks inside them use 6 px, buttons and other controls 4 px. Keep corners
tight: no pills and no soft, bubbly rounding.

### Contrast

All text pairings meet WCAG 2.2 AA (4.5:1 for body text); most meet AAA.
Light values are measured on Paper, dark values on glass over Ink 950 (about
`#13161C`).

| Pair | Ratio |
| --- | --- |
| text `#0F1218` on Paper | 18.75:1 |
| Slate 600 on Paper | 6.82:1 |
| Ink 950 on Annotation Amber (primary button) | 10.54:1 |
| Amber 700 on Paper | 5.93:1 |
| `#E7E9EE` on dark glass | 14.91:1 |
| Slate 300 on dark glass | 7.68:1 |
| Annotation Amber on Ink 900 (code) | 10.24:1 |
| comment `#7A8292` on Ink 900 (code) | 4.89:1 |

Annotation Amber is for dark surfaces. On light surfaces, use Amber 700
`#8A5A00` for text.

## Typography

| Role | Typeface | Fallback stack |
| --- | --- | --- |
| Headings | IBM Plex Sans 500 to 600 | `system-ui`, -apple-system, Segoe UI, sans-serif |
| UI and prose | [IBM Plex Sans](https://fonts.google.com/specimen/IBM+Plex+Sans) 400, 500, 600, italic 400 | `system-ui`, -apple-system, Segoe UI, sans-serif |
| Code | [JetBrains Mono](https://fonts.google.com/specimen/JetBrains+Mono) 400, 500, 600 | `ui-monospace`, SF Mono, Menlo, Consolas, monospace |

Both typefaces are open source (SIL OFL) and served from Google Fonts.
Headings share the prose typeface, using weight and spacing to establish a
hierarchy. Body text is IBM Plex Sans 400 at 16 px with a 1.7 line height and
a measure of about 46 rem. Code is JetBrains Mono at 13 px without ligatures,
so `->` and `::` read exactly as typed. The wordmark is custom drawn.

## Code theme: tynix ink

Code blocks are always Ink 900 so the semantic colors work the same in both
site themes. In `tynix ink`, **type names are amber**. The rest of the type
layer is colored by role, as value code is: `type`, `forall` and `as` are
keywords, type variables are parameters, field names are attributes, and
`::`, `->` and `|` are punctuation. A signature reads as an annotation on the
binding it names, not as a block of one color.

| Token | Color |
| --- | --- |
| type names: `String`, `List`, `User`, effects such as `Trace` | Annotation Amber `#F2B441` |
| gradual types: `dynamic`, `unknown`, `any` | Annotation Amber, italic |
| type variables: `a` in `forall a. a -> a`, capture sets | `#D9B7C9`, italic |
| keywords: `let`, `in`, `if`, `with`, `rec`, `inherit`, `import`, `type`, `declare`, `forall`, `extends`, `infer`, `as` | `#8CB2FF` |
| strings, paths and literal string types | `#A6D6B8` |
| attribute and field names (bound, selected, declared), builtins, numbers, `true`, `false`, `null` | `#7FD0DC` |
| lambda parameters and formals | `#D9B7C9` |
| comments | `#7A8292`, italic |
| `# @tynix-ignore` / `# @tynix-expected` | `#E4E7ED`, semibold |
| operators and punctuation, including `::`, `->`, `\|` | `#7F8798` |
| plain text | `#D5D9E1` |

The colors are Ox Content theme tokens (`--octc-syntax-*`), so blocks the
built-in highlighter paints (bash, yaml, ts) use the same palette. `nix` blocks
are painted by the tynix grammar, so a `.tynix` file and the `.nix` it
compiles to are colored by the same rules.

```tynix
type Package = { pname :: String; version :: String; };

let
  # @tynix-ignore
  describe = (pkg :: Package): "${pkg.pname}-${pkg.version}";
  hello = { pname = "hello"; version = "2.12.1"; } as Package;
in describe hello
```

The docs use the same TextMate grammar as the VS Code extension,
[`editors/vscode/syntaxes/tynix.tmLanguage.json`](https://github.com/ubugeeei-prod/tynix/blob/main/editors/vscode/syntaxes/tynix.tmLanguage.json),
and [`docs/.vite/highlight.ts`](https://github.com/ubugeeei-prod/tynix/blob/main/docs/.vite/highlight.ts)
maps its scopes to these tokens after the site is built.

## Imagery and layout

- Build pages from tiles. The header, sidebar, article and section index are
  separate glass tiles floating at the same gap; the home page is a bento grid
  of them.
- Group with wells, spacing and type, never with rules. No divider lines
  between list items, table rows, sections or the footer, and no accent bars
  on the edge of callouts or the current page.
- Order is shown by position. Tutorial chapters, the sidebar, the
  previous / next tiles, headings and ordered lists carry no step numbers or
  numbered badges: an ordered list renders as one segmented stack of wells.
  Refer to a chapter, section or step by its name and link it, never by its
  position.
- Text and color carry meaning; icons and illustrations do not. Keep vector
  art to the mark and to diagrams that explain something, and keep diagram
  boxes as flat filled tiles without outlines.
- Diagrams use raised glass for plain stages, ink for "process", Amber for
  "type-level" and Sage for "output".
- Reserve the mark for identity and the syntax palette for code. Prefer real
  code and real diagnostics over illustrations.
