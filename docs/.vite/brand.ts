// tynix brand tokens for the docs site.
//
// This file is the executable half of docs/brand.md: the palette, type
// stacks, code tokens, and the CSS layer on top of the Ox Content default
// theme. Keep the two in sync — if a value changes here, update the tables in
// brand.md in the same commit.

export const palette = {
  // The interface has no hue of its own: buttons, links and the current
  // page are ink on paper (paper on ink in dark mode). Amber is the only
  // colour, and it marks what tynix adds: annotations, link underlines,
  // selection.
  amber: "#F2B441",
  amberHover: "#E3A12A",
  amber700: "#8A5A00",
  // Status hues for callouts only.
  sage: "#276B54",
  sageLight: "#7FD1B5",
  ember: "#B0432C",
  emberLight: "#F2A08C",
  // Neutrals. Ink 900 is every code surface in both schemes.
  ink950: "#0B0D11",
  ink900: "#0E1117",
  ink850: "#141820",
  ink800: "#1A1F29",
  ink700: "#262C38",
  slate600: "#545B69",
  slate400: "#7A8292",
  slate300: "#A3A9B5",
  paper: "#FFFFFF",
  mist: "#F5F6F8",
  line: "#D5DAE2",
  text: "#0F1218",
  textDark: "#E7E9EE",
} as const;

// Dark mode only: faint fields of light behind the glass, so the dark tiles
// have something to refract. Light mode is plain paper.
const ambient = {
  dark: [
    "rgba(120, 128, 145, 0.14)",
    "rgba(242, 180, 65, 0.08)",
    "rgba(120, 128, 145, 0.1)",
  ],
};

export const fonts = {
  sans: '"IBM Plex Sans", ui-sans-serif, system-ui, -apple-system, "Segoe UI", sans-serif',
  mono: '"JetBrains Mono", ui-monospace, "SF Mono", Menlo, Consolas, monospace',
};

export const googleFontsHref =
  "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:ital,wght@0,400;0,500;0,600;1,400&family=JetBrains+Mono:wght@400;500;600&display=swap";

// Code tokens. Ox Content's native highlighter and the tynix pass in
// highlight.ts both paint with `var(--octc-syntax-*)`, so this one table is
// the whole code theme ("tynix ink"). Code surfaces stay ink in both colour
// schemes so the annotation amber always reads the same.
export const codeTokens = {
  "syntax-background": palette.ink900,
  "syntax-foreground": "#D5D9E1",
  "syntax-token-comment": palette.slate400,
  "syntax-token-keyword": "#8CB2FF",
  "syntax-token-string": "#A6D6B8",
  "syntax-token-string-expression": "#C9D3E6",
  "syntax-token-constant": "#7FD0DC",
  "syntax-token-function": "#E4E7ED",
  "syntax-token-parameter": "#D9B7C9",
  "syntax-token-punctuation": "#7F8798",
  "syntax-token-annotation": palette.amber,
  // Punctuation inside erased syntax (`;`, braces, `=` of an alias): amber,
  // stepped back so the type names carry the line.
  "syntax-token-annotation-punctuation": "#A8874F",
};

export const themeColors = {
  light: {
    primary: palette.text,
    primaryHover: palette.ink700,
    background: palette.paper,
    backgroundAlt: palette.mist,
    text: palette.text,
    textMuted: palette.slate600,
    border: palette.line,
    codeBackground: palette.ink900,
    codeText: codeTokens["syntax-foreground"],
  },
  dark: {
    primary: palette.textDark,
    primaryHover: palette.paper,
    background: palette.ink950,
    backgroundAlt: palette.ink850,
    text: palette.textDark,
    textMuted: palette.slate300,
    border: palette.ink700,
    codeBackground: palette.ink900,
    codeText: codeTokens["syntax-foreground"],
  },
};

const tagline = "Gradual types for Nix";

export const headHtml = [
  '<link rel="icon" href="/favicon.svg" type="image/svg+xml">',
  '<link rel="apple-touch-icon" href="/apple-touch-icon.png">',
  `<meta name="theme-color" content="${palette.paper}" media="(prefers-color-scheme: light)">`,
  `<meta name="theme-color" content="${palette.ink950}" media="(prefers-color-scheme: dark)">`,
  '<meta property="og:site_name" content="tynix">',
  '<meta property="og:image:width" content="1200">',
  '<meta property="og:image:height" content="630">',
  `<meta property="og:image:alt" content="tynix: ${tagline}. Add types where they help and ship plain .nix with zero runtime.">`,
  '<link rel="preconnect" href="https://fonts.googleapis.com">',
  '<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>',
  `<link rel="stylesheet" href="${googleFontsHref}">`,
].join("\n");

// Copy buttons for code blocks (framed by highlight.ts) and the install tile.
export const themeJs = String.raw`
document.addEventListener("click", async (event) => {
  const button = event.target instanceof Element ? event.target.closest(".tx-copy") : null;
  if (!button) return;
  const source = button.dataset.copy ?? button.closest(".tx-code")?.querySelector("pre code")?.textContent ?? "";
  try {
    await navigator.clipboard.writeText(source.replace(/\n$/, ""));
    button.classList.add("is-copied");
    const label = button.querySelector("span");
    if (label) label.textContent = "Copied";
    setTimeout(() => {
      button.classList.remove("is-copied");
      if (label) label.textContent = "Copy";
    }, 1600);
  } catch {
    // Clipboard access can be denied; the code stays selectable.
  }
});
`;

const fields = (colors: string[]) =>
  [
    `radial-gradient(60rem 42rem at 6% -12%, ${colors[0]}, transparent 70%)`,
    `radial-gradient(52rem 38rem at 104% 4%, ${colors[1]}, transparent 70%)`,
    `radial-gradient(64rem 46rem at 64% 112%, ${colors[2]}, transparent 70%)`,
  ].join(",\n    ");

const darkVars = String.raw`
  --octc-surface-noise-image: none;
  --tx-ambient: ${fields(ambient.dark)};
  --tx-glass: rgba(24, 28, 36, 0.58);
  --tx-glass-strong: rgba(28, 32, 41, 0.82);
  --tx-raised: rgba(255, 255, 255, 0.085);
  --tx-well: rgba(255, 255, 255, 0.045);
  --tx-well-hover: rgba(255, 255, 255, 0.075);
  --tx-edge: rgba(255, 255, 255, 0.07);
  --tx-shadow:
    0 1px 0 rgba(255, 255, 255, 0.03) inset,
    0 18px 44px -20px rgba(0, 0, 0, 0.7);
  --tx-amber-text: ${palette.amber};
  --tx-important: ${palette.emberLight};
  --octc-color-on-primary: ${palette.ink950};
  --octc-color-tip: ${palette.sageLight};
  --octc-color-warning: ${palette.amber};
`;

// The css tag enables Prettier's embedded CSS formatter; String.raw preserves
// literal escapes in selectors and generated content.
const css = String.raw;

// CSS layered on top of the Ox Content default theme.
//
// Layout model: a plain page (paper in light mode, faint fields of light in
// dark mode), and everything on it is a frosted tile floating at a fixed gap — the header, the sidebar, the article,
// the section index. Tiles never draw rules between their contents; grouping
// comes from nested wells, spacing and type.
export const themeCss = css`
  :root {
    --tx-gap: 12px;
    --tx-radius: 10px;
    --tx-radius-md: 6px;
    --tx-radius-sm: 4px;
    --tx-ambient: none;
    --tx-glass: rgba(255, 255, 255, 0.8);
    --tx-glass-strong: #ffffff;
    --tx-raised: #ffffff;
    --tx-well: rgba(15, 18, 24, 0.04);
    --tx-well-hover: rgba(15, 18, 24, 0.07);
    --tx-edge: rgba(15, 18, 24, 0.08);
    --tx-shadow:
      0 1px 2px rgba(15, 18, 24, 0.04), 0 8px 24px -14px rgba(15, 18, 24, 0.14);
    --tx-blur: blur(22px) saturate(160%);
    --tx-amber: ${palette.amber};
    --tx-amber-text: ${palette.amber700};
    --tx-important: ${palette.ember};
    /* Everything sits in one centred frame, so a wide display does not push
       the sidebar and section index out to its edges. */
    --tx-frame: 1480px;
    --tx-inset: max(var(--tx-gap), calc((100vw - var(--tx-frame)) / 2));
    --octc-header-height: calc(56px + var(--tx-gap));
    --octc-toc-width: 14rem;
    --octc-toc-gap: var(--tx-gap);
    --octc-color-on-primary: #ffffff;
    --octc-surface-noise-image: none;
    --octc-color-tip: ${palette.sage};
    --octc-color-warning: ${palette.amber700};
  }
  [data-theme="dark"] {
    ${darkVars}
  }
  @media (prefers-color-scheme: dark) {
    :root:not([data-theme="light"]) {
      ${darkVars}
    }
  }

  html {
    scroll-padding-top: calc(var(--octc-header-height) + 1.5rem);
  }
  body {
    font-size: 16px;
    line-height: 1.7;
    -webkit-font-smoothing: antialiased;
    text-rendering: optimizeLegibility;
    background-image: none;
  }
  body::before {
    content: "";
    position: fixed;
    inset: 0;
    z-index: -1;
    pointer-events: none;
    background: var(--tx-ambient);
  }
  ::selection {
    background: color-mix(in srgb, var(--tx-amber) 38%, transparent);
  }
  :focus-visible {
    outline: 2px solid var(--octc-color-primary);
    outline-offset: 2px;
  }

  /* ---------- Glass tiles ---------- */
  .header,
  .sidebar,
  .tx-toc,
  .search-modal,
  .mobile-footer,
  .tx-tile {
    background: var(--tx-glass);
    -webkit-backdrop-filter: var(--tx-blur);
    backdrop-filter: var(--tx-blur);
    border: 1px solid var(--tx-edge);
    box-shadow: var(--tx-shadow);
  }
  /* The article is long; a translucent fill reads the same over the soft
     field without the cost of blurring the whole page behind it. */
  .main > .content {
    background: var(--tx-glass);
    border: 1px solid var(--tx-edge);
    box-shadow: var(--tx-shadow);
  }

  /* ---------- Header ---------- */
  .header {
    top: var(--tx-gap);
    left: var(--tx-inset);
    right: var(--tx-inset);
    height: 56px;
    padding: 0 0.75rem 0 1rem;
    border-radius: var(--tx-radius);
  }
  .header-title {
    font-size: 1.2rem;
    font-weight: 600;
    letter-spacing: -0.02em;
    gap: 0.6rem;
  }
  .header-logo {
    width: 28px;
    height: 28px;
  }
  .header-actions {
    gap: 0.35rem;
  }
  .search-button {
    border-radius: var(--tx-radius-sm) !important;
    border: 0 !important;
    background: var(--tx-well) !important;
    box-shadow: none !important;
  }
  .search-button:hover {
    background: var(--tx-well-hover) !important;
  }
  .search-button kbd {
    border: 0 !important;
    background: transparent !important;
  }
  .theme-toggle,
  .header-actions > a {
    border-radius: var(--tx-radius-sm);
  }

  /* ---------- Search ---------- */
  .search-modal {
    background: var(--tx-glass-strong);
    border-radius: var(--tx-radius);
  }
  .search-header,
  .search-footer {
    border-color: transparent !important;
  }
  .search-result {
    border-radius: var(--tx-radius-sm);
  }

  /* ---------- Sidebar ---------- */
  .sidebar {
    border-radius: var(--tx-radius);
    padding: 1.25rem 0.75rem 1.5rem;
    scrollbar-color: var(--tx-well-hover) transparent;
  }
  .sidebar nav {
    gap: 1.4rem;
  }
  .nav-title {
    font-size: 0.75rem;
    font-weight: 600;
    letter-spacing: 0.02em;
    text-transform: none;
    color: var(--octc-color-text-muted);
    padding: 0 0.625rem;
    margin-bottom: 0.3rem;
  }
  .nav-list {
    gap: 2px;
  }
  .nav-link {
    padding: 0.34rem 0.625rem;
    border-radius: var(--tx-radius-sm);
    font-size: 0.875rem;
    line-height: 1.45;
    color: var(--octc-color-text);
    border: 0;
  }
  .nav-link.active,
  .nav-link.active:hover {
    background: var(--tx-well-hover) !important;
    color: var(--octc-color-text) !important;
    font-weight: 600;
  }
  @media (any-hover: hover) and (any-pointer: fine) {
    .nav-link:hover {
      background: var(--tx-well);
      color: var(--octc-color-text);
    }
  }

  /* ---------- Page frame (desktop) ---------- */
  .main {
    padding: var(--tx-gap);
  }
  .main > .content {
    max-width: none;
    margin: 0;
    padding: 3rem 3.5rem 2.5rem;
    border-radius: var(--tx-radius);
  }
  @media (min-width: 960px) {
    .sidebar {
      top: calc(var(--octc-header-height) + var(--tx-gap));
      left: var(--tx-inset);
      bottom: var(--tx-gap);
      width: var(--octc-sidebar-width);
    }
    .main {
      margin-left: calc(var(--tx-inset) + var(--octc-sidebar-width));
      padding-right: var(--tx-inset);
    }
  }

  /* ---------- Content typography ---------- */
  .content h1,
  .content h2,
  .content h3,
  .content h4 {
    font-weight: 600;
    color: var(--octc-color-text);
  }
  .content h1 {
    font-size: clamp(2rem, 3.5vw, 2.6rem);
    line-height: 1.15;
    letter-spacing: -0.03em;
    margin: 0 0 1.25rem;
  }
  .content h1 + p {
    font-size: 1.125rem;
    color: var(--octc-color-text-muted);
    line-height: 1.65;
  }
  .content h2 {
    font-size: 1.5rem;
    line-height: 1.3;
    letter-spacing: -0.02em;
    margin-top: 3rem;
    padding-bottom: 0;
    border: 0;
  }
  .content h3 {
    font-size: 1.2rem;
    letter-spacing: -0.015em;
    margin-top: 2.25rem;
  }
  .content h4 {
    font-size: 1rem;
  }
  .content p,
  .content li {
    text-wrap: pretty;
  }
  .content li::marker {
    color: var(--octc-color-text-muted);
  }
  .content a {
    color: var(--octc-color-text);
    text-decoration: underline;
    text-decoration-thickness: 2px;
    text-underline-offset: 0.22em;
    text-decoration-color: var(--tx-amber);
    transition: text-decoration-color 140ms ease;
  }
  .content a:hover {
    text-decoration-color: currentColor;
  }
  .content strong {
    font-weight: 600;
    color: var(--octc-color-text);
  }
  /* A thematic break is a pause, not a rule. */
  .content hr {
    border: 0;
    height: 0;
    margin: 3rem 0;
  }

  .content :not(pre) > code {
    font-family: var(--octc-font-mono);
    font-size: 0.86em;
    padding: 0.14em 0.4em;
    border-radius: 3px;
    border: 0;
    background: var(--tx-well);
    color: var(--octc-color-text);
  }
  .content a > code {
    color: inherit;
  }

  /* ---------- Code blocks (framed by highlight.ts) ---------- */
  .content pre,
  .tx-code pre {
    background: var(--octc-syntax-background) !important;
    border: 0;
    border-radius: 0;
    margin: 0;
    font-family: var(--octc-font-mono);
    padding: 1.1rem 1.25rem;
    scrollbar-width: thin;
    scrollbar-color: ${palette.ink700} transparent;
  }
  .content pre code,
  .tx-code pre code {
    font-family: var(--octc-font-mono);
    font-size: 0.8125rem;
    line-height: 1.7;
    font-variant-ligatures: none;
  }
  .tx-code {
    position: relative;
    margin: 1.5rem 0;
    border-radius: var(--tx-radius-md);
    border: 0;
    background: var(--octc-syntax-background);
    box-shadow: 0 10px 30px -18px rgba(5, 7, 10, 0.55);
    overflow: hidden;
  }
  .tx-code__bar {
    display: flex;
    align-items: center;
    gap: 0.6rem;
    min-height: 2.6rem;
    padding: 0 0.5rem 0 1.25rem;
    background: rgba(255, 255, 255, 0.035);
    font-family: var(--octc-font-mono);
    font-size: 0.75rem;
  }
  .tx-code__title {
    color: ${palette.textDark};
    font-weight: 500;
    overflow: hidden;
    text-overflow: ellipsis;
    white-space: nowrap;
  }
  .tx-code__lang {
    color: ${palette.slate400};
    margin-left: auto;
  }
  .tx-code__float {
    position: absolute;
    top: 0.5rem;
    right: 0.5rem;
    display: flex;
    align-items: center;
    gap: 0.5rem;
    font-family: var(--octc-font-mono);
    font-size: 0.72rem;
    z-index: 1;
  }
  .tx-code__float .tx-code__lang {
    opacity: 0;
    transition: opacity 120ms ease;
  }
  .tx-code:hover .tx-code__float .tx-code__lang {
    opacity: 1;
  }
  .tx-copy {
    display: inline-flex;
    align-items: center;
    min-height: 1.9rem;
    padding: 0 0.75rem;
    border-radius: var(--tx-radius-sm);
    border: 0;
    background: rgba(255, 255, 255, 0.07);
    color: ${palette.slate300};
    font: 500 0.72rem/1 var(--octc-font-sans);
    letter-spacing: 0.01em;
    cursor: pointer;
    transition:
      background-color 120ms ease,
      color 120ms ease,
      opacity 120ms ease;
  }
  .tx-copy:hover {
    background: rgba(255, 255, 255, 0.13);
    color: #ffffff;
  }
  .tx-copy.is-copied {
    color: ${palette.sageLight};
  }
  .tx-code__float .tx-copy {
    opacity: 0;
  }
  .tx-code:hover .tx-code__float .tx-copy,
  .tx-code__float .tx-copy:focus-visible {
    opacity: 1;
  }
  @media (hover: none) {
    .tx-code__float .tx-copy {
      opacity: 1;
    }
  }
  /* Single-line blocks are short: keep the copy button from covering text. */
  .tx-code:not(.tx-code--titled) pre {
    padding-right: 5.5rem;
  }
  .content pre.ox-code-block .line {
    display: block;
    width: auto;
  }
  /* Blank lines are empty block spans; give them a line box. */
  .content pre.ox-code-block code:has(> .line) > .line:empty::before {
    content: "\200b";
  }

  /* ---------- Callouts: tinted wells ---------- */
  .content blockquote {
    border: 0;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
    padding: 1rem 1.25rem;
    margin: 1.5rem 0;
  }
  .content blockquote.ox-callout {
    border: 0;
    border-radius: var(--tx-radius-md);
    background: color-mix(in srgb, var(--octc-callout-accent) 9%, transparent);
    background-image: none;
    padding: 1rem 1.25rem;
  }
  .content blockquote.ox-callout.ox-callout--important {
    --octc-callout-accent: var(--tx-important);
  }
  .content blockquote.ox-callout.ox-callout--warning {
    --octc-callout-accent: var(--tx-amber-text);
  }
  .content .ox-callout-title {
    font-size: 0.8rem;
    font-weight: 600;
    letter-spacing: 0.01em;
    text-transform: none;
    margin-bottom: 0.3rem;
  }
  .content .ox-callout-title svg {
    display: none;
  }
  .content blockquote > :last-child {
    margin-bottom: 0;
  }

  /* ---------- Tables: banded, never ruled ---------- */
  .content table {
    border: 0;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
    font-size: 0.875rem;
    line-height: 1.55;
  }
  .content th,
  .content td {
    border: 0 !important;
    padding: 0.6rem 0.95rem;
    vertical-align: top;
  }
  .content th {
    background: transparent;
    font-size: 0.78rem;
    font-weight: 600;
    color: var(--octc-color-text-muted);
    white-space: nowrap;
  }
  .content tbody tr:nth-child(odd) > td {
    background: var(--tx-well);
  }
  .content td > code:first-child:last-child,
  .content td > a:first-child:last-child > code {
    white-space: nowrap;
  }

  /* ---------- Section index and footer ---------- */
  .toc {
    border: 0;
  }
  .tx-toc {
    padding: 1.25rem 1rem;
    border-radius: var(--tx-radius);
  }
  .tx-toc ul,
  .tx-page-index ul {
    list-style: none;
    padding: 0;
    margin: 0;
  }
  .tx-toc li {
    margin: 0;
  }
  .tx-toc a {
    display: block;
    padding: 0.3rem 0.6rem;
    border-radius: var(--tx-radius-sm);
    color: var(--octc-color-text-muted);
    font-size: 0.8125rem;
    line-height: 1.45;
  }
  .tx-toc a:hover,
  .tx-toc a:focus-visible {
    background: var(--tx-well);
    color: var(--octc-color-text);
    text-decoration: none;
  }
  .tx-page-index {
    margin: 1.75rem 0;
    padding: 0 1rem;
    border: 0;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
  }
  .tx-page-index summary {
    min-height: 2.75rem;
    padding: 0.7rem 0;
    cursor: pointer;
    color: var(--octc-color-text-muted);
    font-size: 0.875rem;
    font-weight: 500;
  }
  .tx-page-index[open] {
    padding-bottom: 0.75rem;
  }
  .tx-page-index li {
    margin: 0.4rem 0;
    font-size: 0.875rem;
  }
  @media (min-width: 1280px) {
    .tx-toc {
      display: block;
      top: calc(var(--octc-header-height) + var(--tx-gap));
      right: var(--tx-inset);
      bottom: auto;
      max-height: calc(100vh - var(--octc-header-height) - 2 * var(--tx-gap));
      width: var(--octc-toc-width);
    }
    .main.main--with-toc {
      padding-right: calc(
        var(--tx-inset) + var(--octc-toc-width) + var(--tx-gap)
      );
    }
    .tx-page-index {
      display: none;
    }
  }
  .toc-title {
    text-transform: none;
    letter-spacing: 0.02em;
    font-size: 0.75rem;
    font-weight: 600;
    color: var(--octc-color-text-muted);
    padding: 0 0.6rem;
    margin-bottom: 0.4rem;
  }
  .toc-link {
    border: 0;
  }
  .site-footer {
    border: 0;
    margin-top: 1.5rem;
    padding: 1.5rem 1rem 1rem;
  }
  .footer-message {
    font-weight: 600;
    color: var(--octc-color-text);
  }

  /* ---------- Phones and tablets ---------- */
  @media (max-width: 959px) {
    .sidebar-panel {
      border: 1px solid var(--tx-edge) !important;
      border-radius: var(--tx-radius) !important;
      background: var(--tx-glass-strong) !important;
      -webkit-backdrop-filter: var(--tx-blur);
      backdrop-filter: var(--tx-blur);
    }
    .sidebar-panel .sidebar {
      background: transparent !important;
      border: 0 !important;
      box-shadow: none !important;
      -webkit-backdrop-filter: none;
      backdrop-filter: none;
    }
  }
  @media (max-width: 768px) {
    :root {
      --tx-gap: 8px;
    }
    .sidebar {
      background: var(--tx-glass-strong);
      border-radius: var(--tx-radius);
    }
    .mobile-footer {
      left: var(--tx-gap);
      right: var(--tx-gap);
      bottom: var(--tx-gap);
      border-radius: var(--tx-radius-md);
    }
    .main {
      padding: var(--tx-gap) var(--tx-gap)
        calc(var(--octc-mobile-footer-height) + 2rem);
    }
    .main > .content {
      padding: 1.75rem 1.25rem 1.5rem;
      border-radius: var(--tx-radius);
    }
    .content h1 {
      font-size: 2rem;
    }
    .content h2 {
      font-size: 1.4rem;
      margin-top: 2.5rem;
    }
    .content td {
      white-space: normal;
      min-width: 7.5rem;
    }
    .content td:first-child {
      min-width: 0;
    }
    .tx-copy {
      min-height: 2.75rem;
      padding-inline: 0.9rem;
    }
  }

  /* ---------- Ordered lists: a stack of wells ----------
     Sequences read top to bottom, so they need no counters. Each item is a
     segment of one rounded stack; the empty string marker keeps list
     semantics that list-style: none drops in some screen readers. */
  .content ol:not(.tx-chapters > ol) {
    list-style-type: "";
    display: grid;
    gap: 3px;
    padding: 0;
    margin: 1.25rem 0 1.5rem;
  }
  .content ol:not(.tx-chapters > ol) > li {
    margin: 0;
    padding: 0.7rem 1.05rem;
    border-radius: 2px;
    background: var(--tx-well);
    line-height: 1.6;
  }
  .content ol:not(.tx-chapters > ol) > li:first-child {
    border-top-left-radius: var(--tx-radius-md);
    border-top-right-radius: var(--tx-radius-md);
  }
  .content ol:not(.tx-chapters > ol) > li:last-child {
    border-bottom-left-radius: var(--tx-radius-md);
    border-bottom-right-radius: var(--tx-radius-md);
  }
  .content ol:not(.tx-chapters > ol) > li > p {
    margin: 0;
  }
  .content ol:not(.tx-chapters > ol) > li > :is(ul, ol) {
    margin: 0.4rem 0 0;
  }
  .content ol:not(.tx-chapters > ol) > li > .tx-code {
    margin: 0.75rem 0 0.25rem;
  }

  /* ---------- Docs content helpers ---------- */

  /* Chapter tiles. The source is an ordered list; order is reading order,
     so it needs no visible numbers. The first link stretches over the tile. */
  .tx-chapters > ol,
  .tx-chapters > ul {
    list-style: none;
    padding: 0;
    margin: 1.25rem 0 1.5rem;
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(15rem, 1fr));
    gap: 0.6rem;
  }
  .tx-chapters li {
    position: relative;
    margin: 0;
    padding: 0.9rem 1.05rem 1rem;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
    color: var(--octc-color-text-muted);
    font-size: 0.875rem;
    line-height: 1.55;
    transition: background-color 140ms ease;
  }
  .tx-chapters li:hover {
    background: var(--tx-well-hover);
  }
  .tx-chapters li > p {
    margin: 0;
  }
  .content .tx-chapters li > a:first-child,
  .content .tx-chapters li > p > a:first-child {
    display: block;
    margin-bottom: 0.2rem;
    color: var(--octc-color-text);
    font-size: 0.95rem;
    font-weight: 600;
    text-decoration: none;
  }
  .tx-chapters li > a:first-child::after,
  .tx-chapters li > p > a:first-child::after {
    content: "";
    position: absolute;
    inset: 0;
    border-radius: inherit;
  }
  .content .tx-chapters li:hover > a:first-child,
  .content .tx-chapters li:hover > p > a:first-child {
    color: var(--octc-color-primary);
  }

  /* Previous / next tiles. navigation.ts turns the arrows in the Markdown
     links into these classes and labels. */
  .tx-pager {
    margin-top: 3rem;
  }
  .tx-pager > p {
    display: grid;
    grid-template-columns: repeat(2, minmax(0, 1fr));
    gap: 0.6rem;
    margin: 0;
  }
  .content .tx-pager a {
    display: block;
    padding: 0.9rem 1.15rem 1rem;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
    color: var(--octc-color-text);
    font-weight: 600;
    text-decoration: none;
    transition: background-color 140ms ease;
  }
  .content .tx-pager a:hover {
    background: var(--tx-well-hover);
    color: var(--octc-color-primary);
  }
  .tx-pager__label {
    display: block;
    margin-bottom: 0.1rem;
    color: var(--octc-color-text-muted);
    font-size: 0.75rem;
    font-weight: 500;
  }
  .content .tx-pager .tx-pager__next {
    grid-column: 2;
    text-align: right;
  }

  figure.tx-diagram {
    margin: 1.75rem 0;
    padding: 1.5rem;
    border: 0;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
    overflow-x: auto;
  }
  figure.tx-diagram svg {
    display: block;
    width: 100%;
    height: auto;
    min-width: 560px;
    color: var(--octc-color-text);
    font-family: var(--octc-font-sans);
  }
  figure.tx-diagram figcaption {
    margin-top: 1rem;
    font-size: 0.88rem;
    color: var(--octc-color-text-muted);
  }
  figure.tx-diagram rect {
    stroke: none;
  }
  figure.tx-diagram .d-box {
    fill: var(--tx-raised);
  }
  figure.tx-diagram .d-accent {
    fill: color-mix(in srgb, var(--octc-color-primary) 16%, transparent);
  }
  figure.tx-diagram .d-amber {
    fill: color-mix(in srgb, ${palette.amber} 24%, transparent);
  }
  figure.tx-diagram .d-mint {
    fill: color-mix(in srgb, var(--octc-color-tip) 18%, transparent);
  }
  figure.tx-diagram .d-line {
    stroke: color-mix(in srgb, var(--octc-color-text-muted) 70%, transparent);
    fill: none;
  }
  figure.tx-diagram .d-arrowhead {
    fill: color-mix(in srgb, var(--octc-color-text-muted) 70%, transparent);
  }
  figure.tx-diagram .d-text {
    fill: var(--octc-color-text);
    font-size: 13px;
  }
  figure.tx-diagram .d-mono {
    fill: var(--octc-color-text);
    font-size: 12px;
    font-family: var(--octc-font-mono);
  }
  figure.tx-diagram .d-muted {
    fill: var(--octc-color-text-muted);
    font-size: 11px;
  }
  figure.tx-diagram .d-head {
    fill: var(--octc-color-text);
    font-size: 13px;
    font-weight: 600;
  }

  .tx-swatches {
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(150px, 1fr));
    gap: 0.6rem;
    margin: 1rem 0 1.5rem;
  }
  .tx-swatch {
    border-radius: var(--tx-radius-md);
    overflow: hidden;
    font-size: 0.8rem;
    background: var(--tx-well);
  }
  .tx-swatch i {
    display: block;
    height: 72px;
    box-shadow: inset 0 0 0 1px rgba(127, 135, 152, 0.18);
    border-radius: var(--tx-radius-md) var(--tx-radius-md) 0 0;
  }
  .tx-swatch b,
  .tx-swatch code {
    display: block;
    padding: 0.15rem 0.8rem;
  }
  .tx-swatch b {
    padding-top: 0.6rem;
    font-weight: 600;
  }
  .tx-swatch code {
    border: 0 !important;
    background: none !important;
    padding-bottom: 0.7rem !important;
    color: var(--octc-color-text-muted) !important;
  }

  .tx-logos {
    display: grid;
    grid-template-columns: repeat(auto-fill, minmax(200px, 1fr));
    gap: 0.6rem;
    margin: 1rem 0 1.5rem;
  }
  .tx-logos figure {
    margin: 0;
    border-radius: var(--tx-radius-md);
    padding: 1.25rem;
    display: grid;
    place-items: center;
    min-height: 128px;
  }
  .tx-logos figure.on-dark {
    background: ${palette.ink900};
  }
  .tx-logos figure.on-light {
    background: #ffffff;
  }
  .tx-logos img {
    max-height: 64px;
    max-width: 100%;
    border-radius: 0;
  }
  .tx-logos figcaption {
    font-size: 0.78rem;
    font-family: var(--octc-font-mono);
    margin-top: 0.6rem;
  }
  .tx-logos figure.on-dark figcaption {
    color: ${palette.slate300};
  }
  .tx-logos figure.on-light figcaption {
    color: ${palette.slate600};
  }

  /* ---------- Documentation entry: a bento of tiles ---------- */
  .entry-page .main,
  .entry-page .main.main--with-toc {
    padding: var(--tx-gap) var(--tx-inset);
    margin-left: 0;
  }
  .entry-page .toc {
    display: none !important;
  }
  .entry-page .entry-content {
    max-width: none;
    width: 100%;
    padding: 0;
    margin: 0;
  }
  .entry-page .entry-content .content {
    max-width: none;
    margin: 0;
    padding: 0;
  }
  .entry-page .site-footer {
    margin: 0;
  }
  .tx-home {
    width: 100%;
    padding-top: calc(var(--tx-gap) * 2);
  }
  .tx-bento {
    display: grid;
    grid-template-columns: repeat(12, minmax(0, 1fr));
    gap: var(--tx-gap);
  }
  .tx-tile {
    grid-column: span 12;
    min-width: 0;
    padding: 1.75rem;
    border-radius: var(--tx-radius);
  }
  .tx-span-7 {
    grid-column: span 7;
  }
  .tx-span-6 {
    grid-column: span 6;
  }
  .tx-span-5 {
    grid-column: span 5;
  }
  .tx-span-4 {
    grid-column: span 4;
  }
  .content .tx-tile > :first-child {
    margin-top: 0;
  }
  .content .tx-tile > :last-child {
    margin-bottom: 0;
  }
  .content .tx-tile h3 {
    font-size: 1.05rem;
    letter-spacing: -0.01em;
    margin: 0 0 0.5rem;
  }
  .content .tx-tile p {
    margin: 0.5rem 0;
  }

  .tx-hero {
    display: flex;
    flex-direction: column;
    justify-content: space-between;
    gap: 2.5rem;
    padding: 2.75rem 2.5rem 2.25rem;
  }
  .content .tx-hero h1 {
    font-size: clamp(2.6rem, 5vw, 4.25rem);
    line-height: 1.02;
    font-weight: 500;
    letter-spacing: -0.045em;
    margin: 0 0 1.25rem;
    max-width: 11ch;
  }
  .content .tx-tile .tx-hero__lede {
    color: var(--octc-color-text-muted);
    max-width: 30rem;
    font-size: 1.125rem;
    line-height: 1.6;
    margin: 0;
  }
  .content .tx-actions {
    display: flex;
    flex-wrap: wrap;
    gap: 0.5rem;
    margin: 0;
  }
  .content .tx-button {
    display: inline-flex;
    align-items: center;
    min-height: 2.6rem;
    padding: 0 1.1rem;
    border-radius: var(--tx-radius-sm);
    background: var(--tx-well);
    color: var(--octc-color-text);
    font-size: 0.9rem;
    font-weight: 500;
    text-decoration: none;
    transition: background-color 140ms ease;
  }
  .content .tx-button:hover {
    background: var(--tx-well-hover);
  }
  /* The one filled button is Amber: the project colour, ink text in both
     schemes. */
  .content .tx-button--primary {
    background: var(--tx-amber);
    color: ${palette.ink950};
    font-weight: 600;
  }
  .content .tx-button--primary:hover {
    background: ${palette.amberHover};
    color: ${palette.ink950};
  }

  .tx-install {
    display: flex;
    flex-direction: column;
    gap: 0.6rem;
  }
  .content .tx-install h2 {
    font-size: 1.05rem;
    letter-spacing: -0.01em;
    margin: 0 0 0.4rem;
  }
  .tx-install__cmd {
    display: grid;
    grid-template-columns: minmax(0, 1fr) auto;
    align-items: center;
    gap: 0.25rem 0.75rem;
    padding: 0.85rem 0.75rem 0.85rem 1rem;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
  }
  .tx-install__label {
    grid-column: 1;
    color: var(--octc-color-text-muted);
    font-size: 0.78rem;
  }
  .content .tx-install__cmd code {
    grid-column: 1;
    display: block;
    white-space: normal;
    overflow-wrap: anywhere;
    padding: 0;
    border: 0;
    background: transparent;
    font-size: 0.8rem;
  }
  .tx-install .tx-copy {
    grid-column: 2;
    grid-row: 1 / span 2;
    background: var(--tx-raised);
    color: var(--octc-color-text-muted);
    box-shadow: 0 1px 2px rgba(15, 18, 24, 0.06);
  }
  .tx-install .tx-copy:hover,
  .tx-install .tx-copy.is-copied {
    color: var(--octc-color-primary);
    background: var(--tx-raised);
  }
  .content .tx-tile .tx-install__help {
    font-size: 0.85rem;
    margin: auto 0 0;
    padding-top: 0.4rem;
    color: var(--octc-color-text-muted);
  }

  .tx-example {
    padding: var(--tx-gap);
  }
  .tx-example__panes {
    display: grid;
    grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
    gap: var(--tx-gap);
  }
  .tx-example__panes > div {
    min-width: 0;
    display: flex;
  }
  .tx-example .tx-code {
    flex: 1;
    margin: 0;
    display: flex;
    flex-direction: column;
    box-shadow: none;
  }
  .tx-example .tx-code pre {
    flex: 1;
  }
  .content .tx-example__caption {
    font-size: 0.9rem;
    color: var(--octc-color-text-muted);
    margin: 0;
    padding: 0.9rem 0.75rem 0.4rem;
    max-width: 52rem;
  }

  .tx-group {
    margin-top: 3.5rem;
  }
  .tx-group__head {
    display: flex;
    flex-wrap: wrap;
    align-items: baseline;
    gap: 0.25rem 1rem;
    padding: 0 0.5rem;
    margin-bottom: 1rem;
  }
  .content .tx-group__head h2 {
    font-size: 1.35rem;
    letter-spacing: -0.02em;
    margin: 0;
  }
  .content .tx-group__head p {
    margin: 0;
    color: var(--octc-color-text-muted);
    font-size: 0.95rem;
  }

  .content a.tx-tile {
    display: block;
    color: var(--octc-color-text-muted);
    text-decoration: none;
    font-size: 0.925rem;
    transition:
      background-color 160ms ease,
      transform 160ms ease;
  }
  .content a.tx-tile h3 {
    color: var(--octc-color-text);
    transition: color 160ms ease;
  }
  .content a.tx-tile:hover {
    background: var(--tx-glass-strong);
    transform: translateY(-1px);
  }
  .content a.tx-tile:hover h3 {
    color: var(--octc-color-primary);
  }

  .content .tx-wells {
    display: grid;
    grid-template-columns: repeat(2, minmax(0, 1fr));
    gap: 0.5rem;
    margin: 0.85rem 0 0;
    padding: 0;
    list-style: none;
  }
  .tx-wells li {
    margin: 0;
    padding: 0.8rem 1rem 0.9rem;
    border-radius: var(--tx-radius-md);
    background: var(--tx-well);
  }
  .content .tx-wells li > code {
    display: block;
    padding: 0;
    background: transparent;
    font-size: 0.82rem;
    font-weight: 500;
  }
  .tx-wells span {
    display: block;
    margin-top: 0.2rem;
    color: var(--octc-color-text-muted);
    font-size: 0.875rem;
    line-height: 1.5;
  }
  .content .tx-tile .tx-actions {
    margin-top: 1.25rem;
  }

  @media (max-width: 960px) {
    .tx-span-7,
    .tx-span-5 {
      grid-column: span 12;
    }
  }
  @media (max-width: 700px) {
    .tx-span-6,
    .tx-span-4 {
      grid-column: span 12;
    }
    .tx-tile {
      padding: 1.35rem;
    }
    .tx-hero {
      padding: 1.75rem 1.35rem 1.5rem;
    }
    .tx-example {
      padding: var(--tx-gap);
    }
    .tx-example__panes,
    .content .tx-wells {
      grid-template-columns: minmax(0, 1fr);
    }
    .tx-group {
      margin-top: 2.5rem;
    }
  }
  @media (prefers-reduced-motion: reduce) {
    * {
      transition: none !important;
    }
    .content a.tx-tile:hover {
      transform: none;
    }
  }
`;
