// The tynix.dev documentation site, deployed with the Cloudflare CLI (`cf`):
// a Worker serving the Ox Content build (the repository's dist/docs, see
// wrangler.config.ts) as static assets. `_headers` and `_redirects` there
// apply as-is. From the repository root:
//
//   pnpm run docs:build    # build dist/docs
//   pnpm run docs:deploy   # cf deploy (needs `cf auth login` locally)
//
// CI holds no Cloudflare token. Pushes to main deploy through Workers Builds
// (Cloudflare's Git integration) once the Worker is connected in the
// dashboard; until then, deploy by hand. See docs/docs-site.md.
import { defineConfig } from "cf/config";

export default defineConfig(({ isPreview }) => ({
  worker: {
    name: "tynix",
    compatibilityDate: "2026-10-01",
    observability: {
      enabled: true,
    },
    assets: {
      htmlHandling: "auto-trailing-slash",
    },
    // `cf deploy` creates the DNS record and certificate for the custom
    // domain when the tynix.dev zone is in the same Cloudflare account.
    // Preview uploads cannot carry domains, so only production attaches it.
    ...(isPreview ? {} : { domains: ["tynix.dev"] }),
  },
}));
