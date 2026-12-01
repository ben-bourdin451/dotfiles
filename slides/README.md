# slides

A home for my [Slidev](https://sli.dev) slide decks. One pnpm project, many decks —
each deck lives in its own folder under `decks/` with a `slides.md` entry file.

## Layout

```
slides/
├── package.json          # shared @slidev/cli + themes
├── decks/
│   └── <deck-name>/
│       ├── slides.md     # deck entry point
│       └── assets/       # deck-specific images, snippets, etc.
└── themes/
    └── bluehost-ai-tour/ # local Slidev theme, see its README
```

Decks use a local theme with `theme: ../../themes/<name>`.

## Setup

```bash
cd ~/slides
pnpm install
```

## Working on a deck

Run the dev server for a specific deck (opens http://localhost:3030):

```bash
pnpm dev decks/hello-slidev/slides.md --open
```

Build a static SPA:

```bash
pnpm build decks/hello-slidev/slides.md --out decks/hello-slidev/dist
```

Export to PDF (needs `pnpm add -D playwright-chromium` first):

```bash
pnpm export decks/hello-slidev/slides.md
```

## Hosting

The Bluehost talks are served at https://bourdin.dev/bluehost-main and https://bourdin.dev/bluehost-breakout (landing page at `/talks`) from a Cloudflare Worker in the personal account. `site/build.sh` builds each deck under `/<deck>/` and patches Slidev's next-slide path, which otherwise doubles the base (`/deck/deck/2`). `wrangler.jsonc` pins the account:

```bash
./site/build.sh
env -u CLOUDFLARE_API_KEY -u CLOUDFLARE_EMAIL npx wrangler deploy --profile personal
```

Unset the env credentials: they override `--profile` and point at the Superthread account.

## New deck

```bash
mkdir -p decks/<name>/assets
# copy decks/hello-slidev/slides.md as a starting point
```

## Reference

- Docs: https://sli.dev
- Themes: https://sli.dev/resources/theme-gallery
