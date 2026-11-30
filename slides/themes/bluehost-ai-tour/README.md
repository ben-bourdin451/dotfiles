# Bluehost AI Builder Tour theme

Slidev theme rebuilt from the Small Business AI Builder Tour 2026 speaker template (`assets/bluehost/*.pptx`). Canvas is 960 wide so every position in the template's 960x540pt layouts maps 1:1 to px.

```yaml
---
theme: ../../themes/bluehost-ai-tour
layout: cover
city: London
---
```

Preview every layout with `./node_modules/.bin/slidev themes/bluehost-ai-tour/example.md`.

## Layouts

| Layout | Template slide | Frontmatter |
| --- | --- | --- |
| `cover` | Title Cover (city or global) | `city` for the city lockup; omit for the global one |
| `intro` | Title Slide: lockup plus talk title | `# Title`, then an optional paragraph |
| `speaker` | Speaker intro | `name`, `role`, `image`; `# Title` in the body |
| `section` | Divider | `# Heading` |
| `default` | Basic content, columns, table, chart | `eyebrow`, `squares` (corner motif on dark), `class: light` |
| `image-right` | Bento visual plus text | `eyebrow`, `image`, `class: light` |
| `end` | Thank you | `# Thank you`, `## Name`, contact lines |

Content slides are dark (`#041D33`) by default; `class: light` switches to the white variant. In content slides, a `## h2` directly after the `# h1` becomes the blue sub-header, and `### h3` is the orange body label.

## Components

- `<Cards>` with `<Card title="…">` children: the 2/3/4/6 column card layouts. Column count comes from the number of cards.
- `<Squares variant="cover|title|end|corner" />`: the outlined rounded-square motif.
- `<TourLockup city="…" />`: the city lockup as SVG, since the template only ships Austin, Chicago, NYC and SF images.
- `.bh-num`: the orange `01`/`02` step numbers.

## Palette

`--bh-navy #041D33`, `--bh-blue #196BDE`, `--bh-sky #84C1FC`, `--bh-orange #FF7717`, `--bh-slate #465D77`, `--bh-green #19A27E`, `--bh-ink #0B1015`, logo blue `--bh-brand #006FFD`. Chart series order in the template: blue, sky, orange, slate, green.

## Gotchas

- UnoCSS attributify is on, so SVG presentation attributes like `font-size="87"` get read as utilities (87 × 0.25rem). Put SVG text styling in `style`.
- Poppins is self-hosted from `assets/fonts` (Fontsource latin subset), so `fonts.provider` is `none`.
