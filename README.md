# www.yacas.org

A small Jekyll site without plugins. The workflow "Web site" on the branch
`master` publishes it together with yacas online.

| File | |
|---|---|
| `index.html`, `pages/`, `blog/`, `_posts/` | the pages |
| `_config.yml` | the current version and the addresses of the manual, GitHub and yacas online |
| `_layouts/`, `_includes/`, `style.css`, `site.js` | the design |
| `_tools/` | makes `logo.svg`, `examples.html` and `next.html` in `_includes/` |

To see it, run `jekyll serve`.

For a release: write a post, change `version` in `_config.yml` and the date in
`pages/downloads.md`, run `_tools/examples.mjs` with the new version, and change
the section "New in" of `index.html`. When the release is published on GitHub, run
the workflow "Web site".

The colours are those of niedoida.org. `images/chalk.webp` has the formulas
from the header of the old site, redrawn as chalk and repeating without a seam.
It says only where the chalk is; `style.css` gives its colour and strength (`--full`
and, behind text, `--fade`).

The fonts are under the SIL Open Font
License, see `fonts/`. `stix-two-math.woff2` has only the characters which the
examples use; `_tools/font.sh` makes it.
