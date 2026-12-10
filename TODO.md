# Personal Website — To-Do & Maintenance Tracker

> Living task list and architectural reference for developing **Ho Chin Wei's Quarto Personal Website** (`https://hochinwei.com`).
> Excluded from Quarto HTML rendering via `project.render` in `_quarto.yml`.

---

## Site Architecture Quick Reference (For Future Edits)

- **Branch & Deployment:** Published from `master` branch using rendered static output in `docs/` (`output-dir: docs`). Do **not** add `gh-pages` workflows unless intentionally migrating GitHub Pages settings away from `master` `/docs`.
- **Theme System:** Single editorial theme in `styles.scss` + `assets/site.js` (6 per-page accents via `<body data-page="...">`: gold `index`, blue `about`, claret `cv`, green `blog`, teal `projects`, plum `contact`) + hero lattice animation in `assets/lattice.js`.
- **Execution & Freeze:**
  - `projects/bayesian_analysis/Bayesian_simulation_workflow.qmd` (`brms`/Stan) and `projects/padai_tracker/index.qmd` (`ggiraph` 4-wave survey analysis) use `freeze: auto` with cached outputs in `_freeze/`. Avoid unnecessary edits to `Bayesian_simulation_workflow.qmd` unless re-running Stan.
  - `projects/LinkedIn_games/Tango_analysis_n.qmd` runs live from `LinkedIn_games_data.xlsx` on render.
- **Privacy Rule:** Never commit `CW_CV_UK_PhD.pdf` (gitignored; contains personal contact details).

---

## Active Tasks

### CV (`CV.qmd`)
- [ ] Review and update `CV.qmd` content/sections.
- [ ] Add a redacted public CV PDF at `assets/HoChinWei-CV.pdf` (currently linked by the **Download PDF** button on `CV.qmd`), or update/remove the button link.

### Blog (`blog/`)
- [ ] Write and publish the first hand-written post in `blog/first-blog/index.qmd`.
- [ ] Once real posts are ready, set `draft: true` on `blog/example-post/index.qmd` and `blog/template-post/index.qmd` (currently kept live with `draft: false` for reference) or consolidate them into a single draft template.

### Pages & Content Polish
- [ ] Update page footer year in `_quarto.yml` (`© 2025 Ho Chin Wei` → `© 2026 Ho Chin Wei`) when ready.

### Projects (`projects/`)
- [ ] Review `projects/padai_tracker/` live layout and card appearance on `/projects/`.
- [ ] *(Optional repo size optimization)* Trim `projects/padai_tracker/data/padai_tidy_full.csv` (~23.6 MiB) down to only the tables rendered in `index.qmd`, or gitignore the raw Savanta `.xlsx` workbook once ETL changes are finalized.

---

## Completed

- [x] **2026-12-10 — About Page Restructure & Site-Wide Scroll Hairline (`about.qmd`, `styles.scss`, `assets/site.js`):**
  - Rebuilt `/about` into the 6-band editorial architecture (Hero bio + portrait caption + `index.qmd`-matched quick links + sticky scroll-spy jump bar, Primary Research asymmetric split, Other Interests expandable index, Background 3-step timeline, Besides Science zero-jump pill tabs with per-tab CTAs, and Closing Connect block).
  - Added a site-wide `2px` scroll-progress hairline along the pinned `.navbar` bottom rule in `styles.scss` and `assets/site.js`, inheriting each page's `--accent` token and respecting `prefers-reduced-motion`.

- [x] **2026-12-07 — Blog Index Remodel (`blog/index.qmd`):**
  - Remodelled `/blog/` into a full-width editorial layout with the `"Notes & opinions"` intro alongside a 3-row scrollable `"On my desk · Right now"` question ledger, a unified pill category filter + live `List.js` search bar (`assets/site.js`), an auto-featured latest essay dark banner, and a 2-column image/text post grid (`assets/blog-listing.ejs` + `styles.scss`) with palette-matched WebP placeholder thumbnails on existing template posts.

- [x] **2026-12-07 — Homepage Lower Showcase Redesign (`index.qmd`):**
  - Preserved the landing `#hero` and `assets/lattice.js` canvas while replacing the static 3-column `.strands` signposts with two live Quarto custom EJS listings (`assets/recent-writing.ejs` for top 2 latest blog posts and `assets/featured-projects.ejs` for the 3 featured project cards).
  - Styled `.home-showcase`, `.writing-row`, and `.project-card` in `styles.scss` using the site's existing palette tokens and eliminated the `#hero` full-bleed horizontal scrollbar via `overflow-x: clip`.

- [x] **2026-12-03 — Repository & Architecture Cleanup:**
  - Audited Git history, branches, and AI-agent commits.
  - Removed leftover standalone OJS dashboard scaffolding (`projects/padai_tracker/.github/`, `padai_dashboard.csv`, `desktop.ini`, broken UTF-16 `.gitignore`, `_freeze/site_libs/quarto-dashboard/`).
  - Removed orphaned `docs/` artifacts (`docs/docs/`, `docs/projects/LMEM_vs_CLMM/`, `docs/projects/longitudinal_analysis/`, `docs/blog/template-post/index.qmd`, test HTML files) and redundant `assets/*_old.*` images; untracked `.claude/launch.json`.
  - Generated `projects/padai_tracker/thumbnail.png`, enabled `freeze: auto`, and wired `padai_tracker` into `projects/index.qmd`.
  - Restricted `_quarto.yml` `project.render` to `**/*.qmd` so `TODO.md` is never published into `docs/`.
  - Pruned stale branches (`design-recommendations-...` with 84.6 MiB `.deb` binary, `codex/...`, `redesign`, `origin/main`) and compacted `.git` object storage.
