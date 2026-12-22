# r4np book: to-do list (possible 2nd edition)

Created 10 Dec 2026 from the handoff notes of 9 Dec 2026. Each item has the
background so we can pick it up later without the original notes.

---

## 0. First: set up the second edition

**Do this before the items below.**

### Three versions of the book (as of 19 Dec 2026)

| Version | Where | Source |
|---|---|---|
| Original online book (bookdown) | <https://bookdown.org/daniel_dauber_io/r4np_book/> | repo `ddauber/R-for-Non-Programmers` |
| First edition (CRC Press, 2025) | was <https://r4np.com> | this repo, commit `da95295` (1 Jul 2025) |
| Second edition (in progress) | <https://r4np.com> from now on | this repo, `main` |

- Many readers still find the **bookdown version** through search engines.
  bookdown.org says its hosting service is being decommissioned, so that
  traffic needs a new home.
- `main` already differs from the printed book: typo fixes (`3d1c2af`) and
  ggmosaic → ggmosaic2 (`c6f7cfe`), both 23 Nov 2026. `main` is the
  second edition from here on.

### Done

- [x] Branch `edition-1` and annotated tag `v1.0` created at `da95295`, the
  last commit before the post-print changes. Between the CRC submission
  (`0e3be36`, 6 May 2025) and `da95295`, only the title, README, freeze
  settings and search indexing changed, not the chapters. `edition-1` is an
  archive and will not be touched again.
- [x] Pushed `edition-1` and `v1.0` to GitHub (21 Dec 2026).
- [x] Removed the 5 quarto-crc template commits (by `bgreenwell`, 22 Nov 2022)
  from the history and force-pushed `main`, `edition-1` and `v1.0`
  (21 Dec 2026). The book was written by Daniel alone; the repo stays a
  GitHub fork of `bgreenwell/quarto-crc`, which is fine. Commit IDs changed;
  any other clone needs a fresh clone. Old history kept locally in
  `backup/main-before-rewrite` and `backup/edition-1-before-rewrite`.

### Hosting and search engines

**Decided:** <https://r4np.com> serves the latest edition. Old URLs must keep
working, so search engines pass their ranking on to the new pages.

- [ ] **Decide whether the first edition stays online at
  <https://r4np.com/1e/>.**
  - For: readers of the printed book need an online version that matches it,
    because the second edition changes code (r4np functions, possibly
    Positron). R for Data Science keeps its first edition online, on a
    separate domain (`r4ds.had.co.nz`) with an "out of date" banner linking
    to the second edition (`r4ds.hadley.nz`).
  - Against: two near-identical sites compete in search results. That is
    avoidable: a banner, plus either `noindex` on `/1e/` or canonical links
    pointing to the matching second-edition chapter.
  - If yes: render `edition-1` with `site-url: https://r4np.com/1e`, copy the
    HTML into a `1e/` folder on `main`, and list it under
    `project: resources:` in `_quarto.yml`. `quarto publish gh-pages`
    replaces the whole branch, so a `1e/` folder added by hand would be
    wiped. Plain HTML no longer needs the old r4np to render.
- [ ] **Send the bookdown traffic to r4np.com.** bookdown.org probably cannot do
  server-side (301) redirects. Find out what it allows, then republish the
  bookdown book with, on every page:
  - a banner linking to the matching r4np.com chapter;
  - `<link rel="canonical">` pointing to that chapter (tells search engines
    which page counts);
  - optionally a meta refresh redirect.
  Map old bookdown chapter URLs to r4np.com chapters. Do this before
  bookdown.org shuts down.
- [ ] **Keep second-edition URLs stable.** If a chapter file is renamed (e.g.
  `03_setting_up_r_rstudio.qmd` for Positron, item 2), add the old path to
  the chapter's `aliases:` so Quarto creates a redirect page. Otherwise
  links from search results and other sites break.
- [x] Automatic publishing set up (21 Dec 2026): every push to `main` renders
  the book and publishes it to <https://r4np.com>
  (`.github/workflows/publish.yml`). Set up like R for Data Science: GitHub
  installs R and the packages listed in `DESCRIPTION` (22 Dec 2026), and
  `freeze: auto` reuses the stored output in `_freeze/` for chapters
  rendered locally. Chapters changed but not rendered locally are run on
  GitHub. **Add a package to `DESCRIPTION` when a chapter starts using it.**
  GitHub installs the newest versions (e.g. r4np from GitHub `ddauber/r4np`),
  which can differ from the local ones.
- [ ] Because `main` is now live, do larger second-edition work on separate
  branches (e.g. `2e/tidycomp`) and merge into `main` only when a chapter is
  ready to be public.
- [ ] Keep Google Search Console (or similar) on r4np.com to check indexing
  after the switch.

### Housekeeping on `main`

- [ ] Update `README.md` ("This is the first edition…"), `index.qmd` and
  `_quarto.yml` (title, edition, date) to say second edition, and add a
  "What's new in the second edition" section.
- [ ] Check with CRC Press about edition numbering, the timeline and what can
  stay free online.

---

## 1. Data wrangling chapter: make it more systematic

**File:** `07_data_wrangling.qmd`

**Scope:** Not a rewrite. Add short sections that make the chapter more
systematic. The natural place is the closing section *"Once you finished with
data wrangling"* (`#sec-conclusion-data-wrangling`, around line 1577), which
currently ends by exporting the cleaned data with `write_csv()`.

### 1.1 Parquet as a data format

- [ ] Add a short section introducing Parquet as the format for saving cleaned data.
  - Key beginner benefit: Parquet **keeps cleaned data types** (factors, dates)
    when you save and reload. CSV does not.
  - It is compressed and fast, but **not human-readable**: view it in Positron's
    Data Explorer or read it back into R.
  - Warn that CSV readers *guess* column types, so fix the types **before**
    writing Parquet.
- [ ] Decide whether Parquet replaces or complements the current `write_csv()`
  step at the end of the chapter (line ~1585).
- [ ] Add `arrow` (and `waldo`, see 1.3) to the packages students need to install
  if we use them.

### 1.2 Data dictionaries

- [ ] Add a short section on data dictionaries as **good research practice**:
  documenting each variable with its name, type, description, allowed values or
  ranges, and missing-value codes.
- [ ] Mention **data-dict** (tidyverse, <https://data-dict.tidyverse.org>) as one
  emerging tool, but **do not build the chapter around it**:
  - it is pre-1.0 and changing quickly;
  - the CRAN R package currently needs a development build of the CLI for its
    validation report.
- [ ] Keep data-dict commands light, and check them against the current version
  at the time of writing. Note in the text which version was used.

### 1.3 Worked end-to-end example (tested by Daniel, 9 Dec 2026)

A short workflow that could anchor the new sections:

1. Read the CSV: `df <- arrow::read_csv_arrow("data.csv")`.
2. Fix types: categories to factors, numbers to integers, parse dates.
3. Save as Parquet: `arrow::write_parquet(df, "data.parquet")`.
4. Check that nothing unintended changed: read both files back and run
   `waldo::compare(csv_df, parquet_df)`. Only the intended type changes should
   be listed; once the types match, waldo reports no differences.
5. Document: draft a `data-dict.yaml` (e.g. `data-dict draft data.parquet`),
   then edit descriptions and allowed levels by hand.
6. Validate the data against the dictionary (`data-dict validate-data`, or the
   HTML report via `render-report`).
7. Show that validation works by breaking it on purpose: remove a level that
   occurs in the data from the YAML and watch the rows get flagged.
   (Adding an *unused* level does not fail.)
8. Track changes with git: commit the YAML and use Positron's Source Control
   panel or Timeline to see what changed.

- [ ] Write this up as a worked example, ideally with one of the book's datasets
  (e.g. `wvs`, which the chapter already cleans), so it continues the chapter.
- [ ] Re-test every command (especially data-dict) right before publishing.
- [ ] Steps 1 and 8 assume Positron and git; align with the IDE decision (item 2)
  and check whether git is introduced anywhere earlier in the book.

### 1.4 Small fix spotted while reviewing

- [ ] `07_data_wrangling.qmd` line ~1585: the code says
  `write_csv(wvs_clean, "01_tidy_data/wvs_nona.csv")`, but the text before it
  says the object to save is `wvs_nona`. Make the object name consistent.

---

## 2. Consider switching the default IDE from RStudio to Positron

**Status:** Under consideration. Daniel already uses Positron. Its Data Explorer
opens Parquet files directly, which fits item 1.

**Arguments against, to address in the text:**

- Positron is busier and less beginner-friendly than RStudio.
- Most online tutorials still show RStudio.
- [ ] Check with IT that university lab machines can have Positron installed.

**Plan to soften the switch:**

- [ ] Create a shared **Positron profile** for students (trimmed interface,
  theme, settings, extensions). Keep it on GitHub as a gist. Students import it
  once via *New Profile > Import Profile*.
- [ ] Decide whether to keep a short **RStudio appendix** (`99_appendix.qmd`).

**Affected chapters if we switch** (RStudio mention counts, 10 Dec 2026):

| File | Mentions | Notes |
|---|---|---|
| `03_setting_up_r_rstudio.qmd` | 40 | Installation; file name and title would change |
| `04_rstudio_interface.qmd` | 27 | Whole chapter is about the RStudio interface; needs new screenshots |
| `05_r_basics.qmd` | 14 | |
| `06_starting_r_projects.qmd` | 11 | RStudio Projects vs Positron folders/workspaces |
| `07_data_wrangling.qmd` | 5 | Import via *Files* / *Environment* pane, with screenshots |
| `15_next_steps.qmd` | 3 | |
| `01_before_you_get_started.qmd` | 1 | |

- [ ] Also update chapter file names in `_quarto.yml`, cross-reference labels,
  and screenshots in `images/` if chapters are renamed.

---

## 3. Keep the book in sync with the r4np package

**Background:** The normality and Levene's test helpers are being **removed from
r4np** (before its CRAN submission) and moved to **tidycomp**. The book must
match the package.

**Where the book uses them:** `09_sources_of_bias.qmd`

- `## Normality` (`#sec-normality`, line ~393): uses `shapiro.test()`, and the
  r4np functions `ntest()` and `ntest_by()` (lines ~630 to 677).
- `## Homogeneity of variance` (`#sec-homogeneity-of-variance`, line ~683): uses
  `car::leveneTest()` (line ~738).
- Related text that points back to these sections: `11_group_comparison.qmd`
  (line ~144, "test for homogeneity of variance before making your decision"),
  `12_power_analysis.qmd` (line ~20), `13_regressions.qmd` (lines ~405 to 411).

**To do:**

- [ ] Switch `ntest()` / `ntest_by()` from r4np to tidycomp. As of
  19 Dec 2026 tidycomp already exports `ntest()`, `ntest_by()` and `vtest()`
  (the Levene's test helper), so `vtest()` could replace `car::leveneTest()`.
  Re-check the names and arguments once tidycomp's redesign settles (see item 4).
- [ ] Update the assumption-check sections to the newer approach to normality:
  - per-group checks;
  - skewness and kurtosis, with thresholds that depend on sample size;
  - Q-Q plots;
  - the caution **against choosing tests based on pre-tests** (e.g. Shapiro-Wilk
    or Levene deciding between parametric and non-parametric tests).
- [ ] Revise the sentence in `11_group_comparison.qmd` (~line 144) that tells
  readers to test for homogeneity of variance before choosing a test, so it
  agrees with the new guidance.
- [ ] Check the whole book renders against the version of r4np that drops these
  functions. Afterwards, every `ntest` / `vtest` call should load tidycomp
  (`tidycomp::` or `library(tidycomp)`), not r4np.

---

## 4. Use tidycomp to streamline the group comparison chapter

**File:** `11_group_comparison.qmd` (the longest analysis chapter; also touches
the assumption sections in `09_sources_of_bias.qmd`).

**Background:** tidycomp (Daniel's package, local repo at `../tidycomp`,
<https://github.com/ddauber/tidycomp>) gives one tidyverse-style grammar for
comparing two or more groups: independent, paired and repeated-measures designs,
with numeric, ordinal or categorical outcomes. It picks a test from documented
rules (or uses the one you choose), checks assumptions, and returns effect
sizes, post-hoc comparisons and descriptives as tidy tables. Every decision goes
into a decision log.

Planned workflow (from the tidycomp README):

```r
fit <- data |>
  specify_comp(outcome, group) |>
  prep_outliers(action = "trim", k = 3) |>
  run_test()

fit                 # compact summary
decision_log(fit)   # every decision, step by step
tidy(fit)           # results as a tibble
autoplot(fit)       # ggplot
```

**Status (19 Dec 2026):** tidycomp is version 0.5.0.9000, experimental, and
**being redesigned from the ground up**. The README says this API is the
planned design. Write the chapter only once the API is stable, ideally on
CRAN.

**What the chapter uses now** (the code tidycomp would replace):

- Two groups: `t_test()`, `wilcox_test()`, `cohens_d()`, `wilcox_effsize()`
  (rstatix).
- More than two groups: `anova_test()`, `oneway.test()`, `kruskal_test()`,
  `friedman_test()`, `pairwise.t.test()`, `pairwise.wilcox.test()`,
  `eta_squared()`, `rank_epsilon_squared()`, plus the sphericity check
  (`#sec-sphericity`).
- Categorical outcomes: `infer::chisq_test()`, `mcnemar.test()`,
  `mcnemar.exact()`, `phi()`.
- Several packages, each with its own syntax, which is the main thing
  tidycomp would simplify.

**To do:**

- [ ] Decide the chapter's structure: one consistent workflow
  (`specify_comp()` → `run_test()` → `tidy()` / `autoplot()`) applied to each
  design, instead of a different function per test. Keep the conceptual parts
  (comparability, paired vs unpaired, which test for which data) as they are.
- [ ] Rewrite the sections one by one: two unpaired / two paired groups,
  multiple unpaired / multiple paired groups, and contingency tables (unpaired
  and paired categorical).
- [ ] Use `decision_log()` to teach *why* a test was chosen. This fits the
  book's focus on transparency and reproducibility.
- [ ] Cover effect sizes and post-hoc tests through tidycomp's output, so the
  separate effect-size and post-hoc code can go.
- [ ] Decide whether students should still see the base R / rstatix way at
  all, e.g. as a short "under the hood" box or in the appendix, so they can
  follow other tutorials and papers.
- [ ] Make test selection match the new assumption guidance (item 3).
  tidycomp's rules already include a skewness/kurtosis "shape" rule and a
  separate `"pretest"` approach (Shapiro-Wilk / Levene's), which its own code
  labels "for teaching" with a note on its error rates (Rochon, Gondan & Kieser
  2012). Decide whether the book shows the pretest approach only as the
  thing to avoid. Check with `list_rules()`.
- [ ] Check whether the chapter's tables (built with `gt`) and plots can come
  from `tidy()` and `autoplot()`.
- [ ] Update the exercises (`#sec-exercises-group-comparisons`) and any
  solutions to the new workflow.
- [ ] Add tidycomp to the packages students install, with the version used.
- [ ] Check the other chapters that refer to group comparisons
  (`09_sources_of_bias.qmd`, `12_power_analysis.qmd`, `13_regressions.qmd`)
  for consistency.
