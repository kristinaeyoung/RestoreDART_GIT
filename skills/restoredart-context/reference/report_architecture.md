# RestoreDART report architecture

Detail behind the architecture rules in `SKILL.md`. Read before editing any
`2_*.Rmd` structure: a section heading, a chunk label, a subsection grouping,
an interpretation vector, or when adding an objective.

## The September 2026 split, and the section mechanics

**The split, September 2026, at the user's instruction.** The per-objective template was expanded
once per objective with `knit_expand()` + `knit_child()`; the user found that architecture was
making the results harder to communicate, and that most of the per-objective material was only
relevant to filtering and sample-size decisions. So the sections were written out in full, moved
into their own document, and the shared computation was factored into a sourced script. Three
consequences to carry:

- **`2_results_setup.R` computes; the documents display.** Neither `.Rmd` computes anything it
  shows, and neither sets a threshold. A threshold change takes effect in both at once, and a figure
  in the checks file cannot be filtered differently from the compiled table it feeds.
- **Source it as `source('2_results_setup.R', local = knitr::knit_global())`.** This is load-bearing,
  not style: `collect_obj_tables()` looks in `ls(envir = parent.frame())`, which from a chunk is the
  knit environment, so that is where the script's nine `<prefix><objective>_<COVER>` objects have
  to land. `3_make_linear_models.R` sources the same script with `local = environment()` instead,
  which is correct there — it is a script, not a chunk.
- **Each section is keyed by element NAME, not position.** A section opens with a literal
  `obj_nm <- '<objective>_<COVER>'`, a `stopifnot(obj_nm %in% names(summaries))`, and
  `r_ind <- match(obj_nm, names(summaries))`. `split_by_objective()` returns elements in the order
  objectives first appear in the input file — **not alphabetically** — so a literal index would
  silently retitle a section if the input changed. Do not reintroduce a positional index, and do not
  assume the order of `summaries` matches the alphabetical list in `dart_objectives()`.

**The `###` section heading must sit AFTER that section's `_0` chunk, not before it.** The heading
is `` ### `r print_summary_name(summaries, r_ind, 5)` ``, and `r_ind` only exists once `_0` has run:
a heading placed above would take the previous section's index, or fail in
section 1 (the general inline-R ordering rule is in `r-coding-conventions`). `_0` is `echo = F` and prints nothing, so the rendered order
is unaffected. This is not hypothetical — the first cut of the split put the literal document
position in the heading (the old template's `{{r_ind}}` appeared there, outside a chunk label, and
was substituted along with the labels), and four of the five sections rendered under the wrong
objective's name while their bodies were correct. The real order of `names(summaries)` on this data
is `decrease_afg_AFG`, `increase_pfg_PFG`, `increase_shr_SHR`, `decrease_shr_SHR`,
`decrease_tre_TRE`, while the sections are written alphabetically, which is exactly why a positional
heading mislabels them.

Each section then unpacks `obj_state[[obj_nm]]` into bare local names (`cur_obj`, `int_word`,
`min_txeco_n_i`, `year_trunc`, `pct_lost_trim`, …) so that ~250 inline-R references in the prose
keep working unchanged. `2_results_setup.R` deliberately `rm()`s every one of those names at the end of
its loop: if one were left behind, a section that forgot to unpack it would silently render the LAST
objective's value instead of failing. **Never "tidy" that `rm()` away.**

**Each section is grouped into five subsections** (September 2026, the user's own decomposition,
arrived at by reading the rendered document). The twelve original `####` headings are now `#####`
under five `####` group headings, each group opening with a short orienting paragraph:

1. **Sample sizes and scope** — counts per treatment × ecoregion cell, then per treatment and per
   ecoregion *post-filter*; results after all three filters; *and objective overlap*, which was moved here
   from the end of the section. Overlap is not a treatment-effect result: it is the not-a-partition
   caveat made quantitative, so it belongs with the descriptive counts. **The pre-filter counts by
   treatment and by ecoregion were deleted** (the old `_1` and `_2`) as unhelpful duplicates of the
   post-filter versions in `_7` — nothing downstream was built on them. The pre-filter
   treatment × ecoregion table stays, because identifying the sparse cells is the point of it.
2. **Pixel and polygon counts, post-filtering** — the three histograms, directly under the group
   heading (no sub-heading, which would have been redundant).
3. **Significant DART effects, by covariate** — the overall rate, then the same rate by fine
   objective, treatment and ecoregion. Cross-sectional, and reporting the *intended* effect.
4. **Significant DART effects, through time** — by year since treatment, effect magnitude and peak
   years, and the per-polygon peak-year distributions.
5. **Overall results and interpretation** — that objective's filtering statistics as a one-row
   table (`##### Summary statistics`, built from `.st$filter_log` plus the post-filter totals), then
   the hand-written prose (`##### Interpretation`).

A document-level `## Overall results and interpretation, all objectives` closes the file: the
filtering statistics for all five objectives in one table from `collect_obj_tables('filter_log_')`,
then the five interpretations together under generated per-objective headings.

**The hand-written prose has exactly one source, and it is not markdown.** Each objective's bullets
live in a character vector, `interp_text[['<objective>_<COVER>']] <- c("- …", "- …")`, defined in a
chunk inside that objective's own section (so it is still written next to the evidence) and emitted
immediately below with `` `r paste(interp_text[['…']], collapse = '\n')` ``. The consolidated
section emits the same vectors, adding only headings. So editing a bullet in its own section updates
both places and the two presentations cannot disagree — which is what makes the inline-plus-
consolidated arrangement safe rather than a duplication hazard. When editing, mind the
character-vector prose rules in `r-coding-conventions`: keep the leading `"- "`, write in double
quotes, escape any literal double quote.

**Do not merge groups 3 and 4.** Both report significant DART effects and it is tempting to fold
them together; the user's reasoning for keeping them apart is that group 4 is unified by the time
dimension and its relationship to the other covariates, which is a different analytical question
from group 3's cross-sectional decomposition. Merging them would also bury the report's own
often-versus-large distinction. Name the axis (`by covariate` / `through time`), don't merge.

Chunk labels in the checks file are `results-N_M`, N being the section's position in the document
(1–5) and M the chunk counter, running `_0` and `_3`–`_20` (`_1` and `_2` were the deleted
pre-filter counts), plus two named labels per section, `results-N_summary` and `results-N_interp`,
for the two subsections of group 5 — named rather than numbered so they cannot collide with the
numeric sequence. The earlier renumbering from the
template's scheme: old `_22` (overlap) → `_8`; old `_18`–`_21` → `_17`–`_20`; old `_17`
(per-ecoregion loop) left the document entirely and is `raw-N_1` in `2_raw_result_graphs.Rmd`; old
`_8` and `_23` were already deleted. `TODO.Rmd`'s review notes cite **file plus chunk label**, never
line numbers — and they are now stale twice over: they cite `_objective_block.Rmd` in 23 places, and
any label they name above `_16` has moved. The user has not asked for them to be updated.

**Notes-section convention, set September 2026:** a document's `## Notes` carries only what orients
a *reader* — what the document is for, what the other documents hold, and how a section is
structured. Anything that is context for the code (why the setup script is sourced with
`local = knitr::knit_global()`, how sections are keyed, what adding an objective takes) belongs in
the setup chunk's comments, not in rendered prose. Both `.Rmd` files that were reorganised follow
this, and `2_make_DART_results.Rmd` was converted on 30 September: three reader-facing bullets
plus a document-order bullet, with the `<prefix><objective>_<COVER>` naming, what
`collect_obj_tables()` does with it, and what adding an objective takes moved into its setup
chunk's comments.

## Growing the report to more objectives

Per-objective tables are assigned to objects named `<prefix><objective>_<COVER>` — e.g.
`peak_effect_decrease_afg_AFG`, `overlap_tbl_decrease_afg_AFG`, `int_effect_decrease_afg_AFG`.
`collect_obj_tables(prefix)` gathers every data frame matching `^<prefix>.+_[A-Z]+$` into one
cross-objective table. **`nontarget_all` is the exception and is not one of them** (added
10 Oct 2026): the three `compare_related_directions()` calls are now made in `2_results_setup.R`
and stacked into one table with an `objective` column, rather than computed inside
`2_make_DART_results.Rmd` — which was the last place a `.Rmd` computed what it displayed, the same
defect that moved `poly_sig_` into the script on 7 October. It costs the two documents that display
none of it three `grepl()` passes over `combined_df`; that is the price of the seam, and the
alternative is two definitions of the same table drifting apart, which is what the `decrease_shb`
misspelling cost the first time these calls were written out by hand. The **nine** prefixes are `filter_log_`, `txeco_post_`, `sig_overall_`,
`poly_sig_`, `int_effect_`, `peak_effect_`, `sig_by_bin_`, `overlap_tbl_` and `summary_tbl_`, and
all nine are built and assigned by the loop in `2_results_setup.R`. `poly_sig_` was the ninth,
added 7 October 2026: `poly_sig_all` used to be built inside `2_make_DART_results.Rmd` by looping
`summarize_poly_sig()` over `summaries_mod`, which made it the one place a document computed what it
displayed. Its rows now come back in alphabetical order rather than `summaries` order, because
`collect_obj_tables()` gathers via `ls()` — the same order as every other compiled table.

**Adding an objective means adding its rows to the input data, plus copying one section into
`2_sample_size_checks.Rmd`.** The setup loop runs over whatever `summaries` contains, so every
compiled table in `2_make_DART_results.Rmd` picks the new objective up with no chunk edited — that
much is unchanged by the split. What changed is that the per-objective *write-up* is no longer
generated: it is five static sections, so a sixth objective needs a sixth section pasted in (change
its `obj_nm` literal and renumber its chunk labels), or it will appear in the compiled tables with
no section describing it.

`summaries` is left as the unmodified split and `summaries_mod` carries the post-filter copies.
Every cross-objective table is therefore built on post-filter data — and on *unequally* filtered
data, since the thresholds differ by objective.

The hand-written `### Interpretation` section sits at the **end** of the driver, after the
`write_csv` chunk, with the horizontal rule just before it. Anything describing it as sitting ahead
of the generated sections is out of date.

## The two presentations of the interpretation text

Both presentations of the interpretation are now written:

- **Per objective** — the five `interp_text[['<objective>_<COVER>']]` vectors in
  `2_sample_size_checks.Rmd` (see the architecture note above). The `CLAUDE:` bullets there are
  built with `sprintf()` from the objects the section already computed, never typed in, so they
  cannot drift from the tables above them.
- **Across objectives** — `2_make_DART_results.Rmd`'s `### Interpretation`, which now opens with an
  `interp_stats` chunk (`echo = F`, no output) that computes the scalars the prose quotes, followed
  by plain-markdown bullets carrying short inline-R references. The chunk is the only computation in
  that section; the prose stays hand-written, which is what the section's own preamble promises. It
  resolves intended/unintended per row through `intended_dir_word()` rather than pooling an intended
  column across objectives, and its treatment ranking aggregates `summary_tbl_all` **within one
  objective at a time**. That ranking reproduces the per-section `res_tx$summary` percentages
  exactly (checked against all five objectives), so the driver can compute a per-objective covariate
  ranking without reaching into the sections.

## The interpretation document

`2_interpret_DART_results.Rmd`, added 10 October 2026 in response to KY's
`provided/analysis_modification_suggestions_08102026.pdf`. `2_make_DART_results.Rmd` was NOT
replaced — BEM asked for a new file — and the two are now parallel presentations of the same
analysis: the older one ordered by the quantity computed, this one by the four findings those
quantities support. It is the document the manuscript Results are written from.

Structure, following KY's proposed order: scope and terminology; (1) effectiveness differs among
objectives, with the `decrease_afg` compound-objective caveat; (2) treatment method as the major
determinant, with the `increase_shr` exception kept visible; (3) intended effects weaken with time,
resting on the year bins rather than on late magnitude peaks; (4) broader community responses, then
ecoregional variation with its sample-size qualification. Then the standing caveats, then a closing
section listing which of KY's nine proposed analyses remain open. **That closing list stays in this
document and is not carried into the manuscript.**

Four new figures, all in `plot_functions.R`, all reading their constants off `fig_conventions()`:

| Function | Figure |
| --- | --- |
| `plot_intended_dumbbell(int_effect_all)` | objectives on y ordered by intended rate, intended and unintended points joined by a segment whose DIRECTION carries the reversal, ratio and pixel count in right-hand text columns |
| `plot_tx_objective_heatmap(tx_tbl, obj_levels)` | treatment combination x objective, fill = intended rate, rate and count printed in each cell, rows ordered by mean rate, empty cells drawn differently from zero |
| `plot_year_bin_lines(sig_by_bin_all)` | intended and unintended rates by year bin, one panel per objective, shared y |
| `plot_nontarget_fingerprint(nontarget_all)` | significant increases above a zero line and decreases below, one panel per objective, free x |

Sample size is PRINTED rather than encoded as point size or dot area in the first two, deliberately:
the counts span an order of magnitude and more, and the reason to show them is to let a reader
discount a high rate on a thin cell, which needs the number rather than an area.

**Verified before the render and again after it.** All 18 chunks and all 11 inline expressions were
evaluated against tables rebuilt from the compiled CSVs; reading the resolved prose caught a false
superlative (`decrease_tre` called the best-sampled combination when `increase_pfg` is larger) that
no parse check or symbol scan would have found. Drawing the figures against the real tables caught
the two ggplot2 traps recorded under ## Figures. Both are the argument for step 2 of the
verification loop being a floor rather than a substitute.

## The source layout, with its provenance

The compressed table in `SKILL.md` carries file and role; this is the annotated version, kept for
the history each row records.

| File | Role |
| --- | --- |
| `2_results_setup.R` | **computes everything**: constants, the input read, the split, all three filters, and each objective's copy of the nine compiled tables. Sourced by all four `2_*.Rmd` files and by `3_make_linear_models.R`. **Renamed from `0_DART_setup.R` on 7 Oct 2026** — any note still naming the old file is stale |
| `2_make_DART_results.Rmd` | collaborator-facing results: terminology note, cross-objective direction checks, the tables and figures compiled across objectives, `write_csv`, cross-objective interpretation |
| `2_sample_size_checks.Rmd` | per-objective detail: five static sections, each grouped into five subsections and closing with its own hand-written interpretation |
| — | *(its name was queried three times — only two of its five subsection groups are sample-size material — and BEM settled it on 30 September 2026: the name stands. Do not re-offer `2_per_objective_detail.Rmd`.)* |
| `2_raw_result_graphs.Rmd` | reference only: the per-ecoregion bar panels, five sections, no tables. Split out because it is bulky — 78 of the project's 128 figures |
| `2_interpret_DART_results.Rmd` | **added 10 Oct 2026.** The same analysis organized by FINDING rather than by quantity computed, following KY's `analysis_modification_suggestions_08102026`. Four sections — effectiveness by objective, treatment method, temporal decline, community response and spatial heterogeneity — each with one figure, one table and `CLAUDE:` interpretation bullets. It is the document the manuscript Results are written from. Displays only; computes nothing |
| `helper_functions.R` | table/summary functions, sourced by `2_results_setup.R` |
| `plot_functions.R` | ggplot2 figure functions, sourced by `2_results_setup.R` |
| `_objective_block.Rmd` | **deleted** 30 September 2026, after figure parity was verified twice at 124. The old per-objective template; its content is the five written-out sections of `2_sample_size_checks.Rmd`. `TODO.Rmd` still cites it in 23 places, which is flagged in that file's header note rather than rewritten |
| `3_make_linear_models.R` | the pooled model stage: fits an lme4 ladder per objective and writes into the run directory. See ## The model stage |
| `3_report_lme4_models.Rmd` | collaborator-facing presentation of one model run; loads a run directory and fits nothing. **Renamed from `3_report_linear_models.Rmd` on 8 Oct 2026**; four cross-references in other sources were updated with it |
| `not_rerun/` | **added 8 Oct 2026** at BEM's instruction: `collate_DART.R`, `pull_DART_soils.R` and `weight_testing_summary.Rmd`. Nothing sources any of them, but `weight_testing_summary.Rmd` is cited in PROSE in seven places that now name a file at a different path — five identical no-weighting paragraphs in `2_sample_size_checks.Rmd`, one in `3_report_lme4_models.Rmd`, plus `0_README.R` and `TODO.Rmd`. Not updated; BEM has not asked |
| `archive/retired_functions.R` | `make_excl_table()` and `plot_all_DART_sig()`, moved out 7 Oct 2026 when a reachability check found nothing calling them. Nothing sources this file; it is a record |
| `TODO.Rmd` | task list with a review layer; `TODO` (plain text) is kept untouched |

## The three sample-size filters, in detail

1. **Sparse (treatment x ecoregion) cells** — `min_txeco_n`, a **named vector**, not a scalar;
   currently `c(default = 10, decrease_afg_AFG = 300, increase_pfg_PFG = 300, increase_shr_SHR =
   300, decrease_shr_SHR = 300)`. Resolved per section into `min_txeco_n_i` via
   `txeco_threshold()`.
2. **Depopulated levels** — `drop_depopulated` (logical, currently `TRUE`) removes a whole treatment
   or ecoregion level left below that *same* threshold once its sparse cells are gone, via
   `drop_depopulated_levels()`. Deliberately not a second threshold: one sample-size floor per
   objective rather than two to reconcile. It currently removes **nothing** on this data — after the
   cell filter the smallest surviving treatment is 75 pixels and the smallest ecoregion 16 — so it is
   a guard against a threshold change, not an active filter.
3. **Late-year truncation** — `min_year_n` (keyed the same way, currently `c(default = 10)`) with
   `year_trunc_metric`, applied by `truncate_late_years()`. Finds the first year since treatment
   below the threshold and drops it **plus every later year**, whether or not a later year clears
   the threshold again. Runs last, so the counts it tests are the ones the figures are drawn from.

`min_txeco_n` and `min_year_n` both resolve through one generic `keyed_threshold()`;
`txeco_threshold()` and `year_threshold()` are thin wrappers kept because the report prose refers to
them by name. A named entry keyed either by the full `summaries` element name or by the bare
objective wins over `default`.

**`year_trunc_metric` matters more than the threshold value.** `'significant'` (the default) counts
significant pixels in that year — the quantity the late-year problem is about, since
`mean_effect_by_year()` averages over significant pixels only. `'pixels'` is the exact analogue of
`min_txeco_n` and, at any threshold near 10, **truncates nothing at all** (the smallest per-year
total is 44). At the current setting the truncation cuts `decrease_afg` at year 27 and
`decrease_shr` at year 33 and leaves the other three untouched. What it still does *not* catch: it
counts across both directions, so a peak computed from a single significant pixel in one direction
can survive (`decrease_shr`'s positive peak does). A per-year x **direction** guard inside
`mean_effect_by_year()` is the sharper instrument and does not exist.
