# RestoreDART figure conventions, in full

Read before adding or editing a figure function, changing `fig_conventions()`,
or reinstating a removed figure. The operative rules are summarised in
`SKILL.md`; what follows is the full inventory and the per-figure history.

- **`fig_conventions()` in `plot_functions.R` is the single source of the figure conventions.** It
  takes no arguments and returns a named list, and every figure function in that file opens with
  `fc <- fig_conventions()` and reads its values off it — so the list is the operative definition
  of the conventions, not a description of one, and a figure cannot drift from it without the drift
  showing up as a literal sitting in the plotting function. Groups: `$col` (nine role-named
  colours, including `$seq` — a three-step grey ramp `c('grey20','grey40','grey60')` added 7 Oct 2026
  for an unordered multi-level fill, because `$mid` is grey90 and cannot carry a white
  `$label_inside` label), `$size` (theme sizes in **points**: `strip_text` 8, `axis_text_small` 7; geom sizes in
  **mm**: `label_n` 2.2, `label_n_total` 2.5, `label_peak` 2.3, `label_tile` 2, `point` 1.6,
  `point_open` 2.4, `pointrange` 0.6), `$dir` (`$lab` keyed `pos`/`neg`, `$levels`, and `$pal`
  keyed by the two direction labels), `$line`, `$alpha`, `$lab` (`n_prefix`, `dir_legend`,
  `sig_legend`, `pct_sig_y`) and `$theme` — three ready-made theme objects: `base` (`theme_bw()` +
  black axis text), `facet` (`base` + 8 pt black strip text) and `facet_legend` (`facet` + bold
  legend title). Read from the list rather than writing a literal, and add an entry only once a
  second figure needs it. The three label sizes are deliberately not collapsed into one — they
  differ by what the label must fit into. Per-figure scale expansions, dodge and error-bar widths
  and the inside-label height floor are deliberately left in their figures, each being tuned to one
  figure's own label geometry.
- **`$int` is a SECOND palette, added 10 Oct 2026, and is not interchangeable with `$dir`.**
  `$dir` carries raw sign (red/blue); `$int` carries intent — `$col$int` `#1b7837` green for
  Intended, `$col$uni` `#762a83` purple for Unintended, from PRGn, with `$int$lab`, `$int$levels`
  and `$int$pal` mirroring the `$dir` group and `$lab$int_legend` / `$lab$pct_int_y` alongside.
  They are kept apart because the two distinctions are not the same one: a `decrease_*` objective's
  intended effects are its NEGATIVE ones, so reusing red/blue for intent would make one colour mean
  opposite raw signs in two panels of the same document.
- Direction colours are fixed across every figure: `#b2182b` significant-positive, `#2166ac`
  significant-negative, as `fig_conventions()$col$pos` / `$col$neg`. `DART_COL_POS` /
  `DART_COL_NEG` in `kernel.R` are **mirrors** of those two — literals because a sidecar cannot
  compute a top-level value — and `dart_check_conventions()` re-checks that the two sides agree.
- Six figures in `helper_functions.R` are **not** on `fig_conventions()` yet: the four in
  `get_summary_DART_results()`, the fill-bar in `compare_related_directions()` and the ranked bar in
  `summarize_sig_effect()` still inline `theme_bw() + theme(axis.text = element_text(color =
  'black'))` and `fill = 'grey35'`. They agree with `$theme$base` and `$col$neutral` by value, so
  nothing looks wrong; converting them is a mechanical follow-up nobody has asked for.
- `plot_mean_effect_year()` takes `peak_effect` (the `peak_effect_year()` table) plus
  `show_peak_labels`, so the dashed peak lines can never disagree with the printed peak table —
  the house rule that annotation data is an argument, applied here.
- A figure drawn from a **compiled** table gets one panel per objective x cover response via
  `facet_wrap(~ obj_lab)` on a **shared** y axis — free scales defeat the point, which is comparing
  objectives. The ggplot2 traps these compiled figures hit — `drop = FALSE` on a flag scale, `NA` in
  an error-bar column, per-row `vjust`, axis expansion for edge and rotated labels — are written up
  in `r-coding-conventions`. Two project-specific notes on them: the `NA` SE case here is a peak
  backed by a single significant pixel, and `plot_mean_effect_year()` is the function that already
  handles it by substituting 0.
- **Two traps found on 10 Oct 2026 by drawing the new figures against real tables**, neither
  reachable from `dart_test_frame()`. First, `year_bin` is a factor when it comes from
  `2_results_setup.R` but plain **character** when a table is read back from the written `.csv`, and
  the labels sort alphabetically to `1-5, 11-15, 16+, 6-10` — which draws a temporal line that rises
  at the end and inverts the figure's whole claim. `plot_year_bin_lines()` and the interpretation
  document's stats chunk both recover the order by sorting on the leading integer of each label;
  never use `levels(factor(x))` on that column. Second, a compiled figure facetted on a categorical
  axis whose categories differ **by panel** (the non-target responses) needs `scales = 'free_x'`, or
  ggplot draws an empty slot for every category the panel does not have and it reads as a zero; the
  y axis stays shared.
- Where intent differs **between panels** (a `decrease_*` and an `increase_*` objective on one
  figure), do not try to carry it in the stacking order the way `plot_sig_direction_stacked()`'s
  `reverse_stack` does for a single objective. Fix the order, let the fill mean the raw sign only,
  and let the panel strip name the objective — then say so in the caption.
- Sample-size labels come from `fig_conventions()$lab$n_prefix`.
- Every figure is followed by a bold `**Figure.**` paragraph naming the X axis, Y axis, and all
  groupings (fill/colour/facets), plus what any error band represents. Where a figure carries two
  levels of sample-size label, the caption explains why the numbers do not sum to each other.
- `plot_sig_direction_stacked` is considered a good figure — leave its design alone apart from label
  tweaks.
- **`plot_functions.R` defines eighteen objects** as of 10 October 2026, and `helper_functions.R`
  twenty-seven; all are reachable from the live documents. Four of the eighteen are the
  interpretation figures added with `2_interpret_DART_results.Rmd` —
  `plot_intended_dumbbell()`, `plot_tx_objective_heatmap()`, `plot_year_bin_lines()` and
  `plot_nontarget_fingerprint()` — and `summarize_intended_by_group(summary_tbl_all, group_col)` is
  the helper behind two of them, giving the pixel-weighted intended rate by `tx_coarse` or
  `us_l4name` within one objective. Six of the eighteen are the model-stage
  figures added with `3_make_linear_models.R`: `plot_model_resid()`, `plot_model_scale_location()`,
  `plot_model_qq()`, `plot_model_ranef_qq()`, `plot_model_coefs()` and `plot_model_varcomp()`. The
  first four take a **data frame** (`fitted`/`resid`, or `as.data.frame(ranef(fit))`) rather than a
  fitted model, which keeps `lme4` out of `plot_functions.R` and leaves subsampling to the caller —
  a saved ggplot object carries its own data, so plotting every residual would make the run's
  `.Rdata` slower to load than the models are to refit.
- `plot_model_coefs()` uses `lo`/`hi` columns when the caller supplies them and only falls back to
  `estimate ± ci_mult * se` when it does not, so an asymmetric profile or bootstrap interval is
  never silently symmetrised. Its panels use a **free** y scale and a shared x scale — the opposite
  of the usual compiled-figure rule, and deliberate: objectives do not share terms, but the estimate
  axis is the quantity being compared.
- `plot_eco()` and `plot_tx()` have been **deleted** (September 2026, at the user's instruction).
  Neither `.Rmd` ever called them and both failed at draw time with "object 'us_l4name' not found",
  faceting via `facet_wrap(~ get(col))`, which no longer resolves against the data. No report prose
  was added, because they produced nothing the report ever showed. **Keep the lesson:**
  `plot_all_DART_time()` carried the same `facet_wrap(~ get(tx_col))` until 7 October 2026 and is
  now `facet_wrap(vars(.data[[tx_col]]))`. It had always drawn correctly — ggplot2 evaluates facet
  variables in a data mask that `get()` can reach — so that one was fragility, not breakage.
- The polygon-count histogram in `get_summary_DART_results()` had 39 crammed integer breaks before
  being thinned to ~15 via `ceiling(max / 15)` — the break-thinning pattern in
  `r-coding-conventions`.
- The year x treatment x ecoregion heatmap (`plot_all_DART_sig()`, "Where are treated areas
  significantly shifting?") has been **removed** from every per-objective section: with five
  objectives and up to 28 ecoregions each it was one dense panel grid per objective, and the bar
  panels below carry the same information on directly readable axes. The function now lives in
  `archive/retired_functions.R` (moved 7 October 2026), so sourcing that file and restoring one call
  at the top of the `raw-N_1` chunk brings it back. Do not reintroduce it without being asked.

**Two ggplot2 traps found on the model figures, both of which render without error.**
`position_stack()` in a `geom_text` layer filtered to the labellable segments re-stacks only those
rows and misplaces every label — precompute `lab_y` on the full table with
`ave(pct, grp, FUN = \(pp) sum(pp) - (cumsum(pp) - pp/2))` and map `aes(y = lab_y)`. A factor
ordered by first appearance across a compiled table interleaves terms between `facet_wrap` panels
with `scales = 'free_y'` — order levels by each term's mean position within its own group.
