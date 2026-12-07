# RestoreDART verification loop, in full

Read before exercising changed code: for the synthetic frame's limits, the
stubbing recipe that gets a synthetic frame through the `2_results_setup.R`
filtering loop, the undefined-object scan's project parameters, the staged
real-data route and its traps, and the recipe for exercising new prose against a
previous render. The staircase itself is in `SKILL.md`.

The whole pipeline is now verifiable without reading the 3.25 GB input or rendering anything, and
the hole that used to exist is closed: `out_dir` resolves into the granted `../analysis_outputs`,
so a render's CSVs reach the user. The staircase below is about cost, not capability — a
parse-check is sub-second and a render is three minutes:

0. **The static pass that catches structural rot.** Parse every source; build a **reachability
   graph** over `helper_functions.R` and `plot_functions.R` from the six roots
   (`2_results_setup.R`, `3_make_linear_models.R`, the three `2_*.Rmd` and
   `3_report_lme4_models.Rmd`), following call edges **between functions** as well as calls from
   the documents, and report anything unreachable; then run the undefined-object scan from
   `r-coding-conventions` over each file with its negative control. A clean scan reports only
   `$` components, dplyr data-mask columns and `::` namespace halves. This is what found the two
   functions now in `archive/retired_functions.R`, and it costs seconds. As of 8 October 2026 the
   expected result is **45 functions defined, 44 reachable from purled chunk code**. The 45th,
   `fmt_level_list()`, is reached ONLY from prose inline R, which `knitr::purl()` drops — so a
   scanner built on purled code alone reports it as orphaned and is wrong. Either feed the inline
   expressions into the reachability roots or treat that one name as a known exception; do not
   retire it. The seven roots are `2_results_setup.R`, `3_make_linear_models.R`, the four `2_*.Rmd`
   and `3_report_lme4_models.Rmd`.

1. **Always, after any edit** — `dart_check_rmd()` (no arguments: purls and parses both `.Rmd`
   files). Sub-second; catches an edit that leaves a file unparseable.
2. **Cheap, no permission needed** — `dart_source_helpers()` then exercise the changed function
   against `dart_test_frame()` (320 rows, the real 9-column schema, all five in-scope objectives).
   Note its limit for the truncation filter: it carries a flat 11-20 significant pixels per year
   across 10 years, so no threshold produces a *mid-series* truncation — below 11 nothing is cut,
   at 12 or above year 1 fails and `truncate_late_years()` raises its "nothing is left" guard. Use
   staged real data to see a real cut; the synthetic frame is for signatures and the guard.
   For a function that consumes a **compiled** cross-objective table, `dart_compiled_frames()`
   builds `peak_effect_all` and `sig_by_bin_all` from that frame the way the driver's
   `compile_tables` chunk does — enough to check signatures, facet layout and label placement.
   `dart_results_csv("peak_effect_year")` points at the real compiled table from the last render,
   which is what to use for real magnitudes.

   **`dart_test_frame()` cannot reach through the `2_results_setup.R` filtering loop.** Two
   pre-existing helpers break on it, both confirmed September 2026: `reduce_s0()` intersects an
   element's comma-separated `objective` strings and asserts the result is exactly one objective
   (`length(single_obj) == 1`), which fails whenever a synthetic element's rows all carry the same
   compound string; and `get_summary_DART_results()` fails with "wrong sign in 'by' argument" on a
   trimmed synthetic frame, where a histogram break sequence runs to a maximum below its start. To
   exercise the loop, stub both — the loop only ever reads `$input` and the three count tables off
   `get_summary_DART_results()`, and a `reduce_s0()` stub returning the `grp_*` columns is enough —
   and set `min_txeco_n <- c(default = 1)`, `min_year_n <- c(default = 1)` and
   `year_trunc_metric <- 'pixels'` in the sourced text, since the real thresholds (300 pixels for
   four of five objectives) exclude everything on 320 rows. That exercise does verify the new seam:
   all 40 flat objects assigned, all eight `collect_obj_tables()` prefixes returning the right
   shapes, and no loop variable leaking. It does NOT verify `filter_log_` or `summary_tbl_`
   numerically, since both are built from `reduce_s0()` output.

   **For a static check of the seam that needs nothing stubbed**, run the undefined-object scan
   from `r-coding-conventions` over each `.Rmd`. The project-specific parameters: the defining set
   is `helper_functions.R`, `plot_functions.R`, `2_results_setup.R` and the file itself; the prose
   carries ~250 inline expressions, which is where most per-objective references live; and the
   negative control is deleting one `.st$` unpack line and confirming the name is reported.

   For real-data behaviour without the 47-second full read, stage the five objectives' post-treatment
   rows once as per-objective CSVs (86k-609k rows each) and exercise the real functions against
   those. **Trap when staging from Python:** the `pandas.to_csv` boolean trap in
   `r-coding-conventions` bites here as an opaque "subscript out of bounds" from
   `get_summary_DART_results()` at `table(df$sig)[['TRUE']]`. Map `sig` to `'TRUE'`/`'FALSE'`
   before writing, and assert `is.logical(df$sig)` after reading.
3. **Only when the user asks** — `dart_read_input()` for the full file, or a render (recipe and
   measured cost in the standing rule at the top). Two things worth knowing before you start one:
   check a new figure against the **real** compiled table, not just `dart_test_frame()`, because
   label clipping and empty legend keys only appear at real magnitudes; and after the render you can
   pull any figure straight out of the self-contained HTML to inspect what actually shipped (recipe
   in `r-coding-conventions`).

Say so plainly when step 2 is skipped: the returned code is unexercised, and with the real data
unmounted a logic error will only surface when the user renders.

Installed and used: `dplyr` 1.2.1, `ggplot2` 4.0.3, `tidyr` 1.3.2, `knitr` 1.52, `rmarkdown` 2.32,
base `stats`, plus `readxl` 1.5.0.1 (stage 1 only) and `lme4` 2.0.6 / `Matrix` 1.7.5 (stage 3 only),
on R 4.5.3 with pandoc 3.11. **Not** installed: `kableExtra`, `sf`, `terra`, `patchwork`, `openxlsx`,
`writexl`, `lmerTest`, `broom.mixed`, `DHARMa`, `performance`, `emmeans`. Only `sf` blocks anything —
`AI_SPEI_data_for_DART/make_shp_chunks.R`, which is upstream of the climate inputs and whose outputs
already exist. House rule on adding a dependency: `r-coding-conventions`; `style_kable_rows()` above
is what following it looks like in practice.

## Exercising new prose against a previous render, without touching the input file

This is the cheap way to verify an edit that reads the section or compiled objects, and it caught a
real bug (see below) that a parse-check cannot:

1. Read the tables out of the last `2_sample_size_checks.html` / `2_make_DART_results.html` in the
   granted directory — those are pandoc tables, so strip `<script>` and `<img>`, split on `<h2-5>`
   to get the heading context, and regex `<th>`/`<td>` out. `pandas.read_html` is not available
   (no `lxml`), and installing one is not worth it for this.
2. Rebuild the objects as CSVs under the **internal** column names from the table above — the
   rendered labels have to be translated back, and getting that wrong is the most likely source of
   a false failure.
3. `source()` the new chunk body against them, then extract every `` `r ... ` `` inline expression
   from the prose and `eval()` each one, printing the result. Reading those 29 rendered values is
   what confirms the prose says what it means.

Verified this way on 30 September: all 25 per-objective bullets and all 29 inline expressions in the
driver. Confirm figure and table counts are unchanged on the next real render — the new
`interp_stats` chunk produces no output, so parity should still be 124 figures and 91 tables.
