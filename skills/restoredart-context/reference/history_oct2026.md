# RestoreDART: the October 2026 review and first full run

Dated history. Read when a defect looks familiar, when deciding whether a check
can catch a class of error, or before quoting a stage cost or a model-run result.

## The October 2026 pipeline review

A full review on 7 October 2026 fixed five defects and left three findings open at BEM's direction.
Recorded here because each cost a scan to find and none would surface in a parse check.

**Fixed, all verified against synthetic frames and unchanged in value where the old code worked:**

1. `print_summary_name()` used `paste(a, b, collapse = '_')` where it needed `sep = '_'`. `collapse`
   on a length-1 result does nothing, so the separator was never applied, and `paste()`'s default
   space separator compounded it: every `###` section heading rendered as
   `cover:  AFG , objective: decrease afg`. It now reads `cover: AFG, objective: decrease_afg`.
   This also retires the hazard noted in `summarize_intended_effect()` about a space-separated form
   unsafe to pass to `get_intended_sign()` — type 4 now returns the real key, and is used nowhere.
2. `reduce_s0()` returned a **grouped** tibble (`.groups = 'drop_last'` on a four-column
   `summarise`), so any later `mutate()` computed per group — a share-of-total column returned 1 for
   every row. Now `'drop'`.
3. `reduce_s0()` reimplemented the intended-sign mapping by splitting the objective string, making a
   second source of truth that `summarize_sig_effect()`'s own comment already claimed did not exist.
   It now calls `get_intended_sign()`.
4. `get_summary_DART_results()` used `table(sig)[['TRUE']]`, which errors with "subscript out of
   bounds" when no pixel is significant — the opaque failure the staged-data check hit. Now
   `mean()` of the logical. The same expression held two assignments **inside** a `c()` call,
   leaking `pix_sig_pos` / `pix_sig_neg` into the function body as a side effect.
5. `plot_all_DART_time()`'s fragile facet (above).

**Open, each needing BEM's call and each deliberately not acted on:**

- **`split_by_objective()` selects rows with `grepl(i_obj, objective)`**, and
  `compare_related_directions()` the same — substring matching on the comma-separated objective
  list. Verified safe on the current eight-name vocabulary (no name is a substring of another, none
  carries a regex metacharacter), and BEM has confirmed the dataset will not change, so this stays.
  It would silently over-match a name like `decrease_afg_v2`; the fix would be to split the list and
  test membership.
- **`summarize_sig_effect()`'s pairwise Fisher block** (~28 lines) is dead in the live pipeline.
  BEM's ruling: it may remain as long as `run_pairwise = FALSE` is the default, which it now is.
- The `2_sample_size_checks.Rmd` review notes in `TODO.Rmd` are stale twice over (they cite the
  deleted `_objective_block.Rmd` in 23 places, and any label above `_16` has moved). Not asked for.

## The first full pipeline run, 7–8 October 2026

The first end-to-end execution of the pipeline in this environment, at BEM's explicit instruction.
Stage 0 (the DART fits) is HPC-resident and was not run; everything from the input build to the
model report was. **This does not relax the standing rule at the top of this file** — it makes the
costs known, so the rule can be followed with a number attached.

| Stage | Wall | Peak RSS | Outcome |
| --- | --- | --- | --- |
| `1_combine_filter_input_data.R` | 7:54 | 15.9 GB | wrote the 3.1 GB stage-1 CSV |
| the three `2_*.Rmd` | 2:10 / 2:09 / 2:32 | 3.51 GB each | 124 figures, 91 tables, 9 CSVs |
| `3_make_linear_models.R` | 6:46 + 4:14 | 9.3 / 12.8 GB | 35 fits, then post-processing |
| `3_report_lme4_models.Rmd` | 0:22 | 1.10 GB | 6.5 MB HTML |

**Stage 1 is exactly reproducible.** The rebuilt CSV is byte-for-byte identical to
`1_combined_filter_input_data_06192026.csv` — MD5 `5aa00308d88c357b26bc62d59b436b7e`, 9,094,508
rows, 30 columns. That also settles which objectives spreadsheet is behind the existing report:
`MARCH2025_OBJECTIVES_04052026.xlsx`, the one the script reads, out of four date-stamped copies.
**Figure and table parity held exactly** at 124 and 91, confirming the invariant against real data
rather than against a previous render.

### Two defects the run found, both fixed

Both are in the LRT block of `3_make_linear_models.R`, and **neither can surface without a real
fit** — no parse check, synthetic frame or static scan reaches them. This is the concrete argument
for why the step-2 synthetic checks are a floor and not a substitute.

1. **`av$deviance` is NULL against lme4 2.0.6**, which names that column `-2*log(L)`. `round(NULL, 2)`
   raises an error rather than returning an empty column, so the script died *after* paying for all
   35 fits. Now resolved by name against both spellings with a `stopifnot`.
2. **`unname(mf$fits)` left lme4 nothing to deparse**, so it warned "failed to find model names" and
   labelled the rows `MODEL1`..`MODEL7`. `model.names = names(mf$fits)` is now passed explicitly.

**The `.rds` guard is what made the fix cheap**: `if (!file.exists(mod_fl))` means a post-processing
failure costs only the ~4 min post-processing pass on re-run, not the ~7 min of fitting. Keep it.

### What the run produced, and what to be careful about

`RestoreDART_model_run_10072026`, `allpix` tag. All 35 fits converged — `n_singular` 0,
`n_conv_warning` 0, nloptwrap throughout, no rung trimmed — and **`m6` is the lowest-AIC rung for
all five objectives**. Sample sizes (`n_row` / `n_poly` / `n_pixel` / `n_eco`): `decrease_afg_AFG`
84,175 / 104 / 623 / 14; `increase_pfg_PFG` 605,946 / 539 / 4,548 / 22; `increase_shr_SHR`
285,880 / 386 / 939 / 19; `decrease_shr_SHR` 186,596 / 61 / 4,560 / 8; `decrease_tre_TRE`
556,499 / 453 / 4,557 / 15.

Two findings worth carrying rather than re-deriving:

- **The variance partition is not one story.** `decrease_tre` puts 48.1% at pixel-within-polygon and
  only 15.6% in the residual; `decrease_afg` puts 51.4% in the residual. Do not summarise them
  together.
- **The posterior predictive check flags over-dispersion in all five.** Observed IQR falls below the
  200-simulation interval every time (`ppd_p` 0.005, the floor 200 simulations can return), while
  `sd` is far less extreme (0.0149–0.4229) — a mismatch in the *shape* of the residual distribution
  rather than its scale. This is an `allpix` run, so it is **not** the `sig_only` bimodality the
  script warns about, and it is unexplained.

**`sig_only = TRUE` has never been run**, and it is the setting whose magnitudes are comparable with
the three `2_*` documents. Nor has the `m7` random-slope rung. Both would share the same dated run
directory under a different `run_tag`.

### Cost probing before a big fit

Before committing to the full ladder, a throwaway probe measured it: all ten probe fits, including
`m6` on 403k rows, finished in roughly 40 s of a 3:26 wall, the rest being the setup source (117 s)
and the covariate read (49 s). That is what made the full run obviously affordable. The probe script
is not in the repository. Two notes if you write another: `lmer`'s cost here is driven by the number
of `polygon:pixel` levels rather than by row count, and a timer written as `tt <<- ...` inside
`withCallingHandlers({...})` silently fails — `<<-` skips the function frame the block is evaluated
in, so every timing came back `NA`.

## Measured render costs, per document

| Document | Wall | Peak RSS | HTML | Figures | Tables |
| --- | --- | --- | --- | --- | --- |
| `2_make_DART_results.Rmd` | 128 s | 3.52 GB | 1.43 MB | 6 | 11 |
| `2_sample_size_checks.Rmd` | 129 s | 3.51 GB | 4.20 MB | 40 | 80 |
| `2_raw_result_graphs.Rmd` | 154 s | 3.51 GB | 8.41 MB | 78 | 0 |
| `2_interpret_DART_results.Rmd` | 128 s | 3.51 GB | 1.33 MB | 4 | 8 |
| pre-split single document | 178 s | 3.6 GB | 12.75 MB | 124 | 95 |

Measured September 2026 and **re-measured on the full 7 October run, which reproduced them** (130 s,
129 s, 152 s at an identical 3.51 GB peak). Treat the table as current.

**Parity is 128 figures and 99 tables** as of 10 October 2026, when `2_interpret_DART_results.Rmd`
added 4 and 8: 6 + 40 + 78 + 4 = 128 and 11 + 80 + 0 + 8 = 99. The three older documents are
unchanged, so 124 and 91 still holds for them and is what to check if the new document is not being
rendered. Do not treat any earlier figure (95, or the inflated 99 for the pre-split document) as a
target; treat any *unexplained* change in either count as the signal. `2_raw_result_graphs.Rmd`
carries the per-ecoregion loop (`raw-N_1`) and therefore 78 of the figures — that loop draws one
figure per surviving ecoregion per objective, so the figure count is a function of the filter
thresholds and is worth reconciling after a threshold change. Counting tables in a rendered HTML
needs the `<script>`-stripping caveat from `r-coding-conventions`.

## Counts and layouts as they stood before the 19 October reorganization

Parked here when `SKILL.md` was split into `reference/` files, so no fact was lost with the
condensing.

So ~6 min 51 s for the three against ~2 min 58 s for the one, the difference being two further
**Parity moved to 128 figures and 99 tables on 10 October 2026**, when
`2_interpret_DART_results.Rmd` was added with 4 figures and 8 tables: 6 + 40 + 78 + 4 = 128 and
11 + 80 + 0 + 8 = 99. The three older documents are unchanged, so the 124/91 split below still
holds for them and is what to check if the new document is not being rendered.

**Figure parity held at 124 and was the invariant worth checking; the table count was
deliberately 91, not 95.** The interpretation round removed ten tables (the pre-filter counts by
treatment and by ecoregion, two per section) and added six (a one-row filtering summary per section
plus the consolidated one), so 11 + 80 + 0 = 91. Do not treat 95 as the target any more; treat any
*unexplained* change in either count as the signal. Parity was verified twice against the pre-split
document before that: at the
two-document split and again after the regrouping: 6 + 40 + 78 = 124 figures and 11 + 84 + 0 = 95
tables, matching the pre-split document exactly. `2_raw_result_graphs.Rmd` carries the per-ecoregion
loop (now `raw-N_1`) and therefore 78 of the 124 figures and none of the tables. That loop draws one
figure per surviving ecoregion per objective, so the figure count is a function of the filter
thresholds and is worth reconciling after a threshold change (it fell from 145 when the
significantly-shifting heatmap was removed and `min_txeco_n` was raised).

Near-term deliverable priorities: settle the time-effect results. The standing "split the models
into their own document" task was **discharged on 7 October 2026** — see ## The model stage; it was
neither a split of the report code nor an import, but a new stage written against KY's archived
ladder. **Publication-quality figures are explicitly de-prioritised.**

Before this, `analysis_outputs` was flat: the CSVs, the logs and an empty `figures/` at the top
level, with the model stage writing its own `RestoreDART_model_run_<stamp>/` beside them. The two
halves of one run were in different places and nothing recorded that they belonged together.
`analysis_outputs/0_README_analysis_outputs.txt` carries the layout and the history.

## Standing results picture, `10072026` run (before the decrease_tre threshold change)

Intended vs unintended % of post-filter pixels: `decrease_tre` 25.6 / 4.6 on 556,499 px, 38.1% of
pixels assigned to that objective alone (the only near-independent sample); `increase_pfg` 20.7 /
3.8 on 605,946; `increase_shr` 14.9 / 8.6 on 285,880, only 0.9% solo (89.0% shared with
`increase_pfg`); `decrease_shr` 10.3 / 4.7 on 186,596; `decrease_afg` 5.4 / 22.7 on 84,175 — the
objective that ran opposite to intent, in every year bin.

- **Treatment:** the top treatment always involves seeding, mechanical vegetation removal or soil
  disturbance (`decrease_tre` `seeding;vegetation removal` 51.4%, `increase_pfg` same 39.9%,
  `increase_shr` `soil disturbance` 32.2%, `decrease_shr` `seeding` 24.1%, `decrease_afg`
  `vegetation removal` 14.1%); `prescribed burn` alone ranks near the bottom wherever it appears
  (10 of 11, 11 of 13, 10 of 12, 11 of 12). Rankings are within-objective, so unequal thresholds do
  not affect them.
- **Time:** the overall and the intended significance rates fall in every successive year bin for
  all five objectives, the intended rate ending at 38-61% of its years 1-5 value. The unintended rate
  ends HIGHER only for `decrease_tre` and `increase_pfg` (intended:unintended 12.3:1 -> 1.7:1 and
  7.9:1 -> 1.8:1), so "effects regress over time" is right for those two and wrong for the rest.
  Peak-magnitude timing is the weakest evidence: 4 of 10 compiled peak rows rest on fewer than 50
  significant pixels, and only one (`increase_pfg` positive, year 33) is flagged censored.
- **Ecoregion:** extreme rates sit on very small cells (High Elevation Carbonate Mountains tops both
  increase objectives on the same 1,974 pixels).

All of these move when `decrease_tre`'s `min_txeco_n` is raised; re-derive before quoting.

