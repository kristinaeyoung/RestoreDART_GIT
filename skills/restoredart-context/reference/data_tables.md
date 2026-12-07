# RestoreDART data and table dictionary

Read before writing code or prose that reads a column off a per-section or
compiled table (the rendered `kable` labels are not the internal names), and
before assuming anything about what is in `analysis_inputs/`.

## The curated `analysis_inputs` copy

**`analysis_inputs` is a curated 2.8 GB copy, assembled 7 October**, of the twelve files
`1_combine_filter_input_data.R` reads plus `provided/count_by_trt_methods.csv`. It mirrors the real
`RestoreDART_DATA` tree exactly, so repointing the script was a prefix substitution and nothing
else. Its own `0_README_analysis_inputs.txt` is the provenance record — read it before assuming
anything about what is in there. Two things it records that matter here: `analysis_inputs/results/`
now holds **only `tx_key_BEM.csv`**, which is an *input*, everything generated having moved to
`analysis_outputs` on 8 October; and the raw DART outputs (`RDATA_ID/` 34 GB, `RDATA_batch/` 20 GB,
`pixelwise_dart_results_25Feb2025/` 2.5 GB) were deliberately **not** copied, because the outputs of
`collate_DART.R` and `pull_DART_soils.R` were taken instead. Stage 1 onward can be re-run from
`analysis_inputs`; those two scripts cannot, which is why they are in `not_rerun/`.

## Column names the interpretation prose reads

Confirmed against `helper_functions.R` / `2_results_setup.R` — the `kable(col.names = ...)` labels in
the rendered document are *not* these names, which is the trap:

| Object (per section / compiled) | Columns |
| --- | --- |
| `int_effect` / `int_effect_all` | `objective`, `cover`, `n_pix`, `pct_sig`, `pct_sig_int`, `pct_sig_und` |
| `sig_overall` / `sig_overall_all` | `objective`, `cover`, `n_pix`, `pct_sig`, `pct_sig_pos`, `pct_sig_neg` |
| `sig_by_bin` / `sig_by_bin_all` | `objective`, `cover`, `year_bin` (factor `1-5`/`6-10`/`11-15`/`16+`), `n_pix`, `mean_pct_sig`, `mean_pct_sig_pos`, `mean_pct_sig_neg` |
| `peak_effect` / `peak_effect_all` | `direction`, `peak_year`, `peak_effect`, `peak_se`, `peak_n_pix`, `is_censored` (+ `objective_cover` prepended when compiled) |
| `res_obj` / `res_tx` / `res_eco` (`$summary`) | the group column (`objective` / `tx_coarse` / `us_l4name`), `n_pix`, `n_sig`, `pct_sig` — sorted descending by `pct_sig`, and `pct_sig` is the **intended** rate |
| `overlap_tbl` / `overlap_tbl_all` | `objective`, `cover`, `co_occurring_objective` (first row `'none'`), `n_pix`, `pct_pix` |
| `filter_log` / `filter_log_all` | `objective`, `cover`, `min_txeco_n`, `n_combo_excluded`, `n_tx_depop`, `n_eco_depop`, `min_year_n`, `year_trunc_at`, `n_year_dropped`, `pct_pix_lost`, `n_tx_dropped`, `n_eco_dropped` |
| `summary_tbl` / `summary_tbl_all` | `n_time_objective`, `pct_time_objective`, `objective`, `cover`, `tx_coarse`, `n_time_treatment`, `pct_time_treatment`, `us_l4name`, `grp_n_pix`, `grp_n_poly`, `grp_n_sig`, `grp_n_sig_int`, `grp_n_sig_uni`, `grp_perc_int`, `grp_perc_uni` |
| `time_summary_by_tx` / `_by_eco` | `tx_coarse` / `us_l4name`, `n_polygons`, `mean_year_max`, `sd_year_max`, `min_year_max`, `max_year_max`, `pct_censored_max` |

`collect_obj_tables()` prepends `objective_cover` **only** to tables that lack an `objective` +
`cover` pair, so `peak_effect_all` has it and the others do not. `grp_perc_int` is a share of
*significant* pixels while `res_*$summary$pct_sig` is a share of *all* pixels — do not mix the two
denominators. A section's objects are all assigned before its `_interp` chunk runs, so that chunk
can read `int_effect`, `sig_by_bin`, `peak_effect`, `res_tx`, `res_eco`, `overlap_tbl`,
`time_summary_by_tx`, `.st`, `int_word`, `uni_word` and `min_txeco_n_i` directly.

## The compiled `summary_table`, and the retired template mapping

**The `table_restoredart_template.xlsx` mapping is gone (30 September 2026, BEM's call: the template
had exceeded its usefulness).** `summary_template_map()`, `map_summary_to_template()`, the reshaped
`2_DART_results_summary_table_template.csv` and all the prose describing them were removed;
`write_csv` now writes **nine** tables, not ten, and the spreadsheet file is not in either grant.
The compiled `summary_table` is the working draft of the deliverable in its own right, and its
fifteen columns are defined in a bulleted list immediately above the `summary_table` chunk of
`2_make_DART_results.Rmd` — that list is now the definition of the reporting table, so keep it
current if the table changes. Two definitional points it records, both easy to get wrong:
`grp_perc_int` / `grp_perc_uni` are shares of **significant** pixels (denominator `grp_n_sig`), not
of all pixels, despite rendered labels that read "% Significant Pixels (Intended)"; and a cell with
no significant pixels divides 0 by 0, so those two cells are blanked with
`options(knitr.kable.NA = '')` around that `kable()` (`is.na(NaN)` is TRUE, so the NA substitution
covers NaN) rather than rendering a literal `NaN` — two `decrease_tre` rows do this in the current
draft. The share-of-all-pixels form (`grp_perc_sig`) is computed inside `reduce_s0()` but
deliberately not carried into the table.
