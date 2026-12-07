# RestoreDART model stage, in full

Read before editing `3_make_linear_models.R` or `3_report_lme4_models.Rmd`, or
before citing Bates et al. (2015) by page and paragraph.

## The stage

**Added 7 October 2026. The earlier claim that no model code lives here is obsolete.** Two files at
the repository root, in the same compute-in-script / display-in-document seam the `2_*` documents
use:

- **`3_make_linear_models.R`** — sources `2_results_setup.R` (so the thresholds, the objective split
  and the three filters keep exactly one definition), joins the covariate columns on in a second
  read, fits a ladder of `lme4::lmer()` models per objective, and writes a dated run directory.
- **`3_report_lme4_models.Rmd`** (renamed from `3_report_linear_models.Rmd`, 8 October 2026) —
  loads one run directory and presents it. Fits nothing; a re-render costs ~23 s and cannot change a
  result. `run_dir` defaults to the most recent dated directory, with a commented-out literal above
  it for pinning the report before circulating it. Its structure was reworked on 8 October: see
  ## The model report's structure.

**The input CSV is still the DART stage's output, not a model's.** `effect` is a pixel-level
BSTS/DART estimate and `sig` is its interval excluding zero, so the file is the *input* to this
stage. Everything the three `2_*` documents report remains a **descriptive synthesis of pixel-level
DART results**; the pooling happens only here.

**The specification follows KY's ladder** in `archive/3_preliminary_analysis.R` and
`archive/MIXEDMODEL_modeling_03March2025.R`, with the columns remapped: `point.effect`→`effect`,
`YearSinceTrt`→`year_diff`, `PolyID`→`polygon`, `target_id`→`pixel`,
`combined_TREATMENT_ASSIGNMENT`→`tx_coarse`, `Aridity`→`aridity`, `SPEI`→`spei`. Seven nested rungs
`m0`–`m6` (variance partition, then `year_diff`, `tx_coarse`, `aridity`, `spei`, `us_l4name`,
`mean_cover_5YBT`), random effects `(1 | polygon/pixel)`, `REML = FALSE` throughout so the
likelihoods are comparable across differing fixed effects. An optional `m7` adds
`(year_diff || polygon)`.

**Constants that change the question, not just the estimate:**

- `sig_only` — `FALSE` fits every post-filter pixel and estimates the **average effect**; `TRUE`
  fits only significant pixels and estimates the **average effect among detected effects**, which is
  the quantity the `2_*` documents report throughout. These are different estimands, not rival
  estimates: a difference between the two runs is not a disagreement to resolve. A `TRUE` run's
  residuals are bimodal by construction, since the sample is selected on the outcome and its two
  tails are selected in opposite directions.
- `n_poly_sub` — polygons sampled per objective, `NA` for all. `(1 | polygon/pixel)` carries a
  random-effect level per pixel and the larger objectives bring ~600k, so set a few hundred for an
  exploratory pass before trusting a full fit.
- `ci_method` (`'Wald'`), `n_ppd`, `fit_random_slope`, `n_resid_plot`.

**Output goes to the run directory the setup script defines** — `3_make_linear_models.R` no longer
derives one of its own. It used to build `out_dir/RestoreDART_model_run_<format(Sys.Date())>/`, which
put the model stage beside the render stage rather than with it and dated it by the day the fits
happened rather than by the run they belong to; those are the same thing only until a
post-processing failure is fixed the next morning. Both `sig_only` settings share the directory and
are told apart by `run_tag` (`allpix` / `sigonly`) in every filename. Nine CSVs
(`3_DART_model_{manifest,sample,convergence,aic,lrt,sequential,coefs,variance,ppd}_<tag>.csv`), the
fits as `.rds`, one `.png` per figure, and one `3_model_plots_<tag>.Rdata` holding the whole named
list of ggplot objects. The manifest records the flag settings, the inherited thresholds, the input
filename and the R/lme4 versions, so a run directory is self-describing — `ppd` is the one optional
file, absent when `n_ppd` is 0, and the report document handles its absence.

**The lme4 paper is the source for the inference choices.** BEM supplied Bates, Mächler, Bolker &
Walker (2015, JSS 67(1)) as `lmer.pdf` — now at **`references/lmer.pdf`**, re-shared 8 October 2026
after being lost with `claude_visible` — and the following are taken from it rather than invented: likelihood ratio tests via `anova()` on the ladder are the recommended route to an
inferential statement, since lme4 omits p values on fixed effects deliberately (§5.2.5); `confint()`
offers Wald, profile and bootstrap intervals, of which only Wald is affordable at this sample size
(§5.2.6); `isSingular()` reports a boundary fit, which lme4 is built to represent rather than fail
on, while an optimizer warning matters more because its usual cause — badly scaled predictors — is
already ruled out by centring and scaling the covariates (§4); the scale-location and random-effect
Q-Q diagnostics, the latter testing a normality assumption no residual plot touches (§5.2.3); the
posterior predictive check via `simulate()` (§5.2.3); and the ratio-scale caveat that makes
`(year_diff || polygon)` legitimate (Table 2).

**Dependency note: `lme4` 2.0.6 and `Matrix` 1.7.5 ARE now installed** (conda `r-lme4`, 7 October
2026), and the whole stage has been run end to end — this supersedes the earlier note that nothing
involving a real fit had ever been exercised here. Running it immediately found two defects that no
parse check or synthetic frame could reach; see ## The first full pipeline run.

## The model report's structure

`3_report_lme4_models.Rmd` was reworked on 8 October 2026 at BEM's direction. The changes that
constrain future edits:

- **The ladder's formulas open `## Model comparison`**, ahead of the AIC table, rather than sitting
  after the sequential decomposition where they used to be.
- **AIC and the likelihood ratio test are defined for a reader who knows neither**, in two
  bold-lead-in paragraphs, plus a *Which models to use for inference* paragraph. The substantive
  point in it is worth keeping: inferential claims come from the LRT table, not the coefficients,
  and because the displayed model was chosen by AIC **on the same data**, a test of a term that
  drove the selection is optimistic.
- **The convergence section collapses when there is nothing to report.** `conv_any` is set once in
  the setup chunk and gates both the explanatory prose (a character vector emitted by inline R) and
  the table (`eval = conv_any`). A clean run shows one line; a future run that is not clean expands
  the section by itself. Note that `knitr::purl()` reports `object 'conv_any' not found` when
  parse-checking, because it evaluates chunk options without running the setup chunk — harmless, but
  do not mistake it for a real failure.
- **The fixed-effects coefficient figure was removed** as too dense (up to 54 terms on one
  objective). `3_make_linear_models.R` still builds and saves it as `3_model_coefs_all_<tag>.png`,
  and `plot_model_coefs()` is unchanged — so it is available, just not displayed. Figure count went
  22 → 21. Do not reinstate it without being asked.
- **The fixed-effects table gained an `Excludes 0` star column with bold rows**, driven by
  `mf_coefs$excludes_zero <- sign(lo) == sign(hi)` set in the setup chunk. The prose is explicit
  that this is not a p value and that with 147 rows some intervals would exclude zero by chance.
- **Six grouped tables carry rules between objectives** via `style_kable_rows()` — `aic`, `lrt`,
  `sequential`, `variance`, `coefs` and `ppd`, giving 24 rules on five objectives. All six were
  switched to `format = 'html'` for it.
- **The variance-partition table was kept**, having been assessed against BEM's "remove it if
  redundant with the figure". It is not: the figure plots only percent of total, while the table
  carries variance and SD in the response's own units, and SD is the column to quote from. A
  paragraph in the document explains the division of labour.
- **Seven per-section `*Reference.*` lines plus a `## References` section**, citing Bates et al.
  (2015) by page and paragraph. The convention, stated in the document: printed journal pages
  coincide with the PDF's, and a paragraph number counts body-text paragraphs on that page, not
  counting headings, displayed equations, code blocks or captions.

### The lme4 paper's page map

Established 8 October 2026 by reading `references/lmer.pdf`; the paper's own internal
cross-references confirm the section numbering. Use these rather than re-deriving them:

| Claim | Section | Location |
| --- | --- | --- |
| Frame inference as a likelihood ratio test via `anova()` | 5.2.5 | p. 35, para. 4 |
| Why no p values — not t or F distributed at finite n | 5.2.5 | p. 35, para. 2 |
| Chi-squared as difference in deviance; the ML-refit justification | 5.2.4 | p. 35, para. 1 |
| Constrained parameterisation to allow singular fits | 4 | p. 25, para. 3 |
| PLS failures seen only on badly scaled problems | 4 | p. 25, para. 2 (restated para. 5) |
| `anova()` on one fit → sequential F; "informal assessment" | 5.2.4 | p. 34, paras. 1 and 2 |
| The three `confint()` methods | 5.2.6 | p. 35, para. 6 |
| Worked CI comparison — 26% width difference, on a random-effect correlation | 5.2.6 | p. 36, para. 1 |
| Posterior predictive simulation; the one-tailed p and its caveat | 5.2.3 | p. 33, paras. 5 and 6 |
| Residual/scale-location/Q-Q plots; raw not standardised; conditional modes | 5.2.3 | p. 33, paras. 2, 3, 4 |
| The REML criterion | 3.4 | p. 16 |
| `simulate()` itself | 5.2.8 | p. 36 |
| Table 2 and the `||` ratio-scale caveat | 2.2 | p. 7 |

`references/references.txt` is the project's reference list, in Elsevier-Harvard style and graded by
how each entry was actually used: **read in full** (Bates et al. 2015, the only literature citation
anywhere in the project's own code), **named in the report but reached through Bates et al.**
(Bolker et al. 2013, Gelman and Hill 2006, Kenward and Roger 1997, Laird and Ware 1982,
Satterthwaite 1946 — details taken from the lme4 paper's own bibliography, pp. 37–43), and
**software** with the versions that produced the run. It recorded two gaps. The first — **the DART/BSTS method
has no citation on hand** — is **RESOLVED** (10 October 2026: `references/` gained the method-chain
papers; see `dart_stage.md` and `manuscript.md`). The second still stands: `ape`,
named in the report's caveats as the route to a Moran's I test, is not installed and is called by
nothing.

**Judgment call, 8 October 2026: the variance-partition table stays.** BEM asked to remove it if it
duplicated its figure. It does not: the figure plots only % of total variance, while the table
carries Variance and SD in the response's own units, and SD is the column to quote a number from.
A paragraph in the report explains why the two are complementary.

**Model-specification precedent.** KY's ladder in `archive/3_preliminary_analysis.R` and
`archive/MIXEDMODEL_modeling_03March2025.R`:
`lmer(point.effect ~ YearSinceTrt + combined_TREATMENT_ASSIGNMENT + Aridity + SPEI + us_l4name +
mean_cover_5YBT + (1|PolyID) + (1|PolyID:target_id))`, compared by AIC with `REML = FALSE`.
Remapping to the current input: `point.effect` -> `effect`, `YearSinceTrt` -> `year_diff`, `PolyID`
-> `polygon`, `target_id` -> `pixel`, `combined_TREATMENT_ASSIGNMENT` -> `tx_coarse`, `Aridity` ->
`aridity`, `SPEI` -> `spei`. Those scripts end with unfinished `ape::Moran.I` / `stats::acf`
autocorrelation work. The pooled models are **unweighted** by BEM's conclusion from
`not_rerun/weight_testing_summary.Rmd`, even though `lower`/`upper` could supply a precision weight.
