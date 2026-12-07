# Helpers for the RestoreDART results report. Loaded into the R kernel when
# the restoredart-context skill is loaded.

# Direction colours. These MIRROR fig_conventions()$col$pos / $col$neg in
# plot_functions.R, which is the source of truth now that the repo has one;
# they are literals here only because a kernel sidecar cannot compute a
# top-level value. dart_check_conventions() re-checks that they still agree.
DART_COL_POS <- "#b2182b"
DART_COL_NEG <- "#2166ac"

# Machine-specific paths, literals for the same reason. Updated 8 October 2026
# for the six-grant layout; `claude_visible`, which both of these used to point
# into, no longer exists. These have been stale TWICE now, and every helper
# taking dir = NULL then silently does nothing rather than erroring, so confirm
# them against list_host_grants before trusting a null-dir call.
#
# DART_CSV carries a version stamp that moves whenever stage 1 is re-run; it
# must agree with `in_stamp` in 2_results_setup.R.
DART_DIR  <- "/home/bem/Documents/RestoreDART/RestoreDART_GIT"
DART_CSV  <- "/home/bem/Documents/RestoreDART/analysis_inputs/RestoreDART_DATA/MIXED_MODELS/1_combined_filter_input_data_10072026.csv"
DART_REFS <- "/home/bem/Documents/RestoreDART/references"

dart_in_cols <- function() {
  # The nine columns of the input CSV that the report actually reads.
  c("effect", "sig", "polygon", "us_l4name", "pixel",
    "fun_group", "objective", "year_diff", "tx_coarse")
}

dart_source_helpers <- function(dir = NULL) {
  if (is.null(dir)) dir <- DART_DIR
  fls <- file.path(dir, c("helper_functions.R", "plot_functions.R"))
  for (f in fls) if (file.exists(f)) source(f)
  invisible(fls[file.exists(fls)])
}

dart_check_rmd <- function(path = NULL, dir = NULL) {
  if (is.null(dir)) dir <- DART_DIR
  # All seven live roots. `_objective_block.Rmd` is retired and deliberately
  # absent. A plain .R file is parsed directly; purl() is for the .Rmd files.
  #
  # Note on 3_report_lme4_models.Rmd: purl() evaluates chunk OPTIONS without
  # running the setup chunk, so it reports "object 'conv_any' not found" for
  # the conditional convergence chunk. The file still purls and parses; that
  # message is expected and is not a failure.
  if (is.null(path)) path <- c("2_results_setup.R", "2_make_DART_results.Rmd",
                               "2_sample_size_checks.Rmd", "2_raw_result_graphs.Rmd",
                               "2_interpret_DART_results.Rmd",
                               "3_make_linear_models.R", "3_report_lme4_models.Rmd")
  out <- list()
  for (p in path) {
    fp <- if (file.exists(p)) p else file.path(dir, p)
    res <- try({
      if (grepl("\\.[Rr]$", fp)) {
        length(parse(fp))
      } else {
        tmp <- tempfile(fileext = ".R")
        knitr::purl(fp, output = tmp, quiet = TRUE)
        length(parse(tmp))
      }
    }, silent = TRUE)
    out[[basename(p)]] <- if (inherits(res, "try-error")) {
      paste("PARSE ERROR:", conditionMessage(attr(res, "condition")))
    } else {
      paste("ok -", res, "top-level expressions")
    }
  }
  out
}

dart_read_input <- function(path = NULL, cols = NULL) {
  # Read the real input file with only the columns the report uses. The other
  # 21 belong to the modelling stage. ~47 s and ~0.5 GB for all 9.09M rows.
  if (is.null(path)) path <- DART_CSV
  if (is.null(cols)) cols <- dart_in_cols()
  hdr <- names(utils::read.csv(path, nrows = 1))
  stopifnot(all(cols %in% hdr))
  utils::read.csv(path, colClasses = ifelse(hdr %in% cols, NA, "NULL"))
}

dart_test_frame <- function(n_poly = 8, n_year = 10, seed = 1) {
  # Synthetic stand-in for the REAL input schema: the nine columns the report
  # reads, and nothing else. `cover`, `response`, `direction` and `year` are
  # NOT input columns - they are derived downstream, so a test frame must not
  # supply them or it will mask a real signature error.
  set.seed(seed)
  grd <- expand.grid(
    polygon = seq_len(n_poly),
    year_diff = seq_len(n_year),
    fun_group = c("AFG", "PFG", "SHR", "TRE"),
    stringsAsFactors = FALSE
  )
  n <- nrow(grd)
  # objective is a comma-separated list of every objective a pixel falls under,
  # which is why the groupings are not a partition.
  grd$objective <- rep(c("decrease_afg", "increase_pfg, decrease_afg",
                         "increase_pfg, increase_shr", "decrease_tre",
                         "decrease_shr", "decrease_shr, decrease_tre"),
                       length.out = n)
  grd$tx_coarse <- rep(c("seeding", "soil disturbance",
                         "seeding;vegetation removal"), length.out = n)
  grd$us_l4name <- rep(c("eco_a", "eco_b", "eco_c"), length.out = n)
  grd$pixel  <- seq_len(n)
  grd$effect <- round(stats::rnorm(n, mean = -1.5, sd = 4), 3)
  grd$sig    <- stats::runif(n) < 0.45
  grd[, dart_in_cols()]
}

dart_col_scale <- function() {
  c(positive = DART_COL_POS, negative = DART_COL_NEG)
}

dart_check_conventions <- function(dir = NULL) {
  # Sources plot_functions.R and checks this skill's mirrored colour constants
  # against fig_conventions(), the repo's own conventions list. Run it after a
  # change to either side.
  dart_source_helpers(dir)
  fc <- fig_conventions()
  list(
    pos_agrees = identical(DART_COL_POS, fc$col$pos),
    neg_agrees = identical(DART_COL_NEG, fc$col$neg),
    skill = c(pos = DART_COL_POS, neg = DART_COL_NEG),
    repo  = c(pos = fc$col$pos,   neg = fc$col$neg)
  )
}

# Where out_dir resolves: ../analysis_outputs, a granted read-write mount since
# 8 October 2026, so a render's nine CSVs, its figures and the model run
# directories all reach the user and dart_results_csv() finds them. The old
# sandbox-tmpfs problem is gone. Note this is NOT .../RestoreDART/results,
# which is a read-only grant holding the original tx_key_BEM.csv.
# As of 10 Oct 2026 this is the ROOT, not the directory holding the .csv files:
# every run writes into analysis_outputs/RestoreDART_run_<MMDDYYYY>/ and
# dart_results_csv() resolves the newest of those below it.
DART_RESULTS <- "/home/bem/Documents/RestoreDART/analysis_outputs"

dart_objectives <- function() {
  # The five `summaries` elements the report renders, after 2_results_setup.R's
  # subset drops null_afg, increase_afg and increase_tre. Shrub is `shr`, never
  # `shb` - a `decrease_shb` filter matches zero rows and, because the filters
  # are grepl()-based, fails as an empty result rather than an error.
  #
  # Listed ALPHABETICALLY for convenience. This is NOT the order
  # split_by_objective() returns, which is the order objectives first appear in
  # the input file: decrease_afg_AFG, increase_pfg_PFG, increase_shr_SHR,
  # decrease_shr_SHR, decrease_tre_TRE (measured September 2026). Never index
  # `summaries` positionally on an assumed order - match on the element name.
  c("decrease_afg_AFG", "decrease_shr_SHR", "decrease_tre_TRE",
    "increase_pfg_PFG", "increase_shr_SHR")
}

dart_results_csv <- function(name, dir = NULL) {
  # Path to one of the nine compiled tables the report writes out, e.g.
  # dart_results_csv("peak_effect_year") or ("year_bin_significance"). Reading
  # these back is how you check a cross-objective figure against REAL
  # magnitudes - six-digit sample sizes, an NA SE, a censored peak - without
  # re-reading the 3.25 GB input or re-rendering. They are only as current as
  # the last render.
  # The compiled tables moved into a per-run subdirectory on 10 Oct 2026, so
  # DART_RESULTS is the ROOT and the newest RestoreDART_run_* below it is where
  # the files are. Resolved here rather than baked into the constant, because a
  # top-level computed value cannot live in a kernel sidecar and because the run
  # stamp moves. Falls back to `dir` itself for the old flat layout.
  if (is.null(dir)) dir <- DART_RESULTS
  runs <- sort(list.files(dir, pattern = "^RestoreDART_run_", full.names = TRUE))
  if (length(runs) > 0) dir <- runs[length(runs)]
  file.path(dir, paste0("2_DART_results_", name, ".csv"))
}

dart_compiled_frames <- function(df = NULL, objectives = NULL) {
  # Builds `peak_effect_all` and `sig_by_bin_all` the way the driver's
  # compile_tables chunk does, so a figure that consumes a COMPILED table can
  # be exercised without a render. Call dart_source_helpers() first.
  #
  # Every objective gets the same input frame, so the panels come out
  # identical - this checks call signatures, facet layout and label placement,
  # not values. For values, read the real tables with dart_results_csv().
  if (is.null(df)) df <- dart_test_frame()
  if (is.null(objectives)) objectives <- dart_objectives()[1:2]

  pk <- list()
  sb <- list()
  for (nm in objectives) {
    obj <- sub("_[A-Z]+$", "", nm)
    cov <- sub("^.*_", "", nm)

    pk[[nm]] <- cbind(
      objective_cover = nm,
      as.data.frame(peak_effect_year(mean_effect_by_year(df)))
    )

    b <- df
    b$year_bin <- cut(
      b$year_diff, breaks = c(0, 5, 10, 15, Inf),
      labels = c("1-5", "6-10", "11-15", "16+"), right = TRUE
    )
    g <- dplyr::summarise(
      dplyr::group_by(b, year_bin),
      n_pix            = dplyr::n(),
      mean_pct_sig     = round(100 * mean(sig), 2),
      mean_pct_sig_pos = round(100 * mean(sig & effect > 0), 2),
      mean_pct_sig_neg = round(100 * mean(sig & effect < 0), 2),
      .groups = "drop"
    )
    sb[[nm]] <- data.frame(objective = obj, cover = cov, as.data.frame(g))
  }

  list(
    peak_effect_all = dplyr::bind_rows(pk),
    sig_by_bin_all  = dplyr::bind_rows(sb)
  )
}
