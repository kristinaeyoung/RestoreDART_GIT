# rDART package: style and pre-save check

> **Scope — project-specific: the rDART package** (`rdart-master_31102026` and its updated
> mirror `rdart-updated_02112026`). This reference overrides the *surface* conventions in `SKILL.md` for
> that package only. Do not apply it to other projects.

Read before writing or editing any `.R`, roxygen comment or `.Rmd` in the rDART package, and
before saving a modified file to `rdart-updated_02112026`. Package facts (layout, workflow, defects) are in
the `rdart-context` skill; this file is only about how code is written and checked.

## The rule

**Edits match the surrounding file's own style.** The conventions in `SKILL.md` govern
*structure* — where code lives, what is validated, what is qualified, what is recorded — and not
*surface* — how it is typed. Untouched code is never restyled, and a change to a line does not
license reformatting its neighbours. (BEM confirmed this default on 31 Oct 2026.)

## Structure: the house conventions still apply

- **No new `Imports` without asking.** The package already imports 18; adding one is a decision
  to raise.
- **`pkg::fun()` on every call you add**, including `terra::`, `sf::`, `mapview::` and `mapedit::`
  calls where `@import` would make the prefix unnecessary. The package already qualifies 163 calls
  this way. Existing unqualified calls stay as they are.
- **Validate at the top** of a function with `stop()` / `stopifnot()` as its siblings do.
- **Roxygen is the source; `man/` and `NAMESPACE` are generated.** Edit the roxygen comments
  (markdown is on, internals carry `@noRd`). `roxygen2` is not installed here, so after any
  roxygen change say that `man/` is stale instead of hand-editing an `.Rd`, and do not copy a
  `man/` file to `rdart-updated_02112026` unless it was regenerated.
- **Keep the record.** Commented-out code and the generating calls commented into the vignette
  and `R/extdata.R` stay.
- **Do not change behaviour while restyling.** In particular `sample()` in `maskData()` is
  unseeded; adding a seed is a behaviour change to raise, not a tidy-up.

## Surface: what the package does

Measured 31 Oct 2026 from the parse data of `R/*.R` (3,490 lines). Re-measure in seconds with
`utils::getParseData(parse(file, keep.source = TRUE))` if the package has changed since.

| Item | Package | House style | In rDART |
| --- | --- | --- | --- |
| Assignment | `<-` 437, `=` 0 | `<-` | `<-` |
| Strings | double quotes 523, single 0 | single | double quotes |
| Booleans | `TRUE`/`FALSE` 78, `T`/`F` 22 (only in `extractDart.R` 8, `getDart.R` 14) | `T`/`F` | `TRUE`/`FALSE` in new code; leave existing `T`/`F` |
| Pipe | native `\|>` 12, magrittr 0 | `\|>` | `\|>` |
| Anonymous function | `function(x)` 48, `\(x)` 0 | `\(xx)` | `function(x)` |
| Loop index | `1:length(x)`, `1:nrow(x)`; `seq_along` / `seq_len` 0 | `seq_along()` | match the file; if an added loop runs over something that can be empty, say so in the hand-off |
| Indentation | 2 spaces; every indented code line has an even indent; 0 tabs | 2 spaces | 2 spaces, never tabs |
| Width | 80 columns; only 21 non-URL code lines in the package exceed it | | 80 for code; URL strings and roxygen text exempt |
| Spacing | `if (`, `for (`, `) {`; `} else {` cuddled; three exceptions in `extractDart.R` (`if(...){`, the `compile_vars` checks) | | the standard form; a line you touch gets it |
| Wrapping | one argument per line when a call or signature does not fit, closing parenthesis on its own line at the call's indent | | the same |
| Blank lines | one inside functions; between top-level functions two in `getDart.R` and `extractDart.R` (every separator), one in the other files (`getSC.R` has one doubled separator among four) | | the file's own separator |
| Line endings, file end | LF, one final newline, UTF-8 (`rdart.Rproj`: spaces 2, strip trailing whitespace, append newline, POSIX) | | the same |

**Naming follows the function or file you are in.** Exported API is camelCase (`getDart`,
`extractDart`, `getSC`, `plotDart`, `plotSC`, `plotVars`, `saveDart`, `loadDart`, `sigSC`,
`rasterEffect`) with `area_of_interest` the one snake_case export. Internal helpers are camelCase
in `getDart.R` and `extractDart.R` (`getTarget`, `maskData`, `getResponseData_RAP`) and snake_case
in `getSC.R` (`target_iter`, `id_chunk_iter`, `calculate_model_performance`). Arguments are
camelCase in `getDart()` (`targetRadius`, `excludeBuffer`) and snake_case in `extractDart()`,
`getSC()` and `plotDart()` (`compile_vars`, `treatment_year`, `map_view`). Test code that is not
package API (the vignette's comparison helpers, `inst/simulation/sim_dart.R` with its `sim_*` functions) is snake_case. A new
exported function is camelCase unless BEM says otherwise; **renaming an existing export or argument is a breaking
change and is never done unasked.**

`air.toml` is empty, so the formatter's defaults apply, and the measured code is consistent with
them. Do not run a formatter over a whole file: it would rewrite lines you did not change.

## The pre-save style check

"Linting" here means a general style check, not a linter: confirm the file is uniform in style
and that its spaces, tabs and other formatting are sensible. It applies to **every file that is
modified and saved to `rdart-updated_02112026`**, runs on the final content before the write, and is
repeated after any later edit. Report what was checked in the hand-off.

1. **Diff first.** Compare the file with its original in `rdart-master_31102026`. Every changed
   line must be one you meant to change. A whitespace-only change to an untouched line is a
   defect: revert it. (The vignette carries 14 stray single trailing spaces inside commented-out
   code, lines 62-66, 88-89, 136-138, 157-158, 214-215 and 220. They stay unless that line is
   being edited.)
2. **Whitespace.** No tabs. Indentation in multiples of two and consistent with the block around
   it. No trailing whitespace on a line you touched. LF endings. Exactly one final newline. No
   doubled blank lines inside a function, and the file's own separator between top-level
   functions.
3. **Uniformity.** Every line you touched agrees with the table above and with the lines around
   it: assignment, quotes, booleans, pipe, function keyword, the name of anything added,
   argument layout, closing-bracket placement, brace placement.
4. **Sensible spacing.** `a <- b`, `a == b`, one space after a comma, `x[i, ]`, a space after
   `if` / `for` / `while`, none before a call's parenthesis, none just inside brackets, and a
   line that fits in 80 columns or is wrapped one argument per line.
5. **Nothing lost.** No informative comment, commented-out block or roxygen line deleted to tidy
   up, and no debugging left behind.
6. **Mechanical pass.** Run `check_style_rdart()` below with `orig` set to the original file. It
   must report nothing, or only findings you can explain, such as an odd indent on a continued
   string. It covers items 1-2 and parts of 3-4; items 3-5 are judged by reading the diff.
7. **Syntax.** An `.R` file must parse (the function does this). For an `.Rmd`, purl and parse as
   described under *Verifying a document without rendering it* in `SKILL.md`.
8. **Hand-off.** Say which checks ran, which findings were left and why, whether `man/` is now
   stale, and that nothing was run against the remote servers.
9. **Changelog.** `NEWS.md` at the root of the folder lists the change (and its *File by file* table
   matches `diff` against the master).

```r
# Pre-save style check for rDART files (base R only). Reports what a program can
# count; uniformity and sensible spacing are still judged by reading the diff.
# orig: path of the unmodified file; if given, only lines absent from it are reported.
check_style_rdart <- function(file, orig = NULL, width = 80) {
  stopifnot(file.exists(file))
  raw <- readBin(file, "raw", file.size(file))
  txt <- readLines(file, warn = FALSE)
  old <- if (is.null(orig)) character(0) else readLines(orig, warn = FALSE)
  touched <- if (is.null(orig)) rep(TRUE, length(txt)) else !(txt %in% old)
  is_cmt <- grepl("^\\s*#", txt)
  blank <- !nzchar(trimws(txt))
  lead <- nchar(sub("^( *).*", "\\1", txt))
  hit <- function(i, what) {
    i <- i[touched[i]]
    if (length(i) == 0) return(NULL)
    data.frame(line = i, check = what, text = substr(trimws(txt[i]), 1, 50))
  }
  out <- list(
    hit(grep("\t", txt), "tab"),
    hit(grep("[ \t]+$", txt), "trailing whitespace"),
    hit(which(!blank & !is_cmt & lead %% 2 == 1), "odd indent (string continuation?)"),
    hit(which(!is_cmt & nchar(txt) > width & !grepl("https?://", txt)), paste("code line >", width)),
    hit(which(!is_cmt & grepl("\\b(if|for|while)\\(|\\)\\{", txt)), "unspaced if( / ){"),
    hit(which(!is_cmt & grepl("'", txt) & !grepl("\"", txt)), "single-quoted string?"),
    hit(which(!is_cmt & grepl("\\b[TF]\\b", txt)), "T/F (use TRUE/FALSE)"),
    hit(which(blank[-1] & blank[-length(blank)]) + 1, "consecutive blank lines")
  )
  file_level <- c(
    if (any(raw == as.raw(13))) "CR (CRLF line endings)",
    if (length(raw) > 0 && raw[length(raw)] != as.raw(10)) "no final newline",
    if (length(raw) > 1 && all(utils::tail(raw, 2) == as.raw(10))) "more than one final newline",
    if (grepl("\\.R$", file)) {
      p <- tryCatch(parse(file), error = function(e) conditionMessage(e))
      if (is.character(p)) paste("parse error:", p)
    }
  )
  list(file_level = file_level, lines = do.call(rbind, out))
}
```

Tested 31 Oct 2026 with a negative control (a file carrying every defect: each was reported)
and a clean control (nothing reported). On the unmodified `extractDart.R` it reports the three
unspaced `if(`, the two doubled blank lines and the one over-width code line that were counted
independently, and nothing at all when `orig` is that same file.

## Where the file goes

Saving, the folder mirror and the `skills/` copies are described in the `rdart-context` skill,
under *Where changes go*. The check above is the step before the write.
