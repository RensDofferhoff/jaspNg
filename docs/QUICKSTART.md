# R NG SDK Quickstart (`jaspNg` + `jaspGraphsNg`)

Build, plot, test, and live-attach your first NEO JASP R NG analysis in 10 minutes.

---

## 1. Install

```r
remotes::install_github("RensDofferhoff/jaspNg")
remotes::install_github("RensDofferhoff/jaspGraphsNg")
```

Requires R `>= 4.1` with `arrow`, `jsonlite`, `nanonext`, and `qs2` (plus `testthat` and `pkgload` for local testing and auto-reload dev sessions).

---

## 2. Minimal Package Layout

```text
jaspMyModuleNg/
├── DESCRIPTION                     # Imports: jaspNg, jaspGraphsNg, stats
├── NAMESPACE                       # export(MODULE)
├── R/
│   ├── zzz.R                       # MODULE + .onLoad metadata binding
│   └── mean_diff.R                 # jasp_options() + jasp_step() + jasp_analysis()
├── inst/
│   ├── jasp-module.json            # runtime: "r-ng"
│   ├── Description.qml
│   ├── icons/
│   └── qml/MeanDiff.qml
└── tests/
    ├── testthat.R
    └── testthat/test-mean-diff.R
```

**`inst/jasp-module.json`:**
```json
{
  "name": "jaspMyModuleNg",
  "version": "0.1.0",
  "runtime": "r-ng",
  "minJaspVersion": "1.0.0",
  "analyses": ["MeanDiff"]
}
```

---

## 3. Write Your First Analysis (`R/mean_diff.R`)

```r
# 1. Typed options (auto camelCase <-> snake_case + recursive QML {value, types} unwrapping)
MeanDiffOptions <- jaspNg::jasp_options(
  dependent        = jaspNg::opt_var(default = NULL),
  group            = jaspNg::opt_var(default = NULL),
  show_raincloud   = jaspNg::opt_bool(default = TRUE),
  show_custom_plot = jaspNg::opt_bool(default = FALSE),
  color_palette    = jaspNg::opt_enum(
    c("default", "colorblind", "colorblindalt", "viridis", "ggplot2", "gray"),
    default = "colorblind"
  )
)

# 2. Cached compute step: pass projected view + scalar params (Mode A BLAKE3 CAS)
fit_welch <- jaspNg::jasp_step(cache = "auto", max_rows = 500000L) %jasp% function(view, dep, grp) {
  df <- view$to_data_frame(include_row_id = TRUE)
  keep <- !is.na(df[[dep]]) & !is.na(df[[grp]])
  df <- df[keep, , drop = FALSE]

  # ALWAYS preserve Arrow Dictionary level order (never sort alphabetically!)
  levels <- jaspNg::jasp_factor_levels(df[[grp]])
  if (length(levels) != 2L) {
    jaspNg::jasp_validation_error(sprintf("Expected 2 groups, found %d.", length(levels)))
  }

  g <- factor(as.character(df[[grp]]), levels = levels)
  res <- stats::t.test(df[[dep]] ~ g, var.equal = FALSE)

  list(
    levels  = levels,
    t       = unname(as.numeric(res$statistic)),
    df      = unname(as.numeric(res$parameter)),
    p       = unname(as.numeric(res$p.value)),
    diff    = unname(diff(rev(as.numeric(res$estimate)))),
    groups  = as.character(g),
    values  = as.numeric(df[[dep]]),
    row_ids = df[["__row_id"]]
  )
}

# 3. Declarative analysis returning a neo-v2 jasp_report()
MeanDiff <- jaspNg::jasp_analysis(
  "MeanDiff",
  options    = MeanDiffOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jaspNg::jasp_report()
  if (is.null(opts$dependent) || !nzchar(opts$dependent) ||
      is.null(opts$group)     || !nzchar(opts$group)) {
    return(report)
  }

  # Project ONLY needed columns so unrelated column edits hit CAS in <1 ms
  view <- data$select(c(opts$dependent, opts$group))
  fit  <- fit_welch(view, opts$dependent, opts$group)

  dep_label <- data$display_name(opts$dependent)
  grp_label <- data$display_name(opts$group)

  report$table(
    "welch_table",
    "Welch Two-Sample t-Test",
    columns = list(
      jaspNg::jasp_col("variable", "Variable", "string"),
      jaspNg::jasp_col("t",        "t",        "number"),
      jaspNg::jasp_col("df",       "df",       "number"),
      jaspNg::jasp_col("p",        "p",        "pvalue"),
      jaspNg::jasp_col("diff",     "Mean Difference", "number")
    ),
    rows = list(list(
      variable = dep_label,
      t        = fit$t,
      df       = fit$df,
      p        = fit$p,
      diff     = fit$diff
    )),
    footnotes = list(jaspNg::jasp_footnote("fn_welch", "Welch unequal-variances t-test."))
  )

  # Canonical plot from jaspGraphsNg (APA theme, Plot Editor, _row_id brushing)
  if (isTRUE(opts$show_raincloud)) {
    spec <- jaspGraphsNg::jg_raincloud(
      groups        = fit$groups,
      values        = fit$values,
      row_ids       = fit$row_ids,
      group_order   = fit$levels,
      group_label   = grp_label,
      value_label   = dep_label,
      color_palette = opts$color_palette,
      selectable    = TRUE
    )
    report$plot("raincloud", paste(dep_label, "by", grp_label), spec)
  }

  # Custom Vega-Lite v6 plot using the pipe-friendly vl_* DSL
  if (isTRUE(opts$show_custom_plot)) {
    pts <- data.frame(
      group    = fit$groups,
      value    = fit$values,
      `_row_id` = fit$row_ids,
      check.names = FALSE
    )
    spec2 <- jaspGraphsNg::vl_chart(pts) |>
      jaspGraphsNg::vl_mark_circle(size = 55, clip = TRUE) |>
      jaspGraphsNg::vl_params(jaspGraphsNg::vl_select_points()) |>
      jaspGraphsNg::vl_encode(
        x       = jaspGraphsNg::vl_n("group", title = grp_label, sort = fit$levels),
        y       = jaspGraphsNg::vl_q("value", title = dep_label),
        opacity = jaspGraphsNg::vl_cond("jasp_select", 0.85, 0.2),
        tooltip = list(
          jaspGraphsNg::vl_tooltip("group:N"),
          jaspGraphsNg::vl_tooltip("value:Q", format = ".3f")
        )
      ) |>
      jaspGraphsNg::vl_properties(width = 420L, height = 300L)
    report$plot("custom_strip", "Custom Strip Plot", spec2)
  }

  report
}
```

Register in `R/zzz.R`:
```r
MODULE <- jaspNg::jasp_module(
  name     = "jaspMyModuleNg",
  version  = "0.1.0",
  analyses = list(MeanDiff = MeanDiff)
)

.onLoad <- function(libname, pkgname) {
  jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)
}
```

### Controlling Cache Granularity: Loop Outside `jasp_step()`

`jasp_step()` caches each individual call by `BLAKE3(function, arguments)` with **no call-order index in the key** and **O(1) `STEP_REF:` tracking** for upstream step outputs. You choose which computations cache together vs. independently simply by where you place the `jasp_step()` boundary:

```r
fit_shared_model <- jaspNg::jasp_step(cache = "auto") %jasp% function(view, outcome, predictors) {
  ... # cached once as a shared upstream unit (call jasp_strip_model_env() on lm/glm fits)
}

compute_item_emm <- jaspNg::jasp_step(cache = "auto") %jasp% function(fit, var, sd_factor) {
  ... # keyed by (STEP_REF(fit), var, sd_factor) — order-independent!
}

MyAnalysis <- jaspNg::jasp_analysis("MyAnalysis", options = MyOptions) %jasp% function(data, opts) {
  fit <- fit_shared_model(data$select(c(opts$outcome, opts$predictors)), opts$outcome, opts$predictors)

  # Loop OUTSIDE the step so reordering/removing/adding selected variables
  # or editing one Plot Builder tab never recomputes untouched items:
  results <- lapply(opts$selectedVariables, function(v) {
    compute_item_emm(fit, v, opts$sdFactor)
  })
  ...
}
```

- **Selected variables / contrasts:** Reordering `[A, B]` → `[B, A]` or removing `B` hits 100% cache on untouched items; adding `C` computes only `C` (no manual `jaspState` sub-caching needed).
- **Multi-tab UIs (e.g. Plot Builder):** Declare `plot_tabs = opt_list(item_schema = jasp_options(...))` and loop over `opts$plot_tabs` *outside* a per-tab `jasp_step(data$select(tab_cols), tab)`. Editing Tab 2 never recomputes Tab 1, and Salsa Mode B tracks only the fields read inside *that* tab — automatically ignoring unread UI-only fields like auto-numbered `"Plot 1"`/`"Plot 2"` tab titles.
- **Avoid monolithic steps:** Passing the whole `opts` object into a single `jasp_step()` that loops internally tracks `opts$selectedVariables` / `opts$plot_tabs` at the top-level list field, invalidating the whole step on any reorder or edit. Always loop outside the step and pass each element in.

### Declarative QML Options, `ComponentsList`, QML Types & Plain Footnotes

`jasp_options()` handles JASP QML wire conventions automatically (two-layer normalization matching Python's `jasp.qml`): `$jaspFloat` sentinels (`Inf`/`-Inf`/`NaN`), `{value, types}` envelopes, `ComponentsList` 1-element scalar wrappers (`list("0.5")` → `0.5`), and blank-widget fallback to `default` (including `default = NULL` for optional fields).

```r
FactorRowSchema <- jaspNg::jasp_options(
  value      = jaspNg::opt_string(default = ""),
  indicators = jaspNg::opt_vars(default = character(0)),
  mode       = jaspNg::opt_enum(c("additive", "multiplicative"), default = "additive")
)

RichOptions <- jaspNg::jasp_options(
  variables   = jaspNg::opt_vars(default = character(0)),
  pairs       = jaspNg::opt_pairs(default = list(), min_numeric_levels = 2L),
  model_terms = jaspNg::opt_terms(default = list(), include_nuisance = TRUE),
  post_hoc    = jaspNg::opt_terms(default = list(), include_nuisance = FALSE),
  ci_level    = jaspNg::opt_ci(default = 0.95),          # accepts 0.95, 95, "95%" -> 0.95
  opacity     = jaspNg::opt_proportion(default = 0.5),   # accepts 0.5, 50, "50%"  -> 0.5
  seed        = jaspNg::opt_int(default = NULL),         # blank "" / NULL / list() -> NULL
  factors     = jaspNg::opt_list(default = list(), item_schema = FactorRowSchema)
)
```

- **QML measurement types (Salsa-tracked):** Call `jasp_qml_type(opts, "dependent")`, `jasp_qml_types(opts, "variables")`, or `jasp_qml_type_map(opts, "variables")` (which returns e.g. `c(A = "nominal", B = "scale")`). Each accessor works on nested `item_schema` rows too and records a Salsa Mode B read so changes in measurement level soundly invalidate cached steps.
- **`ComponentsList` (`item_schema`):** Preserves 1-key row dicts like `list(value = "EmptyTab")`, splits `jsonlite::fromJSON()` `data.frame` arrays into validated `jasp_options` rows, and lets `jasp_check(MODULE, check_qml_options = TRUE)` verify nested child controls and enums recursively.
- **Plain-string footnotes:** `report$table(..., footnotes = c("Welch t-test.", "Two-sided p-value."))` (or mixed strings + `jasp_footnote(...)`) automatically normalizes via `jasp_make_footnotes()`, dropping `NULL`/`NA`/`""` and slugging D11 tokens out of footnote IDs.

### Emitting Invisible Machine-Readable Data (`export =` & `report$data()`)

To expose structured summaries to NEO R Syntax (`jasp`), Autostat Report scripts, and AI/MCP clients without rendering extra UI clutter, attach `export = list(...)` to any node or emit standalone invisible `DataNode`s via `report$data()`:

```r
# 1. Attach plot/table summary metadata directly to the node that computed it:
report$plot(
  "raincloud",
  paste(dep_label, "by", grp_label),
  spec,
  export = list(
    variable = dep_label,   # always use data$display_name(), never raw D11 tokens
    group    = grp_label,
    meanDiff = fit$diff,
    pValue   = fit$p
  )
)

# 2. Emit analysis-wide state (not tied to any single plot/table) as a DataNode:
report$data(
  "assumptions",
  data = list(normality_violated = FALSE, recommended_test = "welch")
)

# 3. For large tables, matrices, or MCMC draws, pass `df =` to auto-write
#    an Arrow IPC sidecar (`dataRef`) instead of bloating `results.json`:
report$data("posterior_draws", data = list(n_draws = nrow(draws_df)), df = draws_df)
```

- `@jasp/results-ui` and HTML/APA exports ignore both `export` and `DataNode`, while `results.json` and `.jasp` v7 preserve them verbatim.
- Keep inline JSON compact (`<= ~100 KB`); IEEE-754 special values (`NaN`, `±Inf`, `NA`) are sanitized automatically, and `jaspNg::expect_no_leaked_tokens(doc, check_ids = TRUE)` checks `node$export` and `DataNode$data` for leaked D11 tokens.

---

## 4. How Plotting Works (`jaspGraphsNg` + `@jasp/results-ui`)

- **`jaspGraphsNg`** emits **theme-free Vega-Lite v6 JSON** in pure R (zero JavaScript, zero `ggplot2` required for standard plots).
  - Never hardcode fonts, backgrounds, or `jasp_zoom` — `@jasp/results-ui` applies APA Light/Dark/Compact themes, interactive zoom/pan, and live Plot Editor edits (axis bounds, ticks, sig-digits, tick rotation, elide/truncate, reference lines) in `< 16 ms` without re-running R.
  - Keep `data.frame`s lazy inside `spec$data$values` (do not pre-encode to JSON): `report$plot()` automatically externalizes tables with **`> 3,000` rows** to uncompressed `.arrow` IPC sidecars.
  - Use `vl_text()` for text annotations (never `vl_t()`, which is temporal!), `vl_escape_field()` for dynamic field names, and `jg_render_custom_plot()` for Level 2 custom SVG/PNG plots (`ggplot2` or base R).
- See the full chart catalog & `vl_*` cookbook in [`jaspGraphsNg/docs/PLOTTING_GUIDE.md`](https://github.com/RensDofferhoff/jaspGraphsNg/blob/main/docs/PLOTTING_GUIDE.md).

---

## 5. Test & Live-Attach

```r
# tests/testthat/test-mean-diff.R
testthat::test_that("MeanDiff handles D11 tokens and CAS hits", {
  df <- data.frame(score = c(1, 2, 3, 5, 6, 7), grp = factor(c("A", "A", "A", "B", "B", "B")))
  res1 <- jaspNg::jasp_test_run(
    MeanDiff,
    data    = df,
    options = list(dependent = "score", group = "grp", showRaincloud = TRUE),
    encoded = TRUE
  )
  jaspNg::expect_no_leaked_tokens(res1$document, check_ids = TRUE)
  testthat::expect_lt(res1$table("welch_table")$rows[[1]]$p, 0.05)

  # Static QML vs options verification (checks control names AND enum choices)
  jaspNg::jasp_check(MODULE, check_qml_options = TRUE)
})
```

```r
# 1. Run offline tests
testthat::test_local(".")

# 2. Live-attach in RStudio / Positron with automatic pkgload reload
jaspNg::attach_dev_session(path = ".", auto_reload = TRUE)
```
