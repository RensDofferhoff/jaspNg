# jaspNg

Next-generation R Analysis SDK, implicit-DAG content-addressed step cache (Salsa + BLAKE3), declarative `neo-v2` results builder, Arrow IPC data plane (`av2`/`ds2`/Feather), and NNG worker runtime for NEO JASP.

## What's Inside
- **`R/` + `src/`:** Installable `jaspNg` R package (includes vendored C BLAKE3 hashing and native helpers):
  - `%jasp%` decorators for `jasp_step()` (auto-dependency tracking, Salsa/CAS caching, `max_rows` limits) and `jasp_analysis()` (`single` / `multi` / `none` dataset input modes).
  - Typed QML option schemas (`jasp_options()`, `opt_var()`, `opt_vars()`, `opt_bool()`, `opt_enum()`, `opt_number()`, `opt_int()`, `opt_list()`, with automatic `{types, value}` envelope unwrapping).
  - Declarative `jasp_report()` (`table()`, `plot()`, `custom_plot()`, `callout()`, `optional()`, `output_column()`, `output_dataset()`, automatic Arrow IPC plot sidecars >3,000 rows, strict RFC 8259 JSON hygiene, and D11 column-token decoding).
  - `jasp_check()` static QML-vs-options verifier, `jasp_test_run()` test harness, and `attach_dev_session()` interactive RStudio/Positron developer attacher.
- **[`docs/QUICKSTART.md`](docs/QUICKSTART.md):** 10-minute R NG SDK Quickstart (complete analysis, `jaspGraphsNg` plotting, testing & live-attach walkthrough).
- **[`AGENTS.md`](AGENTS.md):** Agent & contributor invariants, step-caching granularity rules, and verification commands.
- **[`runner/runner_ng.R`](runner/runner_ng.R):** Production R NG worker entrypoint invoked by `jasp-orchestrator` for `"analysis_ng"` work.

## Step Caching & Granularity (CAS)

`jasp_step(cache = "auto")` does **not** track coarse UI containers or option-tree layout — it content-addresses each individual function call by `BLAKE3(function, arguments)` (persisting results to `jasp_local_disk_cas` when `cache = "always"` or when `cache = "auto"` takes `>= 15 ms`).

- **Call order is not in the cache key**, and upstream step outputs passed downstream propagate in O(1) via `STEP_REF:` (`jasp_sexp_addr`) without re-hashing the object.
- **Caching granularity is controlled purely by where you place the `jasp_step()` boundary.**
- **Loop outside the step for independent items** (e.g. per-variable tables/EMMs in a selected-variables box, or per-tab plots in a tabbed Plot Builder):
  - Put shared upstream work (such as fitting a model) in one `jasp_step()`, then loop *outside* a per-item `jasp_step(fit, item, ...)` for each variable/tab.
  - Reordering or removing items hits 100% cache on untouched items; adding or editing one item recomputes only that item (no manual `jaspState` sub-caching needed).
  - Pass a per-item column projection (`data$select(item_cols)`) instead of the full dataset so unrelated column edits don't invalidate unaffected items.
- **Salsa Mode B note:** Passing a `jasp_options` object into a `jasp_step()` tracks reads at the **top-level field name** (e.g. `opts$selectedVariables`, `opts$plotTabs`), not individual list elements. Don't put a loop over a list/tab option *inside* a single monolithic `jasp_step(function(fit, opts) ...)`. Instead, loop outside the step and pass each element in — for structured lists/tabs, declare `opt_list(item_schema = jasp_options(...))` so each individual tab is its own Salsa-tracked `jasp_options` object (automatically ignoring unread UI-only fields like auto-numbered `"Plot 1"`/`"Plot 2"` tab labels!).

## Installation

```r
remotes::install_github("RensDofferhoff/jaspNg")
```

Requires R (>= 4.1) with `arrow`, `jsonlite`, `nanonext`, and `qs2`.

## Quick Example

```r
library(jaspNg)

MyOptions <- jasp_options(
  dependent = opt_vars(default = character(0)),
  group     = opt_var(default = NULL),
  welch     = opt_bool(default = FALSE)
)

fit_ttest <- jasp_step(cache = "auto") %jasp% function(view, welch) {
  df <- view$to_data_frame()
  stats::t.test(df[[1L]] ~ df[[2L]], var.equal = !isTRUE(welch))
}

MyAnalysis <- jasp_analysis(
  "MyAnalysis",
  options = MyOptions,
  input_mode = "single"
) %jasp% function(data, opts) {
  report <- jasp_report()
  res <- fit_ttest(data$select(c(opts$dependent[1L], opts$group)), opts$welch)
  report$table(
    "main", "T-Test",
    columns = list(jasp_col("t", "t", "number"), jasp_col("p", "p", "pvalue")),
    rows = list(list(t = as.numeric(res$statistic), p = as.numeric(res$p.value)))
  )
  report
}
```

## Companion Plotting Package
- [`RensDofferhoff/jaspGraphsNg`](https://github.com/RensDofferhoff/jaspGraphsNg) — pure-R Vega-Lite v6 DSL (`vl_*`) and canonical JASP statistical plots (`jg_*`).

## Testing

```r
testthat::test_local(".")
```
