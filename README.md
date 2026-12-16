# jaspNg

Next-generation R Analysis SDK, implicit-DAG content-addressed step cache (Salsa + BLAKE3), declarative `neo-v2` results builder, Arrow IPC data plane (`av2`/`ds2`/Feather), and NNG worker runtime for NEO JASP.

## What's Inside
- **`R/` + `src/`:** Installable `jaspNg` R package (includes vendored C BLAKE3 hashing and native helpers):
  - `%jasp%` decorators for `jasp_step()` (auto-dependency tracking, Salsa/CAS caching, `max_rows` limits) and `jasp_analysis()` (`single` / `multi` / `none` dataset input modes).
  - Typed QML option schemas (`jasp_options()`, `opt_var()`, `opt_vars()`, `opt_bool()`, `opt_enum()`, `opt_number()`, `opt_int()`, `opt_list()`, with automatic `{types, value}` envelope unwrapping).
  - Declarative `jasp_report()` (`table()`, `plot()`, `custom_plot()`, `callout()`, `optional()`, `output_column()`, `output_dataset()`, automatic Arrow IPC plot sidecars >3,000 rows, strict RFC 8259 JSON hygiene, and D11 column-token decoding).
  - `jasp_check()` static QML-vs-options verifier, `jasp_test_run()` test harness, and `attach_dev_session()` interactive RStudio/Positron developer attacher.
- **[`runner/runner_ng.R`](runner/runner_ng.R):** Production R NG worker entrypoint invoked by `jasp-orchestrator` for `"analysis_ng"` work.
- **[`docs/ng-runner-sdk-spec.md`](docs/ng-runner-sdk-spec.md):** Language-agnostic NG Runner / SDK specification.
- **[`docs/r-ng-runner-sdk-design.md`](docs/r-ng-runner-sdk-design.md):** R NG SDK architecture & design document.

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
