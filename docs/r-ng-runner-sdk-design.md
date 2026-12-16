# R Next-Generation (NG) Runner & SDK Design (`jaspNg` + `jaspGraphsNg`)

> **Status:** Architecture & Implementation Design (v1.0)  
> **Conforms to:** [ng-runner-sdk-spec.md](./ng-runner-sdk-spec.md) (Language-Agnostic JASP NG Runner & SDK Specification)  
> **Target Runtime:** Bundled R 4.6.2 + JAGS 5.0.3, existing 3-OS Sandbox (Linux Landlock+seccomp / macOS Seatbelt / Windows AppContainer), existing `jasp-orchestrator` v1 NNG wire protocol, and existing `@jasp/results-ui` (`neo-v2`).

---

## 1. Goals & Coexistence Strategy

JASP's statistical ecosystem relies heavily on CRAN packages (`lme4`, `lavaan`, `brms`, `BayesFactor`, `survival`, `metafor`, `emmeans`, `mice`, `mgcv`, `rjags`, etc.) that have no drop-in Python equivalent. At the same time, classic `jaspBase` carries deep legacy complexity: mutable global `jaspResults` trees, manual `dependencies = c(...)` invalidation bugs, 100–300 MB S7 `ggplot2` state serialization, brittle formula rewriting, and static PNG/plotly plots without live APA/Dark theming or instant editing.

**The R NG Runner & SDK** brings the exact Next-Generation developer experience and runtime guarantees of the Python NG SDK (`jasp-sdk` + `jasp-graphs`) to R, while keeping **100% side-by-side coexistence** with classic `jaspBase` R modules:

- **Zero disruption to existing modules:** Classic R modules continue running unchanged on `RLegacyRunner/runner_jaspbase.R`.
- **Clean architecture split (`analysis_ng`):** R NG and Python NG share the lean `"analysis_ng"` wire kind (no `base_revision`/`base_results_dir` copy-on-seed, no legacy `preloadData`/`plotEdits`/`plotAction`/`settings`) and emit `"schemaVersion": "neo-v2"` documents — getting live APA/Dark theming, `<16 ms` Table & Plot Editors, Arrow plot sidecars, point selection → Exclude/Subset filters, multi-dataset slots, declarative data outputs, and step-limit "Run anyway" buttons on Day 1.
- **Same R 4.6.2 runtime, same 3-OS sandbox, same `.JASPModule` offline bundles:** Minimal, surgical additions to `orchestrator/crates/orchestrator/src/provisioner.rs` and `orchestrator/crates/xtask/src/r_runner.rs`.

---

## 2. Package Layout & Runtime Architecture

Mirroring the Python workspace (`jasp-sdk` + `jasp-graphs` + module packages), the R NG stack consists of two core R packages and a thin launcher shim:

```text
r/
  packages/
    jaspNg/                    # Core R NG SDK, Worker, Dev-Attach, Testing, jasp_check
      DESCRIPTION
      NAMESPACE
      src/
        blake3.c               # Official single-file C BLAKE3 (bit-identical to Rust/Python)
        blake3_portable.c
        jasp_ng_native.c       # jasp_sexp_addr(), jasp_has_externalptr(), jasp_blake3_raw()
      R/
        options.R              # jasp_options() typed schema + camelCase/snake_case aliasing
        data.R                 # jasp_dataset / jasp_dataset_view (av2, ds2, Feather, D11 tokens)
        cache.R                # LocalDiskCas (JCAS1 + arrow/qs2/rds), hash_step_key(), Salsa tracker
        runtime.R              # jasp_analysis(), jasp_step(), check_limit(), progress(), run_analysis()
        results.R              # jasp_report() neo-v2 builder, JSON array hygiene, Arrow sidecars, outputs
        worker.R               # NNG Req0/Pair1 loop, nanonext::recv_aio abort plane, streaming
        dev.R                  # attach_dev_session() for RStudio / Positron / terminal + pkgload
        module.R               # jasp_module() registry + installed/loaded namespace discovery
        testing.R              # jasp_test_run(), expect_valid_document(), jasp_check()
    jaspGraphsNg/              # Pure-R, zero-JS Vega-Lite v6 DSL + canonical JASP plots
      DESCRIPTION
      NAMESPACE
      R/
        vl_dsl.R               # Pipe-friendly lazy Vega-Lite builder (vl_chart, vl_layer, ...)
        evidence.R             # BF symbol/display/Jeffreys threshold helpers
        descriptives.R         # jg_raincloud, jg_qq_plot, jg_bar_plot, jg_descriptives_interval, jg_scatter
        bayesian.R             # jg_prior_and_posterior, jg_bf_robustness, jg_bf_sequential, jg_bf_pizza
        custom.R               # jg_render_ggplot() Level 2 SVG/PNG + CAS recipe_key bridge
  modules/
    jaspDataDemoNg/            # Reference R NG module (0-input, 1-input sparse col, 2-input join)
    jaspTTestsNg/              # Reference statistical R NG module (parity vs classic jaspTTests)

RNgRunner/
  runner_ng.R                  # Thin CLI shim (mirrors RLegacyRunner/runner_jaspbase.R)
  library/                     # Dedicated staged runner library (jaspNg, jaspGraphsNg, nanonext, arrow, qs2, ...)
```

### 2.1 Minimal Dependency Budget

- **`jaspNg` `Imports:`** `arrow`, `jsonlite`, `nanonext`, `qs2`, `stats`, `tidyselect`, `utils` (+ built-in C `blake3` + C `SEXP` helpers in `src/`).
  - **No `tidyverse`/`dplyr`/`rlang` hard requirement** (keeps cold `Rscript` boot fast and sandboxed library footprint small; optional `Suggests:` `yyjsonr`, `tibble`, `pkgload`, `testthat`).
  - **No `V8`, Node.js, `htmlwidgets`, `plotly`, or `vegawidget` runtime dependency** — Vega-Lite is compiled and rendered in JASP's browser/QtWebEngine (`@jasp/results-ui`), never inside the sandboxed R worker.
- **`jaspGraphsNg` `Imports:`** `jaspNg`, `stats`, `utils` (`Suggests:` `ggplot2`, `svglite`, `ragg` for Level 2 custom escape-hatch plots only).
- **Why bundle C `blake3` in `jaspNg/src/`?** Guarantees **bit-for-bit identical** BLAKE3 digests across Rust (`jasp-data-runner`), Python (`jasp-sdk`), and R (`jaspNg`) for `DatasetFingerprints`, `output_column`/`output_dataset` `content_hash`, and Arrow sidecar filenames, with zero CRAN dependency risk.

---

## 3. Idiomatic R "Decorators": Analyses, Options & Steps

R lacks Python's `@decorator` syntax, so `jaspNg` uses clean, explicit constructor wrappers that work naturally with both standard assignment and R's native pipe (`|>`).

### 3.1 Declarative Typed Options (`jasp_options()`)

QML emits JSON objects with `camelCase` keys and JSON arrays. R's `jsonlite::fromJSON(..., simplifyVector = FALSE)` turns arrays into nested lists, creating classic R bugs with length-0 / length-1 vectors. `jasp_options()` eliminates this entire class of bugs at the boundary:

```r
TTestOptions <- jasp_options(
  dependent        = opt_vars(required = TRUE),                   # always character vector (len >= 0)
  grouping         = opt_string(default = "", alias = "groupingVariable"),
  alternative      = opt_enum(c("twoSided", "greater", "less"), default = "twoSided"),
  student          = opt_bool(default = TRUE),
  welch            = opt_bool(default = FALSE),
  ci_level         = opt_number(default = 0.95, min = 0.01, max = 0.9999),
  raincloud_plot   = opt_bool(default = FALSE),
  qq_plot          = opt_bool(default = FALSE),
  save_residuals   = opt_bool(default = FALSE)
)
```

**Mechanics:**
- **Automatic aliasing:** Every `snake_case` field name automatically generates its `camelCase` alias (`ci_level` ↔ `ciLevel`, `raincloud_plot` ↔ `raincloudPlot`), plus explicit `alias = "..."` overrides for irregular legacy QML names.
- **Strict coercion & vector normalization:**
  - `opt_vars()` always produces `character()` (never `NULL`, never a nested `list("a", "b")`).
  - `opt_bool()` / `opt_int()` / `opt_number()` / `opt_string()` enforce scalar length-1 types and optional `min`/`max` bounds.
  - `opt_list(item_schema)` normalizes QML repeatable rows (e.g. `pairedVariables`, `modelTerms`) into clean R lists of typed items.
- **Permissive unknown keys:** Extra keys from newer/older `.jasp` files are ignored silently (never fatal).
- **Structured validation errors:** Violations raise `jasp_validation_error` (class `c("jasp_validation_error", "error", "condition")`), which `worker.R` maps to `status = "validationError"` with a warning `CalloutNode` and D11-decoded message.
- **Schema introspection:** `options_accepted_names(TTestOptions)` returns all field names + aliases for `jasp_check()`.

### 3.2 Analysis "Decorator" (`jasp_analysis()`), `%jasp%` Operator & Module Registration

`jaspNg` exports a tiny, zero-magic binary infix operator `%jasp%` that simply applies the left-hand decorator closure to the right-hand function (or composes stacked decorators left-to-right):

```r
`%jasp%` <- function(decorator, target) {
  if (!inherits(decorator, "jasp_decorator")) {
    stop("Left-hand side of `%jasp%` must be a jasp decorator.", call. = FALSE)
  }
  decorator(target)
}
```

Every decorator (`jasp_analysis()`, `jasp_step()`) is **dual-mode**:
- **Infix style (recommended):** `name <- jasp_analysis(...) %jasp% function(data, opts) { ... }` — reads top-to-bottom like Python `@decorators`, zero extra indentation, zero collision with `rlang::%@%`, and supports stacking (`dec_outer(...) %jasp% dec_inner(...) %jasp% function(...)`).
- **Fully functional style (equivalent):** `name <- jasp_analysis(..., fn = function(data, opts) { ... })` or bare `jasp_step(function(view) { ... })`.

```r
independent_samples_ttest <- jasp_analysis("IndependentSamplesTTest", options = TTestOptions) %jasp%
  function(data, opts) {
    report <- jasp_report()
    ...
    report
  }
```

**Input mode inference (matching [ng-runner-sdk-spec.md §5.1](./ng-runner-sdk-spec.md#51-three-canonical-analysis-signatures)):**
- `input_mode = "auto"` inspects `names(formals(fn))`:
  - 1 formal parameter `(opts)` → `"none"` (0-input generator, `requiresData: false`).
  - 2 formal parameters where first parameter is named `"datasets"` (or explicit `input_mode = "multi"`) → `"multi"` (receives named list `list(left = Dataset, right = Dataset)`).
  - Otherwise `(data, opts)` → `"single"` (receives a single `jasp_dataset`).
- **Explicit module registry (in package `R/module.R`):**
  ```r
  MODULE <- jasp_module(
    name     = "jaspTTestsNg",
    version  = as.character(utils::packageVersion("jaspTTestsNg")),
    analyses = list(
      IndependentSamplesTTest = independent_samples_ttest,
      PairedSamplesTTest      = paired_samples_ttest
    ),
    ui_dir   = jasp_pkg_ui_dir("jaspTTestsNg")
  )
  ```
  - Exporting `MODULE` (or registering via `jasp_register_module(MODULE)` in `.onLoad`) eliminates brittle `.GlobalEnv` scanning and makes `pkgload::load_all()` instant and clean!
  - **100% standard R JASP package layout:** UI assets live directly in `inst/` (`inst/jasp-module.json`, `inst/Description.qml`, `inst/qml/*.qml`, `inst/icons/*.svg`) — identical to existing JASP R modules! On `R CMD INSTALL` (or `.JASPModule` bundle install), `inst/` unpacks into `<lib>/<PkgName>/`, so `basename(ui_dir) == name` holds natively and `provisioner.rs`'s existing `is_module_dir()` check finds it immediately. When running from an uninstalled source checkout via `pkgload::load_all()`, `jasp_pkg_ui_dir()` / `attach_dev_session()` binds `<tmp>/jasp-dev-ui/<PkgName>` as a symlink/junction to `<repo>/inst` so Qt Desktop sees the exact `<PkgName>` leaf folder while still hot-reloading live QML edits!

### 3.3 Step "Decorator" (`jasp_step()`) & `formals()`-Preserving Wrapper

```r
fit_ttest_var <- jasp_step(
  cache    = "auto",
  version  = 1L,
  max_rows = 500000L,
  limit_id = "ttest_fit",
  title    = "Independent Samples T-Test"
) %jasp% function(view, alternative = "twoSided", ci_level = 0.95) {
  df <- view$to_data_frame(include_row_id = TRUE)
  # ... run stats::t.test(), compute Cohen's d, return plain R list ...
}
```

Also supports plain functional calls (`jasp_step(function(view, ...) { ... })` with defaults `cache = "auto"`, `version = 1L`, `max_cache_bytes = 64 MiB`, `overridable = TRUE`, or `jasp_step(cache = "always", fn = function(...) { ... })`).

**Key Wrapper Mechanics (Verified in R 4.6 via `Rscript` + `codetools::checkUsage`):**
- **Zero-collision one-line wrapper + exact `formals(fn)` preservation:** `make_step_wrapper()` sets `formals(wrapper) <- formals(fn)` and `environment(wrapper) <- new.env(parent = environment(fn))` (preserving lexical scope for dependent defaults like `n = length(x) + OFFSET`), with a single-line body `.__jasp_dispatch__(.__jasp_fn__, .__jasp_meta__, base::environment(), base::sys.function())`. Keeping zero local variables inside `wrapper` prevents any collision with user parameter names (even `nm`, `val`, `fn`, `environment`), preserves `missing(arg)` and `NULL` defaults (`present[nm] <- list(val)`), passes `codetools::checkUsage()` (`R CMD check`) with 0 warnings, keeps RStudio/Positron autocomplete intact, and guarantees **canonical default-argument hashing** (`fit_ttest_var(view)` and `fit_ttest_var(view, alternative = "twoSided", ci_level = 0.95)` hash to the identical BLAKE3 key).
- **Intact original closure & `srcref`:** The original user function is stored unmodified inside the wrapper environment, so clicking a gutter breakpoint inside the step body in RStudio or Positron hits on the exact source line.
- **Automatic name binding:** When `jasp_module()` / `.onLoad()` initializes a package namespace, it walks `ls(ns, all.names = TRUE)` once and stamps `meta$module <- pkg_name` and `meta$name <- sym` (defaulting `limit_id` and `title`) onto every `jasp_step_fn` binding — authors never have to type the step function name twice. Outside a package (interactive scripts/tests), it falls back to `match.call()[[1L]]`.

---

## 4. Auto-Dependency Tracking & Adaptive Step Caching in R

This is the core differentiator of `jaspNg`. It delivers **100% parity** with Python's implicit-DAG CAS while adding **Salsa-style dynamic read-tracking** tailored to how R statisticians naturally write analyses.

### 4.1 Execution Flow of a `jasp_step()` Call

When a `jasp_step` wrapper `step_fn(...)` is called:

```mermaid
flowchart TD
    Call["step_fn(args...) invoked"] --> Cancel1["1. jasp_check_cancelled()"]
    Cancel1 --> Limits["2. Check declarative limits<br/>(max_rows / max_cols / max_cells in O(1))"]
    Limits --> Bypass{"Active ctx & cache<br/>& cache != 'never'?"}
    Bypass -- No --> RunDirect["Run fn() inline + cancel check"]
    Bypass -- Yes --> ForceArgs["3. Force arguments in caller frame<br/>(resolves R lazy promises cleanly)"]
    ForceArgs --> HasTracked{"Any arg is tracked<br/>jasp_options or unprojected Dataset?"}
    HasTracked -- No --> DirectKey["4a. Compute direct BLAKE3 step key<br/>(STEP_REF / DATA fingerprint / args)"]
    DirectKey --> Probe["5. Probe LocalDiskCas(key)"]
    HasTracked -- Yes --> IndexProbe["4b. Probe Salsa DepIndex(base_key)<br/>Verify recorded (read_opts, read_cols) match"]
    IndexProbe -- Match --> Hit["CAS Hit: decode_value(blob)<br/>Register SEXP provenance in ctx$value_keys"]
    Probe -- Hit --> Hit
    IndexProbe -- Miss --> RunTracked["6. Push child ReadTracker onto ctx$read_stack<br/>Time & execute fn() inside step scope"]
    Probe -- Miss --> RunPlain["6. Time & execute fn() inside step scope"]
    RunTracked --> PopTracker["Pop ReadTracker; merge reads into parent step"]
    PopTracker --> PersistCheck
    RunPlain --> PersistCheck{"7. Persist?<br/>always OR (auto & dt >= 15ms)"}
    PersistCheck -- Yes --> ExtPtrCheck{"jasp_has_externalptr(val)?"}
    ExtPtrCheck -- Unsafe --> WarnSkip["Warn & skip CAS write"]
    ExtPtrCheck -- Safe --> Encode["Encode (Arrow LZ4 / qs2 / RDS)<br/>Check <= max_cache_bytes (64 MiB)"]
    Encode -- Fits --> PutCAS["Atomic write blob (+ DepIndex if tracked)"]
    Encode -- TooLarge --> WarnSkip
    PersistCheck -- No --> RegProv["8. Register SEXP address & list elements<br/>in ctx$value_keys (O(1) DAG edge)"]
    PutCAS --> RegProv
    WarnSkip --> RegProv
    RegProv --> Ret["Return value"]
```

### 4.2 Dual-Mode Provably Sound Auto-Depends

#### Mode A — Explicit Projection & Pure Args (Primary, Zero-Indirection Fast Path)
Identical to Python's `@jasp.step`:
```r
view <- data$select(c(opts$dependent, opts$grouping))
fit  <- fit_ttest_var(view, alternative = opts$alternative, ci_level = opts$ci_level)
qq   <- build_qq_data(fit$residuals, fit$row_ids)
```
- `view` hashes in $O(1)$ via its column-granular BLAKE3 `fingerprint` (`jasp-data-v1\0...`). Editing an unrelated column in the dataset does **not** change `view$fingerprint` → instant CAS hit!
- For multi-dataset steps receiving a named list of datasets/views (e.g. `list(left = view_l, right = view_r)`), recursive map hashing hashes each sorted slot key paired with `"DATA:" || slot_view$fingerprint` in $O(1)$ (and declarative shape limits inspect the first `DatasetView`/`Dataset` argument or active `ctx$dataset`, matching Python's `_inspect_step_shape`).
- `fit` and `fit$residuals` hash in $O(1)$ via `STEP_REF:<fit_key>` and `STEP_REF:<fit_key>$residuals` → **zero re-hashing** of large residual vectors, fitted `lm`/`brmsfit` objects, or MCMC draw matrices!

#### Mode B — Salsa-Style Dynamic Read-Tracking (Seamless Porting of `(data, opts)` Functions)
Many R authors (especially when porting existing `jaspBase` analyses) naturally pass the entire `opts` object into a step: `fit_model(data, opts)`. Hashing all 80 fields of `opts` would falsely bust the cache whenever a plot checkbox flips.

`jaspNg` solves this **soundly** via a read-tracking proxy on `jasp_options` and `jasp_dataset`:
1. **`$.jasp_options` & `[[.jasp_options`:** Every field read `opts$alternative` records `"alternative"` in the topmost `ReadTracker` on `ctx$read_stack`.
2. **`Dataset$select(cols)` & `Dataset$col(name)`:** Recording accessed column names inside an unprojected `Dataset` tracks the exact subset of columns read.
3. **Whole-object escape hatches taint safely:** Calling `as.list(opts)`, `names(opts)`, or `data$to_data_frame()` (unprojected) sets `tracker$read_all_opts <- TRUE` / `tracker$read_all_cols <- TRUE`, falling back conservatively to hashing the full object.
4. **Nested step propagation:** When a child step pops its `ReadTracker`, all recorded reads merge into the enclosing parent step's `ReadTracker`.
5. **Two-level CAS index (`<cas_root>/idx_<base_key>`):**
   - Stores a compact list of up to 8 recent traces: `list(read_opts = c("dependent", "grouping", "alternative"), read_cols = c(...), trace_hash = "<blake3>", blob_key = "<blake3>")`.
   - On rerun, `jaspNg` checks each trace's `read_opts` and `read_cols` values against the incoming `opts` / `data`. If `BLAKE3(incoming[read_opts], incoming_col_hashes[read_cols]) == trace_hash`, it loads `blob_key` directly — **100% mathematically sound** for deterministic functions (identical to Rust's Salsa / Nix incremental verification: if every input read during the previous deterministic run has the exact same value, control flow cannot diverge to read any other field!).
6. **R Lazy Evaluation (Promise) Safety:**
   - R passes arguments as lazy promises! If a caller writes `my_step(view, opts$alternative)`, evaluating `opts$alternative` *inside* `my_step` after pushing the child tracker would attribute `opts$alternative` to the child instead of the caller.
   - **Rule:** The `jasp_step` wrapper evaluates (`force()`s) all positional/named arguments in the caller's tracking scope **before** pushing its own child `ReadTracker`. Thus `opts$alternative` is hashed directly as a scalar argument of `my_step`, while reads *inside* `my_step`'s body on a passed `opts` object are tracked in `my_step`'s child tracker. Zero promise leakage!

### 4.3 $O(1)$ DAG Provenance Without Mutating User R Objects

How do we tag step outputs for $O(1)$ `STEP_REF` lookup in R without breaking `identical()`, `all.equal()`, or S4/S7 objects?

- **DO NOT** stamp attributes onto user objects (attributes break `identical(x, y)` and trigger copy-on-modify on vectors!).
- **INSTEAD**, `jaspNg/src/jasp_ng_native.c` provides a 10-line C primitive:
  ```c
  SEXP jasp_sexp_addr(SEXP x) {
    char buf[32];
    snprintf(buf, sizeof(buf), "%p", (const void *)x);
    return Rf_mkString(buf);
  }
  ```
- R's garbage collector is **non-moving** (mark-and-sweep generational pool): a `SEXP`'s pointer address **never changes** while referenced!
- Inside `RunContext`, `ctx$value_keys` (an R hash environment) maps `addr -> step_key`, while `ctx$value_refs` retains a reference to each step return value for the duration of the run (exact 1:1 mirror of Python's `ctx.value_keys[id(val)] = (val, key)`).
- **Primitive scalar skip:** Length-1 logical/integer/double/character/NULL values are skipped from `value_keys` (avoiding R's global scalar/CHARSXP interning pool aliasing, just like Python skips small ints/strings).
- **Unpacked list element registration:** When a step returns a `list` (named or unnamed), `jaspNg` also registers each non-primitive top-level element (`paste0(key, "$", nm)` or `paste0(key, "[[", i, "]]")`) so passing `fit$draws` or `fit$model` to a downstream step still hits $O(1)$ `STEP_REF`!

### 4.4 Code Fingerprinting & Dev Auto-Invalidation (`strip_srcref`)

In `dev = TRUE` sessions (or when `code_hash = TRUE`), `jaspNg` hashes the step function's normalized body + formals into the step key:
- Strips `srcref`, `srcfile`, and `wholeSrcref` attributes recursively from `body(fn)` and `formals(fn)` (reusing the proven technique from `refactor_design/strip_srcref_test.R`) so comments and formatting edits never bust the cache, while real code edits followed by `pkgload::load_all()` automatically invalidate only modified steps and their downstream dependents!
- In production (`dev = FALSE`), the key uses `module_version` + explicit `version` (avoiding AST-walk overhead on every call and matching Python's `jasp-step-v1`).

### 4.5 Tiered R CAS Serialization & R-Specific Safety Guards

Blob header follows [ng-runner-sdk-spec.md §6.3](./ng-runner-sdk-spec.md#63-local-disk-cas-storage-contract) (`"JCAS1"` + 1-byte codec tag; isolated by `runtime_abi_tag = "r4.6"`):

| Tag | Codec | Target R Types | Notes |
|---|---|---|---|
| `10` | `r_arrow_ipc_lz4` | `arrow::Table`, Arrow-clean `data.frame` / `tibble` (`nrow >= 1000`) | Zero-copy C++ LZ4 Feather (`arrow::write_feather(..., compression = "lz4")`) |
| `11` | `r_qs2_zstd` | General R objects (`lm`, `glm`, `aov`, `lme4`, `BFBayesFactor`, `lavaan`, lists, matrices, factors, S3/S4/S7) | `qs2::qs_serialize(val, compress_level = 3L)` — 5–15× faster & much smaller than `saveRDS()` |
| `12` | `r_rds_raw` | Fallback if `qs2` disabled | `base::serialize(val, NULL, xdr = FALSE)` + zstd |

**Three Critical R Serialization Hazards Solved Up Front:**
1. **External Pointers (`EXTPTRSXP`) & Connections:**
   - Objects containing raw C/C++ pointers (`arrow::Table` outside tag 10, `DBI` connections, `Rcpp` modules, `torch` tensors, compiled Stan pointers) serialize as dead NULL pointers and segfault on reload!
   - `jasp_has_externalptr(val)` in `jasp_ng_native.c` performs a fast cycle-safe recursive `SEXP` walk (skipping package namespaces and `globalenv()`). If an unsafe `EXTPTRSXP` is found, `jaspNg` logs a clear stderr warning and skips CAS write cleanly (unless the object's S3 class implements the opt-in `jasp_cas_encode()` / `jasp_cas_decode()` generics!).
2. **`formula` / `lm()` Enclosing Environment Bloat:**
   - In R, `y ~ x` captures the calling function's entire evaluation frame as `environment(formula)`, which can silently balloon an `lm` object from 50 KB to 200 MB on serialization!
   - `jaspNg` enforces `DEFAULT_MAX_CACHE_BYTES = 64 MiB` on `cache = "auto"` steps (skipping oversized blobs with a helpful warning mentioning `jasp_strip_env()` / `environment(f) <- baseenv()`) and exports `jasp_strip_model_env(fit)` as a helper.
3. **Stochastic Step RNG Determinism:**
   - Steps with `cache = "always"` (e.g. MCMC, bootstrap, permutation tests) should accept an explicit `seed` parameter and restore `.Random.seed` on exit via `jasp_with_seed(seed, { ... })` so cache hits and misses leave identical RNG state for subsequent steps.

---

## 5. R Data Layer (`jasp_dataset` & `jasp_dataset_view`)

Built directly on the hard-won performance discoveries in `jaspRunner/R/data.R` and `jaspRunner/R/runner.R`:

### 5.1 Zero-Waste Arrow Reading Rules

1. **NEVER call `arrow::read_feather(path, as_data_frame = FALSE)$schema`:** As empirically measured in `jaspRunner`, that materializes the entire file into RAM just to read the footer! Always read `av2`/`ds2` JSON manifests in $O(1)$, or use `arrow::RecordBatchFileReader$create(arrow::ReadableFile$create(path))$schema` for monolithic Feather files.
2. **NEVER call `Schema$GetFieldByName()` in a loop:** $O(k^2)$ on wide datasets (5.7 s at 10k columns). Always build an $O(1)$ hash environment (`list2env`).
3. **Clumped-Blob Batching:** Group projected columns by distinct physical `.arrow` blob path and pass `col_select = tidyselect::all_of(want_cols)` so each physical file is opened once.
4. **Copy-Free Factor Coercion:** Preserve Arrow dictionary factors directly without rebuilding via `factor(vals, levels = ...)` (avoiding $O(N)$ re-matching).

### 5.2 Public Data Handle API

```r
# Properties & metadata (all O(1), zero rows read from disk)
data$dataset_id        # e.g. "ds-1"
data$columns           # physical/logical column names
data$display_columns   # decoded human-readable names in schema order
data$num_rows          # integer row count (post-filter)
data$num_cols          # integer column count
data$base_rows         # pre-filter base dataset row count
data$base_row_rev      # integer base row revision (concurrency guard)
data$fingerprint       # BLAKE3 digest of full dataset

# Enforced column projection (returns jasp_dataset_view)
view <- data$select(c(opts$dependent, opts$grouping))
view$fingerprint       # O(1) column-granular BLAKE3 digest (order-independent)
view$num_rows          # O(1)
view$num_cols          # O(1)
view$select(c("other")) # -> ERROR (jasp_projection_error): column outside view!

# Materialization (reads ONLY projected columns)
df  <- view$to_data_frame(include_row_id = TRUE)   # base data.frame (+ 0-based integer __row_id)
tbl <- view$to_arrow(include_row_id = FALSE)       # zero-copy arrow::Table
tib <- view$to_tibble(include_row_id = FALSE)      # tibble (if installed)

# D11 decoding helpers
data$display_name(col) # exact schema-gated lookup
jasp_decode(text)      # decode tokens across active RunContext datasets (for Level 2 plots)
```

**Huge R Win with D11 Token Space:** Because `data` exposes valid ASCII identifiers (`jasp_enc_hex_...`), R formulas like `stats::as.formula(paste(opts$dependent, "~", paste(opts$covariates, collapse = " + ")))` work cleanly **without backticks or brittle formula rewriting**, even when user columns contain spaces, Unicode math symbols, `+`, `:`, `*`, or `-`! All outgoing tables, plots, progress labels, and errors are decoded cleanly at the output boundary.

---

## 6. Results Builder (`jasp_report`) & JSON Serialization Discipline

### 6.1 `jasp_report()` API

`jasp_report()` returns a lightweight mutable S3 environment-backed builder (zero `R6` overhead, clean `$` method syntax matching Python's `Report`):

```r
report <- jasp_report()

# Skeleton placeholder + progressive streaming
report$pending("tables/main", "Independent Samples T-Test", node_type = "table")

# Full-precision APA table
report$table(
  id      = "tables/main",
  title   = "Independent Samples T-Test",
  columns = list(
    jasp_col("var", "Variable", type = "string"),
    jasp_col("t",   "t",        type = "number", symbol = "t"),
    jasp_col("df",  "df",       type = "number"),
    jasp_col("p",   "p",        type = "pvalue", symbol = "p"),
    jasp_col("ci_lo", "Lower",  type = "number", overtitle = "95% CI"),
    jasp_col("ci_hi", "Upper",  type = "number", overtitle = "95% CI")
  ),
  rows = list(
    list(var = opts$dependent, t = fit$statistic, df = fit$parameter,
         p = fit$p.value, ci_lo = fit$conf.int[1], ci_hi = fit$conf.int[2])
  ),
  footnotes = list(
    jasp_footnote("f1", "Student's t-test.", target = "table")
  )
)

# Optional step-limit-guarded section (turns StepLimitExceeded into inline "Run anyway" card)
report$optional("plots/qq", title = "Q-Q Plot", {
  chart <- build_qq_step(view)
  report$plot("plots/qq", "Q-Q Plot of Residuals", chart, width = 440L, height = 320L)
})

# Supporting nodes
report$section("sec/assumptions", "Assumption Checks", children = list(...))
report$text("notes/method", "Computed via Welch's approximation.", format = "markdown")
report$callout("warn/normality", "Shapiro-Wilk indicates departure from normality.", level = "warning")
report$code("syntax/r", "t.test(y ~ g, data = df)", language = "r")

# Declarative analysis data outputs (atomic Arrow IPC staging under _outputs/)
report$output_column(
  key         = "residuals",
  name        = "Residuals",
  values      = fit$residuals,
  row_ids     = fit$row_ids,          # 0-based __row_id for sparse filtered/NA-dropped scatter!
  target      = data,
  column_type = "scale",
  commit      = "auto"
)
report$output_dataset(
  key         = "joined",
  title       = "Joined Dataset",
  data        = joined_df,
  commit      = "manual"
)
```

### 6.2 Solving R's `jsonlite` Serialization Traps Permanently

In R, `jsonlite::toJSON(..., auto_unbox = TRUE)` has two notorious bugs for strict TypeScript schemas (`neo-v2.ts`):
1. **Length-1 vectors unbox to scalars:** `list(nodes = list(one_node))` works, **but** `c("colA")` unboxes to `"colA"` instead of `["colA"]`!
2. **`NA` vs `NaN` vs `Inf`:** `jsonlite`'s default `na = "string"` turns `NA` into `"NA"` instead of JSON `null`, and `na = "null"` turns `NaN`/`Inf` into `null` instead of `"NaN"`/`"Inf"`!

**`jaspNg`'s Canonical Serializer Guarantees:**
- Every array field in `ResultDocument` (`nodes`, `children`, `columns`, `rows`, `footnotes`, `diagnostics`, `columnNames`, `preview$columns`, `preview$rows`, `data_outputs$columns`, `data_outputs$datasets`) and Vega-Lite array keys (`layer`, `vconcat`, `hconcat`, `concat`, `params`, `values`, `fields`, `domain`, `tooltip`, `strokeDash`) is explicitly wrapped with `I(...)` (`AsIs`) when constructed, ensuring **length-0 → `[]` and length-1 → `[x]` ALWAYS**.
- A dedicated pre-walk normalizer converts:
  - `NA` (any atomic NA, except `NaN`) → `NULL` (serialized as JSON `null`)
  - `is.nan(x)` → `"NaN"`
  - `is.infinite(x) & x > 0` → `"Inf"`
  - `is.infinite(x) & x < 0` → `"-Inf"`
- Serializes with `jsonlite::toJSON(obj, auto_unbox = TRUE, null = "null", na = "null", digits = NA)` (`digits = NA` preserves full IEEE 754 float64 precision for `@jasp/results-ui`'s live rounding!). When `yyjsonr` is installed, an opt-in fast path produces identical output 10× faster.

### 6.3 R → Arrow Type Normalization for Declarative Data Outputs

When staging `report$output_column()` or `report$output_dataset()` Arrow IPC files under `_outputs/` for Rust `jasp-data-runner` ingestion:
- `ordered` factor → extract `levels(x)` into `jasp:levels`, default `jasp:type = "ordinal"`, cast values to Arrow `utf8`.
- `factor` → extract `levels(x)` into `jasp:levels`, default `jasp:type = "nominal"`, cast values to Arrow `utf8`.
- `character` → Arrow `utf8`, default `jasp:type = "nominal"`.
- `numeric` (`double`) / `integer` → Arrow `float64` / `int32`, default `jasp:type = "scale"`.
- `logical` → Arrow `bool`, default `jasp:type = "nominal"`.
- All-`NA` vectors → Arrow `float64` nulls (matching Python's `_normalize_arrow_array()`).
- Optional `row_ids` (from `df[["__row_id"]]`) is cast to `int32` as column `__row_id` alongside `value`, stamping `expected_row_rev = target$base_row_rev` and BLAKE3 `content_hash` (`jasp-col-out-v1\0...` / `jasp-ds-out-v1\0...`).

---

## 7. Visualization in R NG: Vega-Lite & `jaspGraphsNg`

### 7.1 Design Decision: Pure-R Lazy Vega-Lite Builder (Zero JS Runtime in R)

| Approach | Pros | Cons | Verdict |
|---|---|---|---|
| `vegawidget` / `V8` | Mature R ecosystem | Pulls in `htmlwidgets`/JS machinery; unnecessary since R never renders Vega | Support via `as_vegaspec()` interop only |
| `plotly::ggplotly()` | Translates existing ggplot2 | Breaks APA/Dark theming, no `PlotEditorDrawer`, huge JSON, S7 memory bloat | **Rejected** |
| **Pure-R `jaspGraphsNg` (`vl_*` DSL + `jg_*` primitives)** | Zero JS deps, lazy `data.frame` → automatic `.arrow` sidecar for `>3,000` rows, theme-free, exact `PlotEditorDrawer` & `_row_id` selection compatibility | New R package to author (~1,500–2,000 LOC) | **Selected (Level 1)** |
| `ggplot2` / `qgraph` → `svglite` + CAS `recipe_key` | 100% compatibility with specialized CRAN graphics | Static SVG; re-render requires runner round-trip (still fast via CAS `recipe_key`) | **Selected (Level 2 Escape Hatch)** |

### 7.2 Pipe-Friendly Lazy Vega-Lite DSL (`vl_*`)

Any R module author can build bespoke interactive Level 1 plots outside `jg_*` primitives using `jaspGraphsNg`'s lightweight `vl_*` grammar (or pass a raw Vega-Lite R list directly to `report$plot()`):

```r
chart <- vl_chart(df) |>
  vl_mark_circle(size = 45, opacity = 0.78) |>
  vl_encode(
    x       = vl_q("x", title = x_label),
    y       = vl_q("y", title = y_label),
    color   = vl_n("group", title = group_label),
    tooltip = list(vl_q("_row_id", title = "Row"), vl_q("x"), vl_q("y"))
  ) |>
  vl_select_points(name = "jasp_select", fields = "_row_id") |>
  vl_properties(width = 480L, height = 340L)

report$plot("plots/custom_scatter", "Custom Scatter Plot", chart)
```

**Why Lazy `data.frame` Attachment Matters:**
- `vl_chart(df)` stores `df` as an R `data.frame` inside the `jasp_vl_spec` S3 object without converting rows to JSON yet.
- Inside `report$plot(id, title, spec)`:
  1. Walks the `jasp_vl_spec` tree (`layer`, `vconcat`, `hconcat`, `concat`, `spec`) without mutating the caller's object.
  2. Tallies `total_rows` and detects whether `"_row_id"` exists in any data frame → populates `node$rowCount` and `node$selectable`.
  3. For any data frame with `nrow(df) > ARROW_SIDECAR_MIN_ROWS` (default `3000L`, overridable via `JASP_PLOT_ARROW_MIN_ROWS`), writes an uncompressed Arrow IPC sidecar via `arrow::write_feather(df, ..., compression = "uncompressed")` to `<output_dir>/plotdata_<safe_prefix>_<blake3_12>.arrow`, replaces `data` with `list(url = fname, format = list(type = "arrow"))`, and **never** converts 100k rows to JSON!
  4. For small data frames (`<= 3000` rows), converts row-wise (`jsonlite` / columnar-to-records) into `data = list(values = ...)` with IEEE NaN/Inf hygiene.

### 7.3 `jaspGraphsNg` Canonical Chart Catalog (1:1 Parity with Python `jasp-graphs`)

All builders emit strictly **theme-free** `jasp_vl_spec` objects conforming to `@jasp/results-core`'s `getPrimaryPanel()` and `inspectPlotAxes()` conventions:

- **Frequentist / Descriptive:**
  - `jg_raincloud(groups, values, row_ids = NULL, horizontal = FALSE, ...)` (half-violin KDE + boxplot + jittered `_row_id` selectable points)
  - `jg_qq_plot(residuals, row_ids = NULL, ci_level = 0.95, ...)`
  - `jg_bar_plot(labels, means, lower, upper, ...)`
  - `jg_descriptives_interval(labels, means, lower, upper, ...)`
  - `jg_scatter(x, y, group = NULL, row_ids = NULL, marginal_x = "none", marginal_y = "none", fit = "none", ...)` (uses unstacked `stack = NULL` densities + explicit `mark_line` with `order` on horizontal right marginal, matching verified Vega-Lite fixes)
- **Bayesian:**
  - `jg_prior_and_posterior(delta, prior_y, post_y, bf10, median, ci, ...)`
  - `jg_bf_robustness(r_vals, bf_vals, user_r, wide_r, ultrawide_r, ...)`
  - `jg_bf_sequential(n_vals, bf_vals, ...)`
  - `jg_bf_pizza(bf10, hypothesis = "two-sided", ...)`
  - Evidence helpers: `jg_bf_symbol()`, `jg_bf_display_value()`, `jg_bf_posterior_probs()`, `jg_jeffreys_evidence_label()`, `jg_jeffreys_thresholds()`

### 7.4 Level 2 Escape Hatch (`ggplot2` / `qgraph` / Base R Graphics + CAS `recipe_key`)

```r
# Store only compact statistical recipe data in CAS — NEVER a 200 MB S7 ggplot object!
recipe <- list(adj_matrix = net_mat, node_labels = jasp_decode(labels), layout = coords)
recipe_key <- jasp_cas_put_recipe(recipe)

svg_rel <- jg_render_custom_plot(
  id     = "plots/network",
  width  = 520,
  height = 420,
  format = "svg",
  draw   = function(theme) {
    # Draw using ggplot2 + svglite::svglite(), qgraph, semPlot, etc. honoring theme$mode/palette
    draw_network(recipe, theme = theme)
  }
)
report$custom_plot("plots/network", "Gaussian Graphical Model",
                   asset = svg_rel, recipe_key = recipe_key, editable = TRUE)
```

---

## 8. Worker Runtime, Cooperative Abort & RStudio/Positron Live Attach

### 8.1 Single-Threaded R Worker & Non-Blocking `nanonext` Abort Plane

Because R's interpreter is single-threaded (calling R APIs from a background OS thread corrupts R's stack/GC), `jaspNg::run_worker()` reuses the exact, battle-tested two-plane `nanonext` architecture already proven in `jaspRunner/R/runner.R`:

1. **Handshake:** `nanonext::socket("req", dial = control_url)` → send framed `register` with `environment = list(runtime = "r-ng", runtime_version = as.character(getRversion()), sdk_version = ..., view_formats = I(list("av2")), result_schemas = I(list("neo-v2")))` → parse `register_ack`.
2. **Data Channel:** `nanonext::socket("poly", dial = channel_url)` + `nanonext::pipe_notify(sock, cv = cv, remove = TRUE, flag = TRUE)`.
3. **Mid-Run Abort Plane:**
   - Before invoking `run_analysis()`, `arm_abort_plane(sock, work)` posts a single asynchronous `nanonext::recv_aio(sock, mode = "raw")` (C-level NNG thread listens on the socket with zero R thread interaction!).
   - `jasp_check_cancelled()` checks `nanonext::unresolved(ra$data)` in microseconds (zero blocking!). If an `abort` matching the active `work_id` arrived, it signals condition `structure(list(message = ...), class = c("jasp_cancelled", "condition"))`.
   - **Crucial R Idiom:** `jasp_cancelled` inherits from `"condition"` — **NOT** `"error"`! That guarantees a module author's `tryCatch(fit_model(), error = function(e) fallback)` will **never** accidentally catch and swallow an orchestrator cancellation!
   - **Native C/C++/JAGS/Stan Loops:** Packages exposing R progress callbacks (e.g. JAGS text/custom progress bar, Stan refresh callback, `lapply` loops) can invoke `jasp_check_cancelled()` or `pb$advance()` at each iteration; opaque blocking C calls are handled cleanly by the orchestrator's hang-detector / runner recycle.
4. **Streaming Partials & Progress:** Inside `run_analysis()`, `on_progress` and `on_partial_results` send framed `status = "running"` envelopes directly on the `Pair1` socket (`nanonext::send(..., block = 500L)`), throttled at `0.2 s` / `0.25 s`.

### 8.2 Interactive RStudio / Positron Live Attach (`jaspNg::attach_dev_session()`)

```r
# Inside RStudio, Positron, or an R terminal in your module checkout:
pkgload::load_all()
jaspNg::attach_dev_session()
```

- Auto-discovers `<orch_root>/worker-url` (or accepts `url = "tcp://..."` for remote/Docker/WSL).
- Scans `loadedNamespaces()` (picking up `pkgload::load_all()` immediately!) and `.libPaths()` for packages exporting a `jasp_module` (`MODULE`), or accepts explicit `path = "."` / `modules = MODULE`.
- Registers with `dev = TRUE, priority = 10` so JASP Desktop immediately routes analyses to this RStudio console.
- Runs analyses directly on the **main R console thread**, so `browser()`, RStudio/Positron visual gutter breakpoints, `debugonce()`, and `options(error = recover)` work natively!
- Uses a fresh per-attach temporary CAS directory (cleaned up on detach) + `code_hash = "auto"` so `pkgload::load_all()` invalidates only modified steps.
- Optional `auto_reload = TRUE` calls `pkgload::load_all(path, quiet = TRUE)` when source `.R` file mtimes change before dispatching the next work unit!
- Press **Stop / Esc / Ctrl+C** to cleanly send `deregister` and revert JASP to bundled workers.

---

## 9. Complete End-to-End R NG Examples

### 9.1 Single-Dataset Analysis (Steps, Limits, `optional()`, Vega-Lite, Sparse Output Column)

```r
# R/independent_ttest.R
TTestOptions <- jasp_options(
  dependent      = opt_vars(required = TRUE),
  grouping       = opt_string(default = "", alias = "groupingVariable"),
  alternative    = opt_enum(c("twoSided", "greater", "less"), default = "twoSided"),
  ci_level       = opt_number(default = 0.95, min = 0.01, max = 0.9999),
  raincloud_plot = opt_bool(default = FALSE),
  qq_plot        = opt_bool(default = FALSE),
  save_residuals = opt_bool(default = FALSE)
)

fit_ttest_step <- jasp_step(
  cache = "auto", version = 1L, max_rows = 500000L,
  limit_id = "ttest_fit", title = "Independent Samples T-Test"
) %jasp% function(view, alternative, ci_level) {
  y_col <- view$columns[1L]
  g_col <- view$columns[2L]
  df <- view$to_data_frame(include_row_id = TRUE)
  df <- df[stats::complete.cases(df[, c(y_col, g_col)]), , drop = FALSE]
  alt_r <- switch(alternative, twoSided = "two.sided", greater = "greater", less = "less")
  g <- droplevels(as.factor(df[[g_col]]))
  if (nlevels(g) != 2L) jasp_validation_error("Grouping variable must have exactly 2 levels.")
  y <- as.numeric(df[[y_col]])
  tt <- stats::t.test(y ~ g, var.equal = TRUE, alternative = alt_r, conf.level = ci_level)
  group_means <- tapply(y, g, mean)
  resid <- y - unname(group_means[as.character(g)])
  list(t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value,
       ci = as.numeric(tt$conf.int), residuals = resid, row_ids = df[["__row_id"]],
       values = y, groups = as.character(g))
}

build_qq_step <- jasp_step(
  cache = "auto", max_rows = 100000L,
  limit_id = "ttest_qq_plot", title = "Q-Q Plot"
) %jasp% function(residuals, row_ids) {
  jaspGraphsNg::jg_qq_plot(residuals, row_ids = row_ids)
}

independent_samples_ttest <- jasp_analysis("IndependentSamplesTTest", options = TTestOptions) %jasp%
  function(data, opts) {
    report <- jasp_report()
    if (length(opts$dependent) == 0L || !nzchar(opts$grouping)) return(report)

    rows <- list()
    fits <- list()
    for (var in opts$dependent) {
      view <- data$select(c(var, opts$grouping))
      fit  <- fit_ttest_step(view, opts$alternative, opts$ci_level)
      fits[[var]] <- fit
      rows[[length(rows) + 1L]] <- list(
        var = var, t = fit$t, df = fit$df, p = fit$p,
        ci_lo = fit$ci[1L], ci_hi = fit$ci[2L]
      )
    }

    report$table(
      id = "tables/ttest", title = "Independent Samples T-Test",
      columns = list(
        jasp_col("var", "Variable", type = "string"),
        jasp_col("t", "t", type = "number", symbol = "t"),
        jasp_col("df", "df", type = "number"),
        jasp_col("p", "p", type = "pvalue", symbol = "p"),
        jasp_col("ci_lo", "Lower", type = "number", overtitle = "CI"),
        jasp_col("ci_hi", "Upper", type = "number", overtitle = "CI")
      ),
      rows = rows
    )

    if (isTRUE(opts$qq_plot)) {
      for (var in opts$dependent) {
        report$optional(paste0("plots/qq/", var), title = "Q-Q Plot", {
          chart <- build_qq_step(fits[[var]]$residuals, fits[[var]]$row_ids)
          report$plot(paste0("plots/qq/", var), paste0("Q-Q Plot — ", var), chart)
        })
      }
    }

    if (isTRUE(opts$save_residuals)) {
      for (var in opts$dependent) {
        report$output_column(
          key = paste0("resid_", var), name = paste0("Residuals_", var),
          values = fits[[var]]$residuals, row_ids = fits[[var]]$row_ids,
          target = data, column_type = "scale", commit = "auto"
        )
      }
    }
    report
  }
```

### 9.2 Multi-Dataset Join & 0-Input Generator

```r
# Multi-dataset input: inferred `input_mode = "multi"` from `datasets` parameter
join_datasets <- jasp_analysis("JoinDatasets", options = JoinOptions) %jasp%
  function(datasets, opts) {
    report <- jasp_report()
    ldf <- datasets$left$to_data_frame()
    rdf <- datasets$right$to_data_frame()
    joined <- merge(ldf, rdf, by.x = opts$left_key, by.y = opts$right_key, all.x = (opts$how != "inner"))
    report$output_dataset(key = "joined", title = opts$output_title, data = joined, commit = "manual")
    report
  }

# 0-input generator: inferred `input_mode = "none"` from single `(opts)` parameter
simulate_dataset <- jasp_analysis("SimulateDataset", options = SimOptions) %jasp%
  function(opts) {
    report <- jasp_report()
    df <- jasp_with_seed(opts$seed, data.frame(x = stats::rnorm(opts$n), y = stats::rnorm(opts$n)))
    report$output_dataset(key = "simulated", title = "Simulated Data", data = df, commit = "auto")
    report
  }
```

---

## 10. Orchestrator, Sandbox & Packaging Integration

Integrating R NG requires **zero Desktop C++ or `@jasp/results-ui` changes** and only two targeted additions in `orchestrator/`:

### 10.1 Provisioner Runtime Dispatch (`orchestrator/crates/orchestrator/src/provisioner.rs`)

1. **Discovery (`scan_libset_with_options`):**
   - When scanning bundled R `libset` roots and `<user_modules_dir>/module_libs/`, `is_module_dir(pkg)` already matches `<pkg>/Description.qml`. Inspect `<pkg>/jasp-module.json` (installed from `inst/jasp-module.json`) alongside `DESCRIPTION`.
   - If `"runtime": "r-ng"` is present:
     - Record the module in `r_ng_modules: HashSet<String>` (alongside `module_lib` and `lib_modules`), enforce `minJaspVersion` identically to legacy R and Python modules, and keep `ModuleInfo.base_uri` pointing to `<pkg>/` (whose leaf folder is already `<PkgName>`!).
   - Otherwise, keep existing legacy `jaspBase` discovery untouched.
2. **Spawning (`provision()`):**
   - If `self.r_ng_modules.contains(&module)`:
     - Spawn `Rscript` with `RNgRunner/runner_ng.R` instead of `RLegacyRunner/runner_jaspbase.R` using the **exact same `SandboxPolicy`** (same R 4.6.2 `r_home`, same `ro_paths` for `lib_resolved` + `binary_pkgs/` + `user_modules_dir`, same `rw_paths` for `orchestrator_dir_root` + `JASP_Sandbox`, `allow_network: false`, private `rtmp/`, `r_libs_user = with_runner_lib(ng_script_abs, base_libs)` pointing to `RNgRunner/library/`!).
     - Pass `JASP_ORCH_URL`, `JASP_RUNNER_LIBDIR`, `JASP_ORCH_PROVISIONED=1`, `JASP_ORCH_SPAWN_ID`, and `JASP_NG_RUNNER_LIB`.

### 10.2 Staging & Offline `.JASPModule` Bundles

- **`orchestrator/crates/xtask/src/r_runner.rs`:** Add `stage-r-ng-runner` (or extend `stage-r-runner`) to install `jaspNg` and `jaspGraphsNg` (plus `nanonext`, `arrow`, `jsonlite`, `qs2`, `tidyselect`) into `RNgRunner/library/` using the bundled R 4.6.2 toolchain.
- **Offline `.JASPModule` bundles (`jasp_module_bundle`):** **Zero changes required!** An R NG module is a standard R binary package installed into `<user_modules_dir>/binary_pkgs/<hash>` and symlinked/junctioned into `module_libs/<name>/<pkg>` with `manifests/<name>_manifest.json` (`minJaspVersion` included). The provisioner simply detects `"runtime": "r-ng"` in the package's `jasp-module.json` (installed from `inst/jasp-module.json`) and launches `RNgRunner/runner_ng.R`.

---

## 11. 4-Layer R Testing Pyramid (`testthat` + `jaspNg`)

1. **Layer 1 — Pure Unit & Contract Tests (`testthat` + `jasp_test_run()`):**
   ```r
   test_that("IndependentSamplesTTest produces valid neo-v2 output with zero leaked D11 tokens", {
     res <- jaspNg::jasp_test_run(
       independent_samples_ttest,
       data    = data.frame(y = c(1, 2, 3, 10, 11, 12), g = c("A", "A", "A", "B", "B", "B")),
       options = list(dependent = "y", groupingVariable = "g", qqPlot = TRUE, saveResiduals = TRUE),
       encoded = TRUE   # builds real av2 manifest with jasp_enc_hex_* tokens!
     )
     jaspNg::expect_valid_document(res$document)
     jaspNg::expect_no_leaked_tokens(res$document)
     jaspNg::expect_table_close(res$table("tables/ttest"), list(list(var = "y", df = 4, p = 0.000376)), rel = 1e-3)
     expect_equal(length(res$output_column("resid_y")), 6L)
   })
   ```
   Also tests CAS hit/miss counts (`res$stats$hits`), Salsa dynamic read-tracking (toggling unrelated options keeps `hits > 0`), and step limits (`max_rows = 3L` → warning `CalloutNode` with `limitInfo$overridable == TRUE`, rerun with `limit_overrides = "ttest_fit"` → completes).
2. **Layer 2 — Worker Protocol & E2E Tests:**
   - Spawns `RNgRunner/runner_ng.R` against a real `jasp-orchestrator` (or `nanonext` mock broker) verifying `Req0`/`Pair1` framing, streaming progress/partial updates, `<50 ms` cooperative `abort` unwind, CAS reuse across revisions, and `output_column`/`output_dataset` Arrow staging + commit.
3. **Layer 3 — Static Module Validation (`jaspNg::jasp_check()`):**
   - Validates `jasp-module.json` (`runtime == "r-ng"`, `name`, `version`, `analyses`), leaf directory name, `Description.qml` `Analysis { func }` set parity, `qml/<Analysis>.qml` existence, and QML `name: "..."` coverage against `jasp_options` fields & aliases. Runnable in CI via `Rscript -e "jaspNg::jasp_check_cli()"`.
4. **Layer 4 — Golden Parity Against Classic `jaspBase` Modules:**
   - Runs identical datasets + options through classic R (`jaspTTests`, `jaspDescriptives`, `jaspAnova`) and R NG equivalents, asserting float-tolerant table parity (`rel = 1e-6`, `abs_tol = 1e-9`) across NAs, factors, filters, ties, and extreme scales.

---

## 12. Phased Implementation Roadmap

| Phase | Deliverables | Exit Criteria |
|---|---|---|
| **Phase 0: Native Core & Data Layer** | `jaspNg` package skeleton, C BLAKE3 + `jasp_sexp_addr` + `jasp_has_externalptr`, `jasp_dataset` / `jasp_dataset_view` (`av2`/`ds2`/Feather, D11 encode/decode) | BLAKE3 fingerprints match Rust `data_runner` & Python `jasp-sdk` bit-for-bit on shared fixtures |
| **Phase 1: Runtime, Steps, Auto-Depends & CAS** | `jasp_options`, `jasp_analysis`, `jasp_step`, `LocalDiskCas` (Arrow LZ4 + `qs2`), `STEP_REF` provenance, Salsa dynamic read-tracker, `check_limit` + `report$optional`, `jasp_report` + strict JSON serializer | Full `testthat` suite verifying CAS hit/miss, Salsa soundness, promise safety, externalptr guard, and `neo-v2` JSON validation |
| **Phase 2: Worker, Streaming, Abort & Dev Attach** | `worker.R` (`nanonext` `Req0`/`Pair1` + `recv_aio` abort plane), `RNgRunner/runner_ng.R`, `attach_dev_session()`, `output_column`/`output_dataset` Arrow staging | Live RStudio/Positron `attach_dev_session()` + `browser()` debugging + `<50 ms` abort E2E test green |
| **Phase 3: `jaspGraphsNg` (Vega-Lite + Level 2)** | `vl_*` lazy DSL, Arrow IPC sidecar externalizer (`>3,000` rows), 9 canonical `jg_*` builders (1:1 with Python `jasp-graphs`), `jg_render_custom_plot()` Level 2 SVG/recipe bridge | All 9 chart families render in `@jasp/results-ui` with APA/Dark switching, `PlotEditorDrawer`, and `_row_id` point-selection filters |
| **Phase 4: Orchestrator & Sandbox Integration** | `provisioner.rs` `"runtime": "r-ng"` scan + sandboxed `RNgRunner/runner_ng.R` spawn, `xtask` `RNgRunner/library` staging, `jasp_check()` | Sandboxed R NG module runs cleanly on Linux (Landlock), macOS (Seatbelt), and Windows (AppContainer) alongside classic `jaspBase` modules |
| **Phase 5: Reference Modules & Migration Playbook** | `jaspDataDemoNg` (0/1/N datasets + outputs) and `jaspTTestsNg` (L4 parity vs classic `jaspTTests`) + module porting guide (`AGENTS.md` / developer docs) | End-to-end Desktop demo + L1–L4 CI green on all 3 OSes |
