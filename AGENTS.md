# `jaspNg` — Agent & Contributor Guidelines

Read [`docs/QUICKSTART.md`](docs/QUICKSTART.md) for a full end-to-end example and [`README.md`](README.md) for package overview and installation.

## 1. Step Caching Boundaries (`jasp_step()` / CAS) — CRITICAL

`jaspNg` uses a content-addressed BLAKE3 step cache (`jasp_local_disk_cas`, default `cache = "auto"`, `15 ms` threshold, `64 MiB` auto cap). Each call is keyed solely by `(module.qualname, version, args, kwargs)` — **never** by call order or UI container hierarchy. Upstream step outputs passed downstream are referenced in O(1) via `STEP_REF:` (`jasp_sexp_addr`).

**Always design caching boundaries around independent units of work:**

1. **Loop *outside* `jasp_step()` for independent items.**
   - Whenever an option contains a list of independent variables, contrasts, plots, or tabs (e.g., Selected Variables, Plot Builder tabs, per-variable diagnostics):
     - Compute shared upstream work (such as a model fit) in one `jasp_step()`.
     - Put the per-item computation in its own `jasp_step()` taking **one item** (`fit, var, ...` or `view, tab`) and loop over the list *outside* the step in the `jasp_analysis()` body.
   - Reordering `[A, B]` → `[B, A]` or deleting `B` then hits 100% cache on untouched items, and adding/editing one item recomputes only that item — eliminating manual `jaspState` sub-caching workarounds.
2. **Mind the Salsa Mode B granularity boundary.**
   - `jasp_step()` supports Mode A (direct BLAKE3 over projected `jasp_dataset_view` + scalars) and Mode B (Salsa read-tracking when `jasp_options` or `jasp_dataset` is passed directly).
   - Salsa records `jasp_options` reads at the **top-level field name** (e.g., `opts$selectedVariables`, `opts$plotTabs`), not individual list slots. Passing the whole `opts` object into a single monolithic `jasp_step()` that loops internally invalidates the entire step whenever any element is added, removed, reordered, or edited.
   - **Pattern for tabbed/list options (e.g. Plot Builder):** Declare `opt_list(item_schema = jasp_options(...))` and loop *outside* a per-tab `jasp_step(view, tab)`. Each `tab` is then its own `jasp_options` object, so Mode B Salsa tracks only the fields read for *that* tab — automatically ignoring unread UI-only fields like auto-numbered `"Plot 1"`/`"Plot 2"` tab titles!
3. **Project columns per step with `data$select(...)`.**
   - Pass `data$select(needed_cols)` (a `jasp_dataset_view`) into each `jasp_step()` so unrelated column edits hit cache in O(1) without reading rows from disk.
4. **Keep cached outputs clean and serializable.**
   - Call `jasp_strip_model_env(fit)` before returning `lm`/`glm`/formula-bearing models so large closure environments aren't serialized into CAS.
   - Objects containing external pointers (`jasp_has_externalptr()`) automatically skip CAS; return plain R data or use `cache = "never"`.
   - Wrap stochastic steps in `jasp_with_seed(seed, expr)` and use `cache = "always"` for seeded MCMC / expensive stochastic intermediates.

## 2. Other Hard Invariants

- **D11 `_end` column tokens:** Column names arrive as `jasp_enc_hex_<hex>_end`. Decode display strings with `data$display_name(col)` / `data$decode_text(text)` / `jasp_decode(text)`. Never put raw D11 tokens into node/footnote/column IDs — wrap dynamic IDs with `jasp_slug_id()` and verify with `expect_no_leaked_tokens(res$document, check_ids = TRUE)` on `encoded = TRUE`.
- **Factor level ordering:** Never sort categorical levels alphabetically. Always extract levels with `jasp_factor_levels(x, observed_only = TRUE)` and pass `levels = ...` to `factor(...)` and `group_order = ...` to `jaspGraphsNg`.
- **Table cell semantics:** Use `NA` (JSON `null`, blank cell) for structurally inapplicable cells; preserve `NaN` → `"NaN"` and `±Inf` → `"Inf"`/`"-Inf"` for undefined/divergent statistics.
- **Vega-Lite v6 plots (`jaspGraphsNg`):** Emit theme-free specs, never emit `jasp_zoom`, set `clip = TRUE` on curves/ribbons/points, **never use `vl_t()` for text** (use `vl_text()` — `vl_t()` is temporal), escape dynamic fields with `vl_escape_field()`, and keep `data.frame`s lazy inside `spec$data$values` for automatic `> 3,000`-row Arrow sidecars.
- **Cancellation & limits:** Use `max_rows`/`max_cols`/`max_cells` on `jasp_step()` (or `jasp_check_limit()`) inside `report$optional(...)`, and call `jasp_check_cancelled()` / `jasp_progress()` in long loops.
- **Package `.onLoad`:** Every R NG module package must call `jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)` in `.onLoad` so step keys carry package/function identity.

## 3. Verify Commands

```r
# Run SDK test suite
testthat::test_local(".")

# Validate a module's manifest, Description.qml, and QML options/enums (must emit 0 warnings)
jaspNg::jasp_check(MODULE, check_qml_options = TRUE)
```
