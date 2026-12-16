# JASP Next-Generation (NG) Runner & SDK Specification

> **Status:** Normative Specification (v1.0 — Language-Agnostic)  
> **Scope:** Cross-language contract for all NG JASP analysis runtimes (Python `jasp-sdk`, R NG `jaspNg`, and future Julia/Rust/etc. runners) interoperating with `jasp-orchestrator`, `jasp-data-runner`, JASP Desktop, and `@jasp/results-ui`.  
> **Reference Implementation:** Python NG SDK (`python/packages/jasp-sdk`, `python/packages/jasp-graphs`), Rust Orchestrator (`orchestrator/crates/{wire,orchestrator,data_runner,sandbox,jasp_module_bundle}`), Results UI (`web/packages/{wire-types,results-core,results-ui}`).

---

## 1. Core Architectural Invariants

Every NG JASP runner and SDK **MUST** uphold six foundational invariants:

1. **Pure Analysis Contract:**
   $$\text{Analysis}: (\text{Data}, \text{Options}) \longrightarrow (\text{ResultDocument}, \text{StagedDataOutputs})$$
   Analyses are pure functions of their input dataset(s) and typed options. They **MUST NOT** mutate workspace datasets mid-run, depend on hidden global mutable state across revisions, or rely on mutable shared working directories.
2. **Pure Separation of Data, Theme, and User Edits:**
   $$\text{RenderedView} = \text{Render}(\text{ResultDocument}, \text{ThemeSpec}, \text{UserEdits})$$
   Runners emit full-precision numeric tables and theme-free declarative plot specifications. Rounding, APA vs. compact styling, dark mode, column reordering, axis edits, and reference lines are owned by `@jasp/results-ui` and applied non-destructively in $<16\text{ ms}$ without re-invoking the runner.
3. **Opaque Orchestrator Routing & Zero-Desktop-Churn Compatibility:**
   `jasp-orchestrator` treats `options` and `results` as opaque JSON. Any NG runner that registers on the v1 NNG wire protocol and emits `ResultDocument` with `"schemaVersion": "neo-v2"` automatically gets full `@jasp/results-ui` rendering, interactive table/plot editors, point selection → filter creation, data outputs, and session persistence with **zero** changes to JASP Desktop C++ or `@jasp/results-ui`.
4. **Canonical D11 Storage Token Space:**
   All internal computation runs in canonical D11 storage token space (`jasp_enc_hex_<hex>`). Human-readable display names are decoded **once** at the output boundary using schema-gated, single-pass replacement across all input datasets' `token_map`s.
5. **Provably Sound Automatic Dependency Tracking & Step Caching:**
   Authors **MUST NOT** maintain brittle manual `dependencies = c(...)` lists. Fine-grained caching is derived automatically from pure step inputs (column-granular `DatasetView` fingerprints, option values/read traces, and $O(1)$ upstream step provenance keys) stored in an adaptive per-analysis disk Content-Addressed Store (CAS).
6. **Fail-Safe Resource Governance & Cooperative Cancellation:**
   Expensive or oversized operations are guarded by opt-in declarative/imperative step limits with one-click user overrides (`limitOverrides`), and long-running loops check cooperative cancellation checkpoints to unwind cleanly to `status: "aborted"`.

```mermaid
flowchart LR
    Desktop["JASP Desktop / Web UI<br/>(QML Forms + @jasp/results-ui)"]
    Orch["jasp-orchestrator<br/>(Router + Provisioner + Sandbox)"]
    DataLane["jasp-data-runner<br/>(Arrow ds2/av2 Views + Atomic Commits)"]
    Runner["NG Analysis Runner<br/>(Python / R NG / Future Runtime)"]
    CAS[("Per-Analysis Disk CAS<br/>&lt;work_id&gt;/.jasp_cas")]
    OutDir[("Immutable Revision Dir<br/>results_&lt;rev&gt;/")]

    Desktop <-->|"NNG Pair1 (work / result)"| Orch
    Orch <-->|"CacheFill / DataOp"| DataLane
    Orch <-->|"NNG Req0 + Pair1"| Runner
    DataLane -.->|"av2/ds2 Arrow blobs (RO)"| Runner
    Runner <-->|"BLAKE3 blobs (RW)"| CAS
    Runner -->|"results.json, .arrow sidecars, _outputs/*"| OutDir
    OutDir -.->|"jasp-asset:// + DataOutput commit"| Desktop
```

---

## 2. Transport & Wire Protocol Contract

All NG runners speak the **exact v1 NNG wire protocol** defined in `orchestrator/crates/wire/`.

### 2.1 Framing

Every message on both control (`Req0`) and data (`Pair1`) sockets uses big-endian length-prefixed framing:

```text
+-------------------+----------------------------+------------------------+
| u32 BE json_len   | UTF-8 JSON envelope bytes  | optional binary tail   |
+-------------------+----------------------------+------------------------+
```

- JSON **MUST** be strictly RFC 8259 compliant (`allow_nan = false`). Raw IEEE `NaN`, `Infinity`, or `-Infinity` tokens are **forbidden** on the wire (see §5.3).
- Socket `recv_max_size` **MUST** be set to unlimited (`0`) so large result documents never fail with NNG `EMSGSIZE`.

### 2.2 Endpoint Discovery & URL Normalization

A runner resolving its control endpoint **MUST** apply this precedence order (matching `jasp-sdk` and `jaspRunner`):

1. Explicit CLI `--url` / function argument `url`.
2. Environment variables `JASP_ORCH_WORKER_URL`, then `JASP_ORCH_URL`.
3. `<orch_root>/worker-url` file written by `jasp-orchestrator` on startup, where `<orch_root>` searches:
   - `JASP_ORCH_DIR_ROOT` (if set), else OS default:
     - **Windows:** `%LOCALAPPDATA%/JASP/orchestrator`
     - **macOS:** `~/Library/Application Support/JASP/orchestrator`
     - **Linux:** `${XDG_DATA_HOME:-~/.local/share}/JASP/orchestrator`
   - Fallback temp root: `<tempdir>/jasp-orchestrator`.
4. Platform fallback: `ipc://jasp-orch-worker` (Windows) or `ipc://<orch_root>/s/worker-ctrl.sock` (Unix, if present).

**URL Normalization Rules:**
- `winpipe://<name>` → `ipc://<name>` for standard NNG v1 clients.
- **Wildcard TCP rewrite:** If `register_ack.channel_url` starts with `tcp://0.0.0.0:<port>` or `tcp://[::]:<port>` while `control_url` is `tcp://<host>:<ctrl_port>`, rewrite the data-channel host to `<host>` (enabling Docker/WSL/remote dev-session attach).

### 2.3 Control Handshake (`Req0`)

The runner dials `control_url` with a `Req0` socket and sends `register`:

```json
{
  "v": 1,
  "id": "ng-reg-<pid>-<ts>",
  "type": "register",
  "runner_id": "r-ng-runner-<pid>",
  "capabilities": [
    {
      "kind": "analysis_ng",
      "name": "jaspDescriptivesNg",
      "version": "0.1.0",
      "base_uri": "file:///abs/path/to/jaspDescriptivesNg/"
    }
  ],
  "priority": 0,
  "slots": 1,
  "dev": false,
  "spawn_id": "<echoed from JASP_ORCH_SPAWN_ID when provisioned>",
  "environment": {
    "runtime": "r-ng",
    "runtime_version": "4.6.2",
    "sdk_version": "0.1.0",
    "interactive": false,
    "ide": "rstudio",
    "view_formats": ["av2"],
    "result_schemas": ["neo-v2"]
  }
}
```

**Normative rules:**
- `capabilities[].kind`: **MUST** be `"analysis_ng"` (the orchestrator's clean language-agnostic NG analysis wire kind; runtime specialization lives in `environment.runtime` and `jasp-module.json`, cleanly separated from legacy `"analysis_r_classic_jaspbase"`).
- `capabilities[].base_uri`: Trailing-slash `file://` URI to the module UI directory containing `Description.qml`, `qml/`, `icons/`. The leaf directory name **MUST** equal `name`. Omit `base_uri` when `--no-ui` / remote host UI is requested.
- `spawn_id`: **MUST** echo `JASP_ORCH_SPAWN_ID` when non-empty so the provisioner correlates boot readiness and targeted pool eviction.
- `dev` / `priority`: Provisioned runners (`JASP_ORCH_PROVISIONED=1`) register `dev: false, priority: 0`; developer-attached runners register `dev: true, priority: 10` (exempt from hang timeouts, override bundled/installed modules in both catalog and routing).

The orchestrator replies with `register_ack`:

```json
{
  "v": 1,
  "type": "register_ack",
  "ok": true,
  "runner_id": "r-17",
  "channel_url": "ipc:///.../s/runner-r-17.sock",
  "activity_min_interval_ms": 5000
}
```

### 2.4 Data Channel Lifecycle (`Pair1` Pull Discipline)

After closing `Req0`, the runner dials `channel_url` with `Pair1` (poly/pair1) and loops:

1. **Pull-ready liveness (`activity`):** Send `{"v": 1, "id": "...", "type": "activity"}` at loop top to signal readiness and reset the orchestrator's hang-detector clock.
2. **Await `work`:** Block (in short poll slices checking signals/pipe-removal/idle timeout) until a `type: "work"` envelope arrives:
   ```json
   {
     "v": 1,
     "id": "w-42",
     "session_id": "s-1",
     "type": "work",
     "work_id": "a1",
     "revision": 3,
     "base_revision": 2,
     "dataset_ids": ["ds-1"],
     "dataset_slots": { "left": "ds-1", "right": "ds-2" },
     "dataset_paths": { "ds-1": "/.../datasets/ds-1/rev_0.json" },
     "view_refs": [
       { "dataset_id": "ds-1", "slot": "left", "view_id": "...", "path": "/.../views/<hash>.json" }
     ],
     "output_dir": "/.../s-1/a1/results_3",
     "kind": "analysis_r_classic_jaspbase",
     "payload": {
       "module": "jaspDataDemoNg",
       "module_version": "0.1.0",
       "analysis": "JoinDatasets",
       "options": { "...": "..." },
       "settings": { "ppi": 96, "numDecimals": 3, "dataOutputPolicy": "module" },
       "limitOverrides": ["scatter_plot"]
     }
   }
   ```
   Any stale `type: "abort"` arriving at loop-top **MUST** be logged and ignored as a no-op (raced abort after previous completion).
3. **Mid-run Streaming (`result` with `status: "running"`):**
   - **Progress-only tick:** `status: "running"`, `progress: { value: 0..100, label: "...", phase: "compute" }`, `payload: { results: null }`. Leaving `results: null` lets Desktop update the progress bar in-place without re-parsing or blanking existing results.
   - **Partial results update:** `status: "running"`, `payload: { results: <ResultDocument JSON> }`, throttled to at most once per `partial_min_interval_s` (default `0.25 s`).
4. **Mid-run Abort Plane (`abort { work_id }`):**
   `abort` is the **only** unsolicited message the orchestrator sends while a runner is busy. The runner **MUST** monitor the `Pair1` socket concurrently or asynchronously while executing work (background watcher thread in Python; pending `nanonext::recv_aio()` in single-threaded R) so cooperative checkpoints detect cancellation within $\le 50\text{ ms}$.
5. **Atomic Persistence & Terminal `result`:**
   - Unless `status == "aborted"`, atomically write `<output_dir>/results.json` via `<output_dir>/results.json.tmp` + atomic rename.
   - Send exactly **one** terminal `result` frame:
     - `status`: `"complete"` | `"validationError"` | `"fatalError"` | `"aborted"`
     - `module_version`: actual executing module version string
     - `payload.results`: `neo-v2` `ResultDocument` JSON (for `"validationError"` and `"fatalError"`, include both a `neo-v2` `CalloutNode` AND top-level compat keys `error: true`, `errorMessage`, `title`).
     - `payload.data_outputs`: present **only** when `status == "complete"` and the analysis declared `output_column` or `output_dataset` outputs.
6. **Graceful Shutdown (`deregister`):** On `SIGINT`/`SIGTERM`/idle timeout, send `{"v": 1, "id": "...", "type": "deregister", "runner_id": "<assigned>"}` and briefly await peer pipe close before exiting.

---

## 3. Module Manifest, Packaging & Provisioning Contract

### 3.1 Module UI Directory & `jasp-module.json`

Every NG module providing JASP GUI forms **MUST** ship a UI directory whose leaf folder name equals the module `name`:

```text
<ModuleName>/
  jasp-module.json          # Normative module metadata & runtime tag
  Description.qml           # Menu placement, icons, Analysis entries, datasetInputs
  qml/
    <AnalysisName>.qml      # One QML form per declared analysis
  icons/
    *.svg                   # Module & group icons
```

Canonical `jasp-module.json` schema:

```json
{
  "manifest_version": 1,
  "name": "jaspDescriptivesNg",
  "title": "Descriptives (R NG)",
  "version": "0.1.0",
  "runtime": "r-ng",
  "package": "jaspDescriptivesNg",
  "protocol_version": 1,
  "ui_api": 1,
  "minJaspVersion": "1.0.0",
  "author": "JASP Team",
  "maintainer": "JASP Team <info@jasp-stats.org>",
  "website": "jasp-stats.org",
  "license": "GPL (>= 2)",
  "description": "...",
  "analyses": ["Descriptives"]
}
```

| Field | Required | Semantics |
|---|---|---|
| `manifest_version` | Yes | Always `1`. |
| `name` | Yes | Canonical JASP module identifier (must match `Description.qml` `name` and UI leaf folder). |
| `version` | Yes | SemVer string advertised in `Capability` and `ResultMsg.module_version`. |
| `runtime` | Yes | Provisioner dispatch key: `"python"`, `"r-ng"`, or future runtime ID. (Legacy `jaspBase` R modules lack `"runtime"` and default to `RLegacyRunner`.) |
| `package` | Yes | Runtime package identifier (Python import package name, R package name, etc.). |
| `protocol_version` | Yes | Wire protocol generation (`1`). |
| `ui_api` | Yes | QML form API version (`1`). |
| `minJaspVersion` | No | Minimum JASP application version required; enforced at install and catalog scan (`app_version >= minJaspVersion`). |
| `analyses` | Yes | Exact list of analysis identifiers; **MUST** equal both `Description.qml` `Analysis { func: "..." }` entries and registered code entrypoints. |

### 3.2 `Description.qml` Multi-Dataset & 0-Input Declarations

- **0-input generator / simulation:** set `requiresData: false` on `Analysis { ... }`. Desktop allows launching the analysis directly from the welcome screen without an open dataset.
- **1-input standard analysis (default):** omit `datasetInputs` and `requiresData`.
- **N-input named-slot analysis:** declare `datasetInputs`:
  ```qml
  Analysis {
      title: qsTr("Join Datasets")
      func:  "JoinDatasets"
      datasetInputs: [
          { name: "left",  label: qsTr("Left dataset"),  allColumns: true },
          { name: "right", label: qsTr("Right dataset"), allColumns: true }
      ]
  }
  ```
  QML variable pickers bind to slots via `datasetSlot: "left"` / `datasetSlot: "right"`, isolating each slot's variable list and per-slot filter toggles.

### 3.3 Provisioning & Sandboxing Environment

When `jasp-orchestrator` spawns a managed NG runner, it injects:
- `JASP_ORCH_URL`: control socket URL (`ipc://...`)
- `JASP_ORCH_PROVISIONED=1`
- `JASP_ORCH_SPAWN_ID`: unique spawn correlation token
- `JASP_ORCH_SANDBOX_DIR` (when configured): user-facing RW `JASP_Sandbox` folder

Untrusted analysis runners **MUST** operate cleanly under the 3-OS sandbox (`orchestrator/crates/sandbox`):
- **Linux:** Landlock (ABI v6+ FS + abstract socket + signal scope) + seccomp-BPF (`AF_UNIX` only, no `ptrace`/`io_uring`).
- **macOS:** Seatbelt `(deny default)` + `(deny network*)` + `(allow signal (target same-sandbox))`.
- **Windows:** AppContainer (`KILL_ON_JOB_CLOSE` Job Object, `CREATE_NO_WINDOW`, `S-1-15-2-1` + `S-1-15-2-2` RX on shared runtime dirs, runner-specific SID on session/temp/module dirs).
- **Zero network access** and **CWD = private per-runner `runner_tmp`** (never assume CWD is the repo root or module dir).

---

## 4. Data Plane Input Contract

### 4.1 Resolving 0 / 1 / N Input Datasets from `work`

The runner **MUST** resolve datasets from the `work` envelope using this exact algorithm:

1. Build `by_id` and `by_slot` from `work.view_refs` (preferred — pre-filtered, pre-cast `av2` manifests):
   - Deduplicate `Dataset` handles by `(dataset_id, path)`.
   - If `ref.slot` is non-empty, record `by_slot[ref.slot] = ds` (critical for **self-joins where two slots bind the same `dataset_id` with different per-slot filters!**).
   - Record first `by_id[ref.dataset_id] = ds`.
2. Fill any remaining entries from `work.dataset_paths` (`ds_id -> path`) not already in `by_id`.
3. If `work.dataset_slots` is non-empty, construct the ordered slot map `{ slot_name -> by_slot[slot_name] ?? by_id[ds_id] }`. Otherwise return `by_id`.
4. **Critical Cache Invariant:** Do **NOT** fold `view_id` into `Dataset.filter_hash`. `view_id` hashes the entire requested column list, so adding/removing an unrelated variable changes `view_id` even when existing columns and the active row filter are unchanged. Row/filter identity is carried exclusively by the `av2` manifest's `row_mask_hash` (and `__base_row`).

### 4.2 Supported On-Disk Dataset Formats

Every NG SDK **MUST** read all three formats transparently without materializing untouched columns:

1. **`av2` Analysis View Manifest (`*.json`, `format_version: "av2"`):**
   - Lightweight JSON (~1 KB) emitted by `jasp-data-runner`.
   - Fields: `format_version`, `view_id`, `dataset_id`, `rows`, `base_rows`, `base_row_rev`, `base_row_column` (`"__base_row"`), `base_row_path`, `token_map`, `row_mask_hash`, `col_hashes` (`field -> blake3`), `columns: [{ field, token, as, path, blob_col }]`.
   - **O(1) Fingerprint Fast Path:** Parse `row_mask_hash` and `col_hashes` directly from JSON with **zero** `.arrow` files opened.
   - **Column Resolution Priority:** exact `field` name (`<token>_<level>`) > bare `token` > `display_name` (via `token_map`).
   - **Clumped-Blob Read Optimization:** Group selected columns by distinct physical `path` so each clumped `.arrow` file is opened once.
2. **`ds2` Split-Column Base Dataset Manifest (`*.json`, `format_version: "ds2"`):**
   - Fields: `format_version`, `dataset_uid`, `rows`, `row_rev`, `columns: [{ name, display_name, blob, blob_col, col_rev, arrow_type, level, labels?, empty_values? }]`.
   - **O(1) Fingerprint Fast Path:**
     - `row_structure_hash = BLAKE3("jasp-baserow-v1\0" || ds_uid || "\0" || row_rev)`
     - `col_hash[phys] = BLAKE3("jasp-basecol-v1\0" || ds_uid || "\0" || row_rev || "\0" || phys || "\0" || arrow_type || "\0" || level || "\0" || col_rev)`
3. **Monolithic Arrow IPC / Feather File (`*.arrow`, `*.feather`, `*.ipc`):**
   - Used for pass-through base caches and unit tests.
   - Read schema footer **without** loading record batches. Use fast metadata path when `jasp:dataset_uid` + `jasp:row_rev` + per-field `jasp:col_rev` exist; otherwise hash Arrow buffers with BLAKE3 (unit test fallback).

### 4.3 `Dataset` & Enforced Column-Projected `DatasetView`

Every NG SDK **MUST** expose two lazy data handle types:

- **`Dataset`**: represents the full input slot (`dataset_id`, `columns`, `display_columns`, `num_rows`, `num_cols`, `base_rows`, `base_row_rev`, `base_row_path`, `fingerprint`, `select(cols) -> DatasetView`, `display_name(col)`, `decode_text(text)`).
- **`DatasetView`** (created via `dataset.select(cols)`):
  - **Enforced Projection:** Attempting `view.select(other_cols)` with any column outside `view.columns` **MUST** fail with a permission/projection error.
  - **Canonical O(1) Column-Granular Fingerprint:**
    ```text
    BLAKE3(
      "jasp-data-v1\0" || dataset_id || "\0" ||
      row_structure_hash || "\0" || filter_hash || "\0" ||
      for col in sort_unique(selected_cols):
          col || "=" || col_hashes[col] || "\0"
    )
    ```
    Sorting and deduplicating `selected_cols` guarantees column selection order never causes spurious cache misses.
  - **Row ID Preservation (`include_row_id = true`):** Exposes a companion `__row_id` (`Int32`) column containing each row's **0-based index in the base dataset** (from `base_row_path` / `__base_row` when filtered, or `0..num_rows-1` when unfiltered). Surviving listwise NA deletion, `__row_id` powers both sparse `output_column(row_ids=...)` scatter and interactive plot point selection (`_row_id`).

### 4.4 D11 Token Space & Boundary Decoding

- Compute runs in canonical `jasp_enc_hex_<hex>` token space so column identifiers are always valid, collision-free ASCII identifiers across formulas, expressions, Vega-Lite field names, and semantic node IDs.
- At the **output boundary** (`ResultDocument`, streamed partials, progress labels, error messages, and `output_column`/`output_dataset` titles/descriptions), the runtime decodes known tokens using the merged `token_map` of all input datasets:
  - **Schema-gated:** Only tokens present in `token_map` are matched.
  - **Longest-first, single-pass, boundary-guarded:** `<token>_(scale|nominal|ordinal)` matches before `<token>`; left boundary `(?<![A-Za-z0-9_])`, right boundary `(?![0-9a-f])` on bare tokens. Single-pass guarantees literal user columns named `jasp_enc_hex_...` are never double-decoded.
  - **Structural Skip Keys (MUST NEVER be decoded):**
    `id`, `key`, `col`, `field`, `dataRef`, `rowsRef`, `asset`, `recipeKey`, `schemaVersion`, `type`, `kind`, `status`, `stepId`, `metric`, `url`, `outputKey`, `targetDatasetId`, `output_key`, `dataset_id`, `token`, plus all JSON object keys.
- Expose a helper `decode(text)` for authors building Level 2 custom plots (e.g., Matplotlib / `ggplot2` axis titles rendered to SVG before the JSON boundary).

---

## 5. Analysis Entrypoints, Options & JSON Hygiene

### 5.1 Three Canonical Analysis Signatures

An analysis entrypoint registered with the SDK declares (or infers from its parameter list) one of three `input_mode`s:

| `input_mode` | Signature | `Description.qml` | When Used |
|---|---|---|---|
| `"none"` | `(opts) -> Report` | `requiresData: false` | Data simulators, power calculators, distributions |
| `"single"` | `(data: Dataset, opts) -> Report` | *(default)* | Standard single-dataset statistical analyses |
| `"multi"` | `(datasets: Map<slot, Dataset>, opts) -> Report` | `datasetInputs: [...]` | Joins, merges, train/test splits, meta-datasets |

If a `"single"` analysis runs before any dataset is loaded (e.g. initial empty form preview), the worker supplies an empty 0-row, 0-column `Dataset` fallback so the analysis can cleanly return an empty skeleton or guidance note.

### 5.2 Typed Options Contract

Every NG SDK **MUST** provide a declarative typed options mechanism with:
1. **Bidirectional `camelCase` ↔ `snake_case` aliasing:** QML controls emit `camelCase` JSON keys (e.g., `effectSize`, `confidenceIntervalLevel`); authors may name fields in either idiomatic `snake_case` or `camelCase` and both validate identically.
2. **Permissive unknown keys (`extra = "ignore"`):** Unknown keys from newer/older `.jasp` files or QML UI helpers **MUST NOT** crash validation.
3. **Structured Validation Errors:** Invalid option types, missing required options, or out-of-range values map to terminal `status: "validationError"` with a warning `CalloutNode` (not a crash/`fatalError`), with D11 tokens decoded in the error message.
4. **Introspectable Field/Alias List:** Options schemas expose all accepted field names & aliases so static validators (`jasp-check`) can detect QML ↔ code drift.

### 5.3 Strict IEEE 754 JSON Hygiene

All outgoing JSON (`ResultDocument`, tables, Vega-Lite specs, errors) **MUST** normalize non-finite floats before serialization:
- `NaN` → `"NaN"`
- `+Inf` → `"Inf"`
- `-Inf` → `"-Inf"`
- Missing / `NA` / `None` → JSON `null`

`@jasp/results-ui` recognizes `"NaN"`, `"Inf"`, and `"-Inf"` sentinel strings in numeric table cells and renders them according to the active theme.

---

## 6. Auto-Dependency Tracking & Adaptive Step Caching (CAS)

### 6.1 Implicit-DAG Execution Model

Analyses decompose expensive computation into pure **step** functions (`@jasp.step` in Python, `jasp_step()` in R). Every step invocation executes inside the active `RunContext`:

1. **Check cooperative cancellation** (`check_cancelled()`).
2. **Enforce declarative step limits** (`max_rows`, `max_cols`, `max_cells` — see §7) in $O(1)$ **before** cache lookup or data materialization.
3. **Bypass when uncached:** If running outside a `RunContext`, without a `StepCache`, or with `cache = "never"`, execute inline and return.
4. **Compute deterministic BLAKE3 step key:**
   ```text
   BLAKE3(
     "jasp-step-v1\0" || runtime_abi_tag || "\0" ||
     module_name || "." || step_qualname || "\0" ||
     "v" || step_version || "\0" ||
     [optional code_digest || "\0"] ||
     "ARGS[" || hash(arg_1) || ... || "]KWARGS{" ||
     for k in sort(kwargs.keys): k || "=" || hash(kwargs[k]) || "}"
   )
   ```
   where `runtime_abi_tag` isolates binary serialization compatibility across runtime versions (e.g., `"py3.15"`, `"r4.6"`).

5. **Argument Hashing Rules (`hash(obj)`):**
   - **Upstream Step Output ($O(1)$ DAG edge!):** If `obj` is registered in `ctx.value_keys` (by object identity / non-moving pointer address while retained in `ctx`), hash `"STEP_REF:" || upstream_key || "\0"`. **Zero re-hashing of huge fitted models, MCMC draw arrays, or tables!** Unpacked tuple/list elements returned by an upstream step are also tagged (`<upstream_key>[i]` or `<upstream_key>$<name>`).
   - **`Dataset` / `DatasetView` ($O(1)$ column-granular!):** Hash `"DATA:" || obj.fingerprint || "\0"`.
   - **Typed Options Object:** Hash canonical type name + serialized field values (or tracked read subset — see §6.2).
   - **Primitives (`null`, `bool`, `int`, `float`, `string`, `bytes`):** Tag by exact type + canonical binary representation (preserving `int` vs `float`, `NaN` vs `Inf`).
   - **Sequences & Maps:** Length-prefixed recursive hashing (map keys sorted lexicographically).
   - **Arrays / DataFrames:** Type/shape + raw contiguous bytes / uncompressed Arrow IPC.
   - **Opaque Fallback:** Deterministic runtime serialization bytes.

6. **CAS Probe & Adaptive Write:**
   - **Hit:** Deserialize blob, increment `stats.hits`, record key in `ctx.used_keys`, register return value (and unpacked container elements) in `ctx.value_keys`, check cancellation, return.
   - **Miss:** Measure wall-clock `elapsed_ms`, execute step inside scoped `active_step_id`/`active_step_title`, check cancellation.
   - **Adaptive Persistence Policy:**
     - `cache = "auto"` (default): persist iff `elapsed_ms >= cas_threshold_ms` (default `15 ms`) **AND** `len(blob) <= max_cache_bytes` (default `64 MiB`).
     - `cache = "always"`: always persist regardless of elapsed time; default `max_cache_bytes = unlimited` (unless explicitly overridden). Ideal for seeded stochastic draws / expensive MCMC chains.
     - `cache = "never"`: never write to CAS (ideal for non-serializable handles or trivial formatting).
   - **Provenance Propagation Regardless of Persistence:** Even if a fast step skips disk persistence (`elapsed_ms < 15 ms`), its output **MUST** still be registered in `ctx.value_keys` with its deterministic `key` so downstream slow steps still receive $O(1)$ `STEP_REF` keys!

### 6.2 Optional Dynamic Read-Tracking (Salsa-Style Auto-Depends)

In addition to explicit pure-argument / `data.select(...)` projection (which provides $O(1)$ direct key lookup), an NG SDK **MAY** optionally support **dynamic read-tracking** for authors who pass the full `opts` object or unprojected `Dataset` into a step:

- Wrap `opts` in a read-tracking proxy during step execution that records the exact set of accessed option fields $R_{\text{opts}}$ (and nested steps propagate their read sets upward to parent steps).
- Store a tiny dependency-index record keyed by the step's base key (module, step name, version, non-option args) listing `[(R_opts, hash(opts[R_opts]) -> blob_key), ...]`.
- On rerun, evaluate each recorded `R_opts` against the new `opts`; if all previously read fields match, return the cached blob immediately!
- **Soundness Requirement:** Calling whole-object inspection (`names(opts)`, `as.list(opts)`, `model_dump()`) **MUST** taint the tracker as `read_all = true`, safely falling back to hashing all option fields. Because deterministic execution reading only $R_{\text{opts}}$ follows identical control flow whenever $R_{\text{opts}}$ values are unchanged, this rule is provably sound.

### 6.3 Local Disk CAS Storage Contract

- **Location:**
  - Managed runs: `<output_dir>/../.jasp_cas` (i.e. `<session>/<work_id>/.jasp_cas`), shared across all revisions of the analysis and reclaimed automatically by the orchestrator janitor on `WorkClose`.
  - Dev-attach runs: fresh temporary directory per attach session (deleted on detach), ensuring CAS serialization is exercised realistically without serving stale blobs across code edits.
- **On-disk Layout:** Flat files `<cas_root>/<blake3_hex>` (Windows `MAX_PATH`-safe).
- **Atomicity & Eviction:** Write to `<cas_root>/.tmp-<nonce>`, then atomic rename; update `mtime` on read (`utime`) for mtime-based LRU eviction bounded by `DEFAULT_MAX_CAS_BYTES = 256 MiB`.
- **Blob Header:** 5-byte magic `"JCAS1"` + 1-byte codec tag + payload. Codecs are runtime-specific (isolated by `runtime_abi_tag` in the key).

---

## 7. Declarative & Imperative Step Limits Contract

To protect JASP Desktop and users from combinatorial explosions (e.g. $O(n^2)$ plots, $2^p$ model comparisons, 1M-point interactive SVGs), every NG SDK **MUST** implement the unified limit protocol:

1. **Declarative Shape Limits on Steps:**
   - Parameters: `max_rows`, `max_cols`, `max_cells`, `limit_id` (defaults to step function name), `title` (human-friendly label), `overridable` (default `true`).
   - Inspected in $O(1)$ from step arguments (`DatasetView`, `Dataset`, DataFrame, Arrow Table) or active `RunContext.dataset` **before** reading data from disk.
2. **Imperative Domain Limits:**
   - `check_limit(metric, actual, limit, step_id?, title?, overridable?, message?)` for arbitrary algorithmic complexity metrics (e.g., `"models"`, `"comparisons"`, `"pairs"`, `"levels"`).
   - Inherits `active_step_id` / `active_step_title` from the enclosing step when omitted.
3. **Override Resolution:**
   - Collect override IDs from `work.payload.limitOverrides`, `options.overrideLimits`, and `options.limitOverrides`.
   - If `overridable == true` and (`step_id in overrides` or `"*" in overrides`), the check returns immediately without raising.
4. **Exception & Inline Warning Card Handling:**
   - On violation, raise structured `StepLimitExceeded { step_id, title, metric, actual, limit, overridable, message }`.
   - **`report.optional(node_id, title?)`:** Catches `StepLimitExceeded` inside an optional section (e.g. Q-Q plots, scatter matrix, normality checks) and emits:
     ```json
     {
       "type": "callout",
       "id": "<node_id>",
       "title": "<title>",
       "status": "complete",
       "level": "warning",
       "content": "<message>",
       "limitInfo": {
         "stepId": "<step_id>",
         "metric": "<metric>",
         "actual": 125000,
         "limit": 50000,
         "overridable": true
       }
     }
     ```
     while allowing all remaining tables/plots in the analysis to finish normally. `@jasp/results-ui` renders an inline **"Run anyway"** button that calls `bridge.overrideStepLimit(stepId)`, re-submitting the work with `stepId` added to `limitOverrides`.
   - **Top-level catch:** An uncaught `StepLimitExceeded` from a required core step produces a clean single-callout `ResultDocument` (`id: "limit/<step_id>"`) instead of a fatal crash.

---

## 8. Progressive Streaming, Progress & Cooperative Cancellation

1. **Skeleton Placeholders & Upserts:**
   - `report.pending(id, title, node_type)` inserts a `status: "pending"` node (`"table" | "plot" | "section" | "text"`).
   - Subsequent `report.table(id, ...)`, `report.plot(id, ...)`, etc. with the **same `id`** replace the node in-place at its original document order and trigger a throttled partial emission (`partial_min_interval_s = 0.25 s`).
2. **Progress Reporting:**
   - `progress(message, total?, min_interval_s = 0.2)` provides `advance(delta, message?)` / `set(current, message?)` and context-scoped start/complete hooks.
   - Every progress update **MUST** call `check_cancelled()` first and emit a progress-only wire frame (`payload.results = null`, `progress = { value: 0..100, label, phase: "compute" }`).
3. **Cooperative Cancellation:**
   - `check_cancelled()` checks the active cancellation flag and raises a dedicated non-error / typed cancellation signal (`CancelledError` in Python; `c("jasp_cancelled", "condition")` in R) so user `tryCatch(..., error = ...)` blocks do not accidentally swallow aborts.
   - Invoked automatically at step entry, step exit, and every progress tick; authors can also call `check_cancelled()` inside tight numerical loops.

---

## 9. Declarative Results Schema (`neo-v2`) & Two-Level Visualization

The wire contract mirrors `web/packages/wire-types/src/neo-v2.ts` 1:1.

### 9.1 `ResultDocument` & Semantic Node Catalog

```json
{
  "schemaVersion": "neo-v2",
  "status": "complete",
  "nodes": [ /* ResultNode[] */ ],
  "diagnostics": [ /* Optional Diagnostic[] */ ],
  "committedOutputs": null
}
```

**Global Structural Invariants (enforced by tests & `@jasp/results-ui`):**
- Every `ResultNode` **MUST** have a non-empty, **unique**, deterministic semantic `id` (e.g. `"tables/ttest"`, `"plots/qq/y_null"`). Never use random UUIDs or counter indices that shift when optional checkboxes toggle — `UserEdits` are keyed by `node.id`!
- When `ResultDocument.status == "complete"`, every node **MUST** have `status` in `{"complete", "error"}` (no lingering `"pending"`/`"running"` nodes).

**Node Types:**

| `type` (+ `kind`) | Key Fields | Purpose |
|---|---|---|
| `section` | `id`, `title`, `collapsedByDefault?`, `children: ResultNode[]` | Logical collapsible grouping |
| `table` | `id`, `title`, `columns: TableColumn[]`, `rows?: Record<string, CellValue>[]`, `rowsRef?`, `footnotes?: Footnote[]` | Full-precision APA/compact tables (`ColumnType`: `string \| int \| number \| pvalue \| percent \| boolean`; optional `overtitle`, `combineAbove`, `symbol`; targeted footnotes `{ id, text, target: "table" \| { row?, col? } }`) |
| `plot` (`kind: "vega_lite"`) | `id`, `title`, `caption?`, `defaultWidth`, `defaultHeight`, `spec`, `dataRef?`, `rowCount?`, `selectable?` | Level 1 declarative Vega-Lite v6 interactive plot |
| `plot` (`kind: "custom"`) | `id`, `title`, `caption?`, `defaultWidth`, `defaultHeight`, `asset`, `recipeKey?`, `editable` | Level 2 pre-rendered SVG/PNG + optional CAS `recipeKey` |
| `text` | `id`, `title?`, `format: "markdown" \| "plain"`, `content` | Explanatory notes, equations, APA narrative |
| `callout` | `id`, `title?`, `level: "info" \| "warning" \| "error"`, `content`, `limitInfo?` | Warnings, assumption alerts, step-limit override cards |
| `code` | `id`, `title?`, `language: "python" \| "r"`, `content` | Reproducible syntax / code blocks |
| `artifact` | `id`, `title?`, `label`, `asset`, `mimeType`, `bytes` | Downloadable model/data artifacts |
| `dataset_output` | `id`, `title`, `outputKey`, `description?`, `rows`, `cols`, `columnNames?`, `preview?` | Live/pending generated dataset card |
| `column_output` | `id`, `title`, `outputKey`, `columnName`, `targetDatasetId?`, `measureType`, `description?`, `nonNullCount?`, `totalRows?` | Live/pending attached column card |

### 9.2 Level 1 Visualization: Vega-Lite, Arrow Sidecars & `jasp_graphs`

Every NG SDK **MUST** treat declarative Vega-Lite v6 as its primary plotting tier:

1. **Theme-Free Specs:** Emitted Vega-Lite specs **MUST NOT** hardcode global theme fonts, canvas backgrounds, or rigid theme palettes in `config`, allowing `@jasp/results-core`'s `compileVegaSpec()` to merge APA/Dark themes and `PlotEditorDrawer` patches cleanly.
2. **Automatic Arrow IPC Sidecar Externalization:**
   - Threshold: `ARROW_SIDECAR_MIN_ROWS = 3000` (overridable via `JASP_PLOT_ARROW_MIN_ROWS`).
   - Whenever a plot layer's data table exceeds the threshold and `output_dir` is available, the SDK **MUST** write it as an **uncompressed** Arrow IPC file to `<output_dir>/plotdata_<safe_prefix>_<blake3_12>.arrow` (atomic write, content-addressed deduplication), replace inline `data.values` with `{"url": "<filename>", "format": {"type": "arrow"}}`, and populate `node.rowCount`.
   - `@jasp/results-ui` decodes Arrow sidecars directly via `@uwdata/flechette` (`useBigInt: false`) and auto-switches dense scatter plots (`>15,000` points) to high-density Canvas rendering.
3. **Interactive Point Selection & Filter Creation Convention:**
   - Plots representing individual observations include a 0-based `_row_id` integer column and attach Vega-Lite point selection parameter:
     ```json
     "params": [{ "name": "jasp_select", "select": { "type": "point", "fields": ["_row_id"], "toggle": true } }]
     ```
   - The SDK detects `_row_id` presence and sets `node.selectable = true`. `@jasp/results-ui` automatically wires click, Shift-click, box-drag select, Data Grid highlighting, and one-click **Exclude Filter / Subset Filter** creation.
4. **Primary-Panel Layout Conventions (for `PlotEditorDrawer`):**
   - Recognized layouts for full axis-range/ticks/elide/truncate & reference-line editing: unit views, `layer`, `vconcat([header/top_marginal, body])`, `hconcat([body, right_marginal])`, and nested `vconcat([top_marginal, hconcat([body, right_marginal])])` (where marginals suppress their shared axis with `axis: null`).
   - Unstacked multi-group density areas **MUST** set `stack: null` (never default stacked) and avoid `order` on `mark: area` (use an explicit layered `mark: line` with `order` for horizontal marginals).
5. **Standard `jasp_graphs` Visual Grammar Catalog:**
   Each language ecosystem provides a sibling `jasp_graphs` package implementing the canonical theme-free JASP chart primitives:
   - **Frequentist / Descriptive:** `raincloud`, `qq_plot`, `bar_plot`, `descriptives_interval`, `scatter` (with optional marginal densities/boxplots & smooth/linear fit).
   - **Bayesian:** `prior_and_posterior`, `bf_robustness`, `bf_sequential`, `bf_pizza`, plus shared evidence helpers (`bf_symbol`, `bf_display_value`, `bf_posterior_probs`, `jeffreys_evidence_label`, `jeffreys_thresholds`).
   - Module authors are **never locked into** `jasp_graphs`: any valid Vega-Lite spec or builder output passed to `report.plot(...)` gets the exact same live theming, Arrow externalization, and `PlotEditorDrawer`.

### 9.3 Level 2 Escape Hatch: Custom / Recipe Plots

For specialized graphics not expressible in Vega-Lite (e.g., network graphs, SEM path diagrams, contour/ternary plots, bespoke `ggplot2`/Matplotlib visualizations):
- Render vector SVG (preferred) or high-DPI PNG into `<output_dir>/plots/<id>.svg` (relative path stored in `CustomPlotNode.asset`).
- Optionally store the compact, theme-independent plot **data recipe** in CAS under `recipe_key` (`BLAKE3` digest) and set `editable = true` so theme/edit re-renders invoke only the fast plotting function without refitting the statistical model.

---

## 10. Declarative Analysis Data Outputs Contract

Analyses return derived columns or whole datasets declaratively — **never** mutating the workspace mid-run.

### 10.1 Staging Arrow Files & Metadata

All staged outputs are written atomically to `<output_dir>/_outputs/`:
- Columns: `_outputs/col_<safe_key>.arrow`
- Datasets: `_outputs/ds_<safe_key>.arrow`

**Arrow Type Normalization (Mandatory for Rust `data_runner` ingestion):**
- Dictionary/factor columns → extract ordered `jasp:levels` JSON array and cast/store cleanly as `utf8` (or dictionary of `utf8` matching `data_runner` expectations — `utf8` + `jasp:levels` is canonical).
- `string_view` / `large_string` → `utf8`; `float16` → `float64`; `uint64` → `int64`; all-null → `float64` nulls.

**Per-Field Arrow Metadata Keys:**
- `jasp:type`: `"scale" | "ordinal" | "nominal"` (required)
- `jasp:levels`: JSON array of level strings (optional)
- `jasp:labels`: JSON object mapping raw value string → display label (optional)
- `jasp:description`: UTF-8 column description (optional)
- `jasp:empty_values`: JSON array of user-defined missing value strings (optional)

### 10.2 Alignment & Content Hashes

- **Column Output (`AnalysisColumnOutputSpec`):**
  - Sparse filtered/listwise-deleted output: include `__row_id` (`Int32`, 0-based base dataset index) alongside `value` column and set `row_id_column = "__row_id"`.
  - View-aligned filtered output (without explicit `row_ids`): set `base_row_path` from the target `Dataset`'s `base_row_path`.
  - Always attach `expected_row_rev = target.base_row_rev` as optimistic concurrency guard against concurrent row insertions/deletions.
  - Content hash: `BLAKE3("jasp-col-out-v1\0" || target_dataset_id || "\0" || display_name || "\0" || (row_id_col ?? "") || "\0" || (base_row_path ?? "") || "\0" || on_collision || "\0" || raw_arrow_bytes)`.
- **Dataset Output (`AnalysisDatasetOutputSpec`):**
  - Content hash: `BLAKE3("jasp-ds-out-v1\0" || title || "\0" || (description ?? "") || "\0" || raw_arrow_bytes)`.
- Both support `commit: "auto" | "manual"` (subject to `Settings.dataOutputPolicy`), `show_card: true` (emitting `ColumnOutputNode` / `DatasetOutputNode` with mini preview), and zero-I/O skip on rerun when `content_hash` is unchanged.

---

## 11. Developer Live-Attach & 4-Layer Testing Contract

### 11.1 Live Developer Attach

Every NG SDK **MUST** provide a one-command / one-call interactive developer attach (`jasp.attach_dev_session()` / `jasp-dev` in Python; `jaspNg::attach_dev_session()` in R):
- Auto-discovers local orchestrator `worker-url` (or accepts explicit `ipc://` / `tcp://` URL).
- Registers with `dev = true`, `priority = 10` (immediately taking over routing from bundled/installed workers).
- Executes analyses on the **main thread** so native IDE breakpoints (VS Code, Positron, PyCharm, RStudio `browser()`, `pdb`) work natively.
- Uses a fresh per-attach temp CAS directory (deleted on detach) + optional `--no-cache` / `--no-ui`.
- Cleanly sends `deregister` on `Ctrl+C` / IDE Stop so JASP immediately reverts to bundled workers.

### 11.2 The 4-Layer Testing Pyramid

Every NG SDK **MUST** ship ergonomic test helpers supporting all four verification layers:

| Layer | Purpose | Required SDK Assertions / Helpers |
|---|---|---|
| **L1: In-Process Unit & Contract Tests** | Fast (<50 ms) pure-function tests of math, tables, plots, step CAS hits, limits, and D11 token hygiene without starting an orchestrator | `test_run(fn, data, opts, encoded=TRUE/FALSE)` supporting 0/1/N inputs; `assert_valid_document()` (strict RFC 8259 JSON, unique IDs, complete statuses, table column/row invariants, valid Vega-Lite root keys); `assert_no_leaked_tokens()`; `assert_table_close(rel, abs_tol)`; `assert_snapshot_close()` |
| **L2: Worker Protocol & E2E Tests** | Real NNG `Req0`/`Pair1` framing, streaming partials, `<50 ms` `abort` unwind, CAS persistence across revisions, and `data_outputs` staging/commit | Headless worker loop callable against a mock or real `jasp-orchestrator` |
| **L3: Static Module Validation (`jasp-check`)** | CI gate catching broken manifests, missing QML forms, or QML ↔ options schema drift before packaging | Validates `jasp-module.json`, leaf folder name, `Description.qml` `Analysis { func }` parity, `qml/<Analysis>.qml` existence, and QML control `name:` coverage against options fields/aliases |
| **L4: Statistical Golden Parity** | Cross-validating ported NG analyses against classic `jaspBase` R outputs across edge cases (NAs, factors, weights, filters, ties, extreme scales) | Float-tolerant golden table & diagnostic assertions |
