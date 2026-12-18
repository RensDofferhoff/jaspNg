# Ergonomic 4-layer testing utilities (`jasp_test_run`, `jasp_make_encoded_dataset`,
# `expect_valid_document`, `expect_no_leaked_tokens`, `expect_table_close`,
# `expect_snapshot_close`, and `jasp_check()` static module validator).

.VEGA_LITE_SPEC_KEYS <- c("mark", "layer", "vconcat", "hconcat", "concat", "facet", "repeat")
.QML_UI_ONLY_NAMES <- c("allVariablesList")

.iter_result_nodes <- function(nodes) {
  out <- list()
  for (n in unclass(nodes)) {
    out[[length(out) + 1L]] <- n
    if (identical(n$type, "section") && is.list(n$children)) {
      out <- c(out, .iter_result_nodes(n$children))
    }
  }
  out
}

.d11_encode_name <- function(display_name) {
  raw_b <- charToRaw(enc2utf8(display_name))
  paste0(.TOKEN_PREFIX, paste(sprintf("%02x", as.integer(raw_b)), collapse = ""), .TOKEN_SUFFIX)
}

#' Build a realistic `av2` clumped-blob manifest with D11 `jasp_enc_hex_*` tokens for tests.
#' Returns `list(dataset = jasp_dataset, display_to_token = named_chr)`.
#' @export
jasp_make_encoded_dataset <- function(df, dest_dir, dataset_id = "test-ds") {
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  cols_dir <- file.path(dest_dir, "cols")
  rows_dir <- file.path(dest_dir, "rows")
  dir.create(cols_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(rows_dir, recursive = TRUE, showWarnings = FALSE)
  blob_path <- normalizePath(file.path(cols_dir, "g_0.arrow"), winslash = "/", mustWork = FALSE)
  row_path  <- normalizePath(file.path(rows_dir, "r_0.arrow"), winslash = "/", mustWork = FALSE)

  blob_cols <- list()
  columns_meta <- list()
  token_map <- list()
  display_to_token <- character(0)

  col_names <- names(df)
  for (i in seq_along(col_names)) {
    nm <- col_names[i]
    tok <- .d11_encode_name(nm)
    token_map[[tok]] <- nm
    display_to_token[[nm]] <- tok
    vec <- df[[nm]]
    if (is.character(vec) || is.factor(vec)) {
      vec <- if (is.factor(vec)) vec else factor(vec)
      level <- if (is.ordered(vec)) "ordinal" else "nominal"
    } else {
      level <- "scale"
    }
    bcol <- paste0("c", i - 1L)
    blob_cols[[bcol]] <- vec
    columns_meta[[i]] <- list(
      field    = paste0(tok, "_", level),
      token    = tok,
      as       = level,
      path     = blob_path,
      blob_col = bcol
    )
  }

  blob_df <- as.data.frame(blob_cols, stringsAsFactors = FALSE, check.names = FALSE)
  arrow::write_feather(blob_df, blob_path, compression = "lz4")
  row_df <- data.frame("__base_row" = seq.int(0L, length.out = nrow(df)), check.names = FALSE)
  arrow::write_feather(row_df, row_path, compression = "lz4")

  manifest_path <- file.path(dest_dir, paste0(dataset_id, "_av2.json"))
  manifest <- list(
    format_version  = "av2",
    view_id         = paste0("v-", dataset_id),
    base_revision   = 0L,
    dataset_id      = dataset_id,
    rows            = nrow(df),
    base_rows       = nrow(df),
    base_row_rev    = 0L,
    base_row_column = "__base_row",
    base_row_path   = row_path,
    token_map       = token_map,
    columns         = I(columns_meta)
  )
  writeLines(jasp_to_json(manifest), manifest_path, useBytes = TRUE)
  list(dataset = jasp_dataset(manifest_path, dataset_id = dataset_id),
       display_to_token = display_to_token)
}

.encode_opt_refs <- function(obj, d2t) {
  if (is.character(obj)) {
    return(vapply(obj, function(s) if (s %in% names(d2t)) d2t[[s]] else s, character(1L), USE.NAMES = FALSE))
  }
  if (is.list(obj)) {
    out <- lapply(obj, .encode_opt_refs, d2t = d2t)
    names(out) <- names(obj)
    return(out)
  }
  obj
}

#' Assert strict `neo-v2` schema compliance, RFC 8259 JSON cleanliness, unique node IDs,
#' and table/plot/output-card invariants.
#' @export
expect_valid_document <- function(doc) {
  if (!identical(doc$schemaVersion, "neo-v2")) {
    stop(sprintf("Unexpected schemaVersion: '%s'", as.character(doc$schemaVersion %||% "")), call. = FALSE)
  }
  raw_json <- jasp_to_json(doc)
  # Ensure strict RFC 8259 JSON (no bare NaN / Infinity tokens)
  if (grepl("[:,\\[\\s](?:NaN|-?Infinity)[,\\]\\}\\s]", raw_json, perl = TRUE)) {
    stop("ResultDocument JSON contains raw non-RFC8259 NaN/Infinity token", call. = FALSE)
  }
  parsed <- jsonlite::fromJSON(raw_json, simplifyVector = FALSE)
  all_nodes <- .iter_result_nodes(parsed$nodes)
  seen_ids <- character(0)
  for (n in all_nodes) {
    if (!is.character(n$id) || !nzchar(n$id)) stop("Every ResultNode must have a non-empty `id`", call. = FALSE)
    if (n$id %in% seen_ids) stop(sprintf("Duplicate ResultNode id: '%s'", n$id), call. = FALSE)
    seen_ids <- c(seen_ids, n$id)
    if (identical(parsed$status, "complete") && !(n$status %in% c("complete", "error"))) {
      stop(sprintf("Complete ResultDocument has unfinished node '%s' (status='%s')", n$id, n$status), call. = FALSE)
    }
    if (identical(n$type, "table") && identical(n$status, "complete")) {
      col_keys <- vapply(n$columns, function(c) c$key, character(1L))
      if (anyDuplicated(col_keys)) {
        stop(sprintf("Table '%s' has duplicate column keys", n$id), call. = FALSE)
      }
      if (!is.null(n$rows)) {
        for (ri in seq_along(n$rows)) {
          extra <- setdiff(names(n$rows[[ri]]), col_keys)
          if (length(extra) > 0L) {
            stop(sprintf("Table '%s' row %d has undeclared keys: %s", n$id, ri, paste(extra, collapse = ", ")),
                 call. = FALSE)
          }
        }
      }
    }
    if (identical(n$type, "plot") && identical(n$kind, "vega_lite") && identical(n$status, "complete")) {
      if (!is.list(n$spec) || length(n$spec) == 0L || !any(.VEGA_LITE_SPEC_KEYS %in% names(n$spec))) {
        stop(sprintf("VegaLitePlotNode '%s' missing top-level Vega-Lite view key", n$id), call. = FALSE)
      }
    }
  }
  invisible(parsed)
}

#' Assert that zero raw `jasp_enc_hex_*` D11 tokens leaked into user-visible result fields
#' (and `node$id` when `check_ids = TRUE`, since `ApaTable` uses `node$id` for CSV export filenames).
#' @export
expect_no_leaked_tokens <- function(doc, check_ids = TRUE) {
  parsed <- jsonlite::fromJSON(jasp_to_json(doc), simplifyVector = FALSE)
  skip_keys <- if (isTRUE(check_ids)) setdiff(.RESULT_STRUCTURAL_KEYS, "id") else .RESULT_STRUCTURAL_KEYS
  walk <- function(obj, path = "$") {
    if (is.character(obj)) {
      if (any(grepl(.TOKEN_PREFIX, obj, fixed = TRUE))) {
        stop(sprintf("Leaked D11 token at %s: %s", path, paste(obj, collapse = ", ")), call. = FALSE)
      }
    } else if (is.list(obj)) {
      nms <- names(obj)
      for (i in seq_along(obj)) {
        k <- if (!is.null(nms)) nms[i] else ""
        if (nzchar(k) && k %in% skip_keys) next
        sub_path <- if (nzchar(k)) paste0(path, ".", k) else sprintf("%s[%d]", path, i)
        walk(obj[[i]], sub_path)
      }
    }
  }
  walk(parsed)
  invisible(TRUE)
}

.values_close <- function(actual, expected, rel = 1e-6, abs_tol = 1e-9) {
  if (is.null(expected) && is.null(actual)) return(TRUE)
  if (identical(expected, "NaN")) return(identical(actual, "NaN") || (is.numeric(actual) && is.nan(actual)))
  if (identical(expected, "Inf")) return(identical(actual, "Inf") || (is.numeric(actual) && is.infinite(actual) && actual > 0))
  if (identical(expected, "-Inf")) return(identical(actual, "-Inf") || (is.numeric(actual) && is.infinite(actual) && actual < 0))
  if (is.logical(expected) || is.logical(actual)) return(identical(actual, expected))
  if (is.numeric(expected) && is.numeric(actual) && length(expected) == 1L && length(actual) == 1L) {
    diff <- abs(as.numeric(actual) - as.numeric(expected))
    return(diff <= max(abs_tol, rel * max(abs(as.numeric(actual)), abs(as.numeric(expected)))))
  }
  if (is.list(expected) && is.list(actual)) {
    if (length(expected) != length(actual)) return(FALSE)
    en <- names(expected)
    if (!is.null(en)) {
      if (!setequal(en, names(actual))) return(FALSE)
      return(all(vapply(en, function(k) .values_close(actual[[k]], expected[[k]], rel, abs_tol), logical(1L))))
    }
    return(all(vapply(seq_along(expected), function(i) .values_close(actual[[i]], expected[[i]], rel, abs_tol), logical(1L))))
  }
  identical(actual, expected)
}

#' Float-tolerant comparison of a `TableNode`'s rows against expected row lists.
#' @export
expect_table_close <- function(table_node, expected_rows, rel = 1e-6, abs_tol = 1e-9) {
  rows <- unclass(table_node$rows)
  if (is.null(rows)) stop(sprintf("Table '%s' has NULL rows", table_node$id), call. = FALSE)
  if (length(rows) != length(expected_rows)) {
    stop(sprintf("Table '%s' row count mismatch: got %d, expected %d",
                 table_node$id, length(rows), length(expected_rows)), call. = FALSE)
  }
  errs <- character(0)
  for (i in seq_along(expected_rows)) {
    act_r <- rows[[i]]
    exp_r <- expected_rows[[i]]
    for (k in names(exp_r)) {
      if (!(k %in% names(act_r))) {
        errs <- c(errs, sprintf("  row[%d][['%s']]: missing", i, k))
      } else if (!.values_close(act_r[[k]], exp_r[[k]], rel = rel, abs_tol = abs_tol)) {
        errs <- c(errs, sprintf("  row[%d][['%s']]: got %s, expected %s",
                                i, k, deparse1(act_r[[k]]), deparse1(exp_r[[k]])))
      }
    }
  }
  if (length(errs) > 0L) {
    stop(paste0("Table '", table_node$id, "' mismatch:\n", paste(errs, collapse = "\n")), call. = FALSE)
  }
  invisible(TRUE)
}

#' Run a `jasp_analysis` function in tests with zero boilerplate (supports 0 / 1 / N inputs,
#' `encoded = TRUE` D11 `av2` manifests, streaming capture, CAS, limits, and staged outputs).
#' @export
jasp_test_run <- function(analysis_fn, data = NULL, options = list(),
                          cache = NULL, cas_threshold_ms = 15.0,
                          poll_cancel = NULL, limit_overrides = NULL,
                          validate = TRUE, record_stream = TRUE,
                          partial_min_interval_s = 0.0,
                          dataset_id = "test-ds", encoded = FALSE,
                          dev_mode = FALSE, work_dir = NULL) {
  cleanup <- FALSE
  if (is.null(work_dir)) {
    work_dir <- tempfile("jasp-test-")
    dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
    cleanup <- TRUE
  }
  on.exit(if (cleanup) unlink(work_dir, recursive = TRUE, force = TRUE), add = TRUE)

  spec <- attr(analysis_fn, "jasp_analysis")
  input_mode <- if (!is.null(spec)) spec$input_mode else .infer_input_mode(analysis_fn)
  eff_options <- options

  if (is.null(data) || identical(input_mode, "none")) {
    run_data <- NULL
  } else if (identical(input_mode, "multi")) {
    slotted <- list()
    combined_d2t <- character(0)
    for (sn in names(data)) {
      slot_val <- data[[sn]]
      sid <- paste0(dataset_id, "-", sn)
      if (inherits(slot_val, "jasp_dataset")) {
        slotted[[sn]] <- slot_val
      } else if (isTRUE(encoded)) {
        enc <- jasp_make_encoded_dataset(as.data.frame(slot_val), file.path(work_dir, paste0(sid, "_av2")), dataset_id = sid)
        slotted[[sn]] <- enc$dataset
        combined_d2t[names(enc$display_to_token)] <- enc$display_to_token
      } else {
        slotted[[sn]] <- jasp_dataset_from_df(as.data.frame(slot_val), file.path(work_dir, paste0(sid, ".arrow")), dataset_id = sid)
      }
    }
    if (isTRUE(encoded) && length(combined_d2t) > 0L) {
      eff_options <- .encode_opt_refs(options, combined_d2t)
    }
    run_data <- slotted
  } else {
    if (inherits(data, "jasp_dataset")) {
      run_data <- data
    } else if (isTRUE(encoded)) {
      enc <- jasp_make_encoded_dataset(as.data.frame(data), file.path(work_dir, paste0(dataset_id, "_av2")), dataset_id = dataset_id)
      run_data <- enc$dataset
      eff_options <- .encode_opt_refs(options, enc$display_to_token)
    } else {
      run_data <- jasp_dataset_from_df(as.data.frame(data), file.path(work_dir, paste0(dataset_id, ".arrow")), dataset_id = dataset_id)
    }
  }

  partials <- list()
  progress_events <- list()
  results_dir <- file.path(work_dir, "results")
  dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

  out <- jasp_run_analysis(
    analysis_fn,
    data                   = run_data,
    options                = eff_options,
    cache                  = cache,
    cas_threshold_ms       = cas_threshold_ms,
    poll_cancel            = poll_cancel,
    on_progress            = if (isTRUE(record_stream)) function(ev) progress_events[[length(progress_events) + 1L]] <<- ev else NULL,
    on_partial_results     = if (isTRUE(record_stream)) function(d) partials[[length(partials) + 1L]] <<- d else NULL,
    partial_min_interval_s = partial_min_interval_s,
    limit_overrides        = limit_overrides,
    output_dir             = results_dir,
    dev_mode               = dev_mode
  )

  if (isTRUE(validate)) {
    expect_valid_document(out$document)
    if (isTRUE(encoded)) expect_no_leaked_tokens(out$document)
  }

  col_tables <- list()
  ds_tables <- list()
  if (!is.null(out$data_outputs)) {
    for (sp in unclass(out$data_outputs$columns)) {
      p <- file.path(out$output_dir %||% results_dir, sp$staging_path)
      if (file.exists(p)) col_tables[[sp$output_key]] <- as.data.frame(arrow::read_feather(p, as_data_frame = FALSE))
    }
    for (sp in unclass(out$data_outputs$datasets)) {
      p <- file.path(out$output_dir %||% results_dir, sp$staging_path)
      if (file.exists(p)) ds_tables[[sp$output_key]] <- as.data.frame(arrow::read_feather(p, as_data_frame = FALSE))
    }
  }

  all_nodes <- .iter_result_nodes(out$document$nodes)
  by_id <- stats::setNames(all_nodes, vapply(all_nodes, function(n) n$id, character(1L)))

  res <- list(
    document              = out$document,
    used_keys             = out$used_keys,
    stats                 = out$stats,
    partials              = partials,
    progress_events       = progress_events,
    data_outputs          = out$data_outputs,
    output_column_frames  = col_tables,
    output_dataset_frames = ds_tables,
    node_ids              = names(by_id),
    node = function(id) {
      if (!(id %in% names(by_id))) stop(sprintf("Node '%s' not found", id), call. = FALSE)
      by_id[[id]]
    },
    table = function(id) {
      n <- by_id[[id]]
      if (is.null(n) || !identical(n$type, "table")) stop(sprintf("Table '%s' not found", id), call. = FALSE)
      n
    },
    plot = function(id) {
      n <- by_id[[id]]
      if (is.null(n) || !identical(n$type, "plot")) stop(sprintf("Plot '%s' not found", id), call. = FALSE)
      n
    },
    output_column = function(key) {
      df <- col_tables[[key]]
      if (is.null(df)) stop(sprintf("Output column '%s' not found", key), call. = FALSE)
      if ("value" %in% names(df)) df[["value"]] else df[[ncol(df)]]
    },
    output_dataset = function(key) {
      df <- ds_tables[[key]]
      if (is.null(df)) stop(sprintf("Output dataset '%s' not found", key), call. = FALSE)
      df
    }
  )
  class(res) <- "jasp_test_run_result"
  res
}

# ── Static module validator (`jasp_check`) ────────────────────────────────────

.extract_desc_analysis_funcs <- function(desc_text) {
  funcs <- character(0)
  m <- gregexpr("\\bAnalysis\\s*\\{", desc_text, perl = TRUE)[[1L]]
  if (length(m) == 1L && m[1L] == -1L) return(funcs)
  lens <- attr(m, "match.length")
  chars <- strsplit(desc_text, "", fixed = TRUE)[[1L]]
  n_tot <- length(chars)
  for (i in seq_along(m)) {
    pos <- m[i] + lens[i]
    depth <- 1L
    start <- pos
    while (pos <= n_tot && depth > 0L) {
      ch <- chars[pos]
      if (ch == "{") depth <- depth + 1L
      else if (ch == "}") depth <- depth - 1L
      pos <- pos + 1L
    }
    block <- paste0(chars[start:(pos - 2L)], collapse = "")
    fm <- regexec('\\bfunc\\s*:\\s*"([^"]+)"', block, perl = TRUE)
    reg <- regmatches(block, fm)[[1L]]
    if (length(reg) >= 2L) funcs <- c(funcs, reg[2L])
  }
  unique(funcs)
}

.extract_qml_enum_values <- function(qml_text) {
  # Extract literal string values inside RadioButtonGroup { name: "..." ... value: "..." }
  # and DropDown { name: "..." ... values: [ { ..., value: "..." }, ... ] } blocks.
  out <- list()
  m <- gregexpr("\\b(RadioButtonGroup|DropDown)\\s*\\{", qml_text, perl = TRUE)[[1L]]
  if (length(m) == 1L && m[1L] == -1L) return(out)
  lens <- attr(m, "match.length")
  chars <- strsplit(qml_text, "", fixed = TRUE)[[1L]]
  n_tot <- length(chars)
  for (i in seq_along(m)) {
    pos <- m[i] + lens[i]
    depth <- 1L
    start <- pos
    while (pos <= n_tot && depth > 0L) {
      ch <- chars[pos]
      if (ch == "{") depth <- depth + 1L
      else if (ch == "}") depth <- depth - 1L
      pos <- pos + 1L
    }
    if (pos - 2L < start) next
    block <- paste0(chars[start:(pos - 2L)], collapse = "")
    # Strip any nested RadioButtonGroup / DropDown blocks (they are visited independently by the outer loop)
    repeat {
      nm_sub <- regexpr("\\b(RadioButtonGroup|DropDown)\\s*\\{", block, perl = TRUE)
      if (nm_sub[1L] == -1L) break
      bch <- strsplit(block, "", fixed = TRUE)[[1L]]
      nb <- length(bch)
      sp <- nm_sub[1L] + attr(nm_sub, "match.length")
      sd <- 1L
      while (sp <= nb && sd > 0L) {
        if (bch[sp] == "{") sd <- sd + 1L
        else if (bch[sp] == "}") sd <- sd - 1L
        sp <- sp + 1L
      }
      before <- if (nm_sub[1L] > 1L) paste0(bch[1:(nm_sub[1L] - 1L)], collapse = "") else ""
      after  <- if (sp <= nb) paste0(bch[sp:nb], collapse = "") else ""
      block <- paste0(before, after)
    }
    # Only match the top-level `name: "..."` before any nested child block
    nm_m <- regexec('\\bname\\s*:\\s*"([^"]+)"', block, perl = TRUE)
    nm_reg <- regmatches(block, nm_m)[[1L]]
    if (length(nm_reg) < 2L) next
    ctrl_name <- nm_reg[2L]
    vm <- gregexpr('\\bvalue\\s*:\\s*"([^"]+)"', block, perl = TRUE)
    v_hits <- regmatches(block, vm)[[1L]]
    if (length(v_hits) > 0L) {
      vals <- unique(sub('^.*value\\s*:\\s*"([^"]+)".*$', "\\1", v_hits, perl = TRUE))
      out[[ctrl_name]] <- unique(c(out[[ctrl_name]], vals))
    }
  }
  out
}

#' Validate a `jasp_module`'s manifest, `Description.qml`, QML forms, and option schemas.
#' @export
jasp_check <- function(mod, check_qml_options = FALSE) {
  if (!inherits(mod, "jasp_module")) stop("jasp_check() expects a jasp_module object", call. = FALSE)
  warnings <- character(0)
  if (!nzchar(mod$name)) stop("Module missing name", call. = FALSE)
  if (!nzchar(mod$version)) stop(sprintf("Module '%s' missing version", mod$name), call. = FALSE)
  if (length(mod$analyses) == 0L) stop(sprintf("Module '%s' has no analyses", mod$name), call. = FALSE)

  if (is.null(mod$ui_dir) || !dir.exists(mod$ui_dir)) {
    warnings <- c(warnings, sprintf("Module '%s' has no ui_dir (headless compute-only)", mod$name))
    return(warnings)
  }

  ui_dir <- mod$ui_dir
  if (!identical(basename(ui_dir), mod$name)) {
    stop(sprintf("Module '%s' ui_dir leaf folder '%s' must equal module name", mod$name, basename(ui_dir)),
         call. = FALSE)
  }

  desc_qml <- file.path(ui_dir, "Description.qml")
  manifest_path <- file.path(ui_dir, "jasp-module.json")
  qml_dir <- file.path(ui_dir, "qml")
  icons_dir <- file.path(ui_dir, "icons")
  if (!file.exists(desc_qml)) stop(sprintf("Missing Description.qml in %s", ui_dir), call. = FALSE)
  if (!file.exists(manifest_path)) stop(sprintf("Missing jasp-module.json in %s", ui_dir), call. = FALSE)
  if (!dir.exists(qml_dir)) stop(sprintf("Missing qml/ directory in %s", ui_dir), call. = FALSE)
  if (!dir.exists(icons_dir)) stop(sprintf("Missing icons/ directory in %s", ui_dir), call. = FALSE)

  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = FALSE)
  if (!identical(manifest$runtime, "r-ng")) {
    stop(sprintf("%s: expected runtime='r-ng', got '%s'", manifest_path, as.character(manifest$runtime %||% "")),
         call. = FALSE)
  }
  if (!identical(manifest$name, mod$name)) {
    stop(sprintf("%s: name '%s' != '%s'", manifest_path, as.character(manifest$name %||% ""), mod$name),
         call. = FALSE)
  }
  if (!identical(manifest$version, mod$version)) {
    stop(sprintf("%s: version '%s' != '%s'", manifest_path, as.character(manifest$version %||% ""), mod$version),
         call. = FALSE)
  }

  code_analyses <- sort(names(mod$analyses))
  manifest_analyses <- sort(as.character(unlist(manifest$analyses, use.names = FALSE)))
  if (!identical(code_analyses, manifest_analyses)) {
    stop(sprintf("jasp-module.json analyses [%s] != MODULE$analyses [%s]",
                 paste(manifest_analyses, collapse = ", "), paste(code_analyses, collapse = ", ")),
         call. = FALSE)
  }

  desc_text <- paste(readLines(desc_qml, warn = FALSE), collapse = "\n")
  desc_funcs <- sort(.extract_desc_analysis_funcs(desc_text))
  if (!identical(desc_funcs, code_analyses)) {
    stop(sprintf("Description.qml Analysis funcs [%s] != MODULE$analyses [%s]",
                 paste(desc_funcs, collapse = ", "), paste(code_analyses, collapse = ", ")),
         call. = FALSE)
  }

  for (aname in code_analyses) {
    qml_file <- file.path(qml_dir, paste0(aname, ".qml"))
    if (!file.exists(qml_file)) {
      stop(sprintf("Missing QML form for analysis '%s': %s", aname, qml_file), call. = FALSE)
    }
    if (isTRUE(check_qml_options)) {
      fn <- mod$analyses[[aname]]
      spec <- attr(fn, "jasp_analysis")
      if (!is.null(spec) && !is.null(spec$options)) {
        accepted <- options_accepted_names(spec$options)
        qml_text <- paste(readLines(qml_file, warn = FALSE), collapse = "\n")
        qml_clean <- gsub("\\bAvailableVariablesList\\s*\\{[^}]*\\}", "", qml_text, perl = TRUE)
        m_all <- gregexpr('\\bname\\s*:\\s*"([^"]+)"', qml_clean, perl = TRUE)
        raw_hits <- regmatches(qml_clean, m_all)[[1L]]
        qml_names <- unique(sub('^.*name\\s*:\\s*"([^"]+)".*$', "\\1", raw_hits, perl = TRUE))
        qml_names <- setdiff(qml_names, .QML_UI_ONLY_NAMES)
        unknown <- sort(setdiff(qml_names, accepted))
        if (length(unknown) > 0L) {
          warnings <- c(warnings, sprintf("%s.qml has controls not in options schema: %s",
                                          aname, paste(unknown, collapse = ", ")))
        }
        # Also cross-check QML RadioButtonGroup / DropDown literal string values against opt_enum choices.
        qml_enums <- .extract_qml_enum_values(qml_text)
        if (length(qml_enums) > 0L && inherits(spec$options, "jasp_options_schema")) {
          alias_to_field <- list()
          for (fname in names(spec$options$fields)) {
            fld <- spec$options$fields[[fname]]
            if (identical(fld$kind, "enum")) {
              keys <- unique(c(fname, .to_camel_case(fname), fld$alias))
              keys <- keys[!is.null(keys) & nzchar(keys)]
              for (k in keys) alias_to_field[[k]] <- fld
            }
          }
          for (ctrl_nm in names(qml_enums)) {
            fld <- alias_to_field[[ctrl_nm]]
            if (!is.null(fld) && length(fld$choices) > 0L) {
              bad_vals <- setdiff(qml_enums[[ctrl_nm]], fld$choices)
              if (length(bad_vals) > 0L) {
                warnings <- c(warnings, sprintf(
                  "%s.qml control '%s' emits value(s) [%s] not accepted by opt_enum choices [%s]",
                  aname, ctrl_nm, paste(bad_vals, collapse = ", "), paste(fld$choices, collapse = ", ")
                ))
              }
            }
          }
        }
      }
    }
  }
  warnings
}
