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

.r_vec_to_v3_blob_column <- function(vec, dest_dir,
                                      measure_override = NULL,
                                      format_override = NULL,
                                      coerce_chr_to_factor = TRUE) {
  fmt <- if (is.list(format_override)) format_override else list()
  if (inherits(vec, "POSIXlt")) vec <- as.POSIXct(vec)

  if (inherits(vec, "Array") || inherits(vec, "ChunkedArray")) {
    arr <- if (inherits(vec, "ChunkedArray")) arrow::as_arrow_array(vec) else vec
    cls <- .classify_arrow_type_r(arr$type)
    t_str <- arr$type$ToString()
    data_type <- if (startsWith(t_str, "dictionary")) {
      "dictionary"
    } else if (grepl("^decimal(128|256)?\\(", t_str)) {
      "decimal128"
    } else if (grepl("^date(32|64)", t_str)) {
      "date32"
    } else if (grepl("^timestamp\\[", t_str)) {
      "timestamp"
    } else if (grepl("^time(32|64)", t_str)) {
      "time64"
    } else if (grepl("^duration\\[", t_str)) {
      "duration"
    } else if (identical(t_str, "bool")) {
      "boolean"
    } else if (grepl("^u?int(8|16|32|64)$", t_str)) {
      "int64"
    } else if (t_str %in% c("double", "float", "halffloat")) {
      "float64"
    } else {
      "utf8"
    }
    lvls <- if (identical(data_type, "dictionary")) {
      v <- arr$as_vector()
      if (is.factor(v)) levels(v) else NULL
    } else {
      NULL
    }
    measure <- measure_override %||% .default_measure_for_data_type(cls$data_type, ordered_dict = cls$ordered_dict)
    norm_fmt <- .normalize_column_format(fmt, decimal_scale = cls$decimal_scale, timezone = cls$arrow_tz)
    stored <- .store_column_levels(dest_dir, lvls)
    return(list(
      array       = arr,
      data_type   = data_type,
      measure     = measure,
      format      = norm_fmt,
      levels      = stored[["levels"]],
      levels_blob = stored[["levels_blob"]]
    ))
  }

  if (inherits(vec, "Date")) {
    arr <- arrow::Array$create(vec, type = arrow::date32())
    return(list(
      array       = arr,
      data_type   = "date32",
      measure     = measure_override %||% "scale",
      format      = .normalize_column_format(fmt),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  if (inherits(vec, "POSIXct")) {
    tz <- attr(vec, "tzone")
    tz <- if (is.character(tz) && length(tz) >= 1L && !is.na(tz[1L]) && nzchar(tz[1L])) tz[1L] else ""
    dt <- if (nzchar(tz)) arrow::timestamp("us", timezone = tz) else arrow::timestamp("us")
    arr <- arrow::Array$create(vec, type = dt)
    return(list(
      array       = arr,
      data_type   = "timestamp",
      measure     = measure_override %||% "scale",
      format      = .normalize_column_format(fmt, timezone = if (nzchar(tz)) tz else NULL),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  if (inherits(vec, "hms")) {
    arr <- arrow::Array$create(vec, type = arrow::time64("us"))
    return(list(
      array       = arr,
      data_type   = "time64",
      measure     = measure_override %||% "ordinal",
      format      = .normalize_column_format(fmt),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  if (inherits(vec, "difftime")) {
    secs <- as.difftime(as.numeric(vec, units = "secs"), units = "secs")
    arr <- arrow::Array$create(secs, type = arrow::duration("us"))
    return(list(
      array       = arr,
      data_type   = "duration",
      measure     = measure_override %||% "scale",
      format      = .normalize_column_format(fmt),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  if (inherits(vec, "integer64") || is.integer(vec)) {
    arr <- arrow::Array$create(vec, type = arrow::int64())
    return(list(
      array       = arr,
      data_type   = "int64",
      measure     = measure_override %||% "scale",
      format      = .normalize_column_format(fmt),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  if (is.factor(vec) || (is.character(vec) && isTRUE(coerce_chr_to_factor))) {
    fac <- if (is.factor(vec)) vec else factor(vec)
    lvls <- levels(fac)
    eff_measure <- measure_override %||% if (is.ordered(fac)) "ordinal" else "nominal"
    arr <- arrow::Array$create(
      fac,
      type = arrow::dictionary(arrow::int32(), arrow::utf8(), ordered = is.ordered(fac))
    )
    stored <- .store_column_levels(dest_dir, lvls)
    return(list(
      array       = arr,
      data_type   = "dictionary",
      measure     = eff_measure,
      format      = .normalize_column_format(fmt),
      levels      = stored[["levels"]],
      levels_blob = stored[["levels_blob"]]
    ))
  }
  if (is.character(vec)) {
    arr <- arrow::Array$create(vec, type = arrow::utf8())
    return(list(
      array       = arr,
      data_type   = "utf8",
      measure     = measure_override %||% "unstructured",
      format      = .normalize_column_format(fmt),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  if (is.logical(vec)) {
    arr <- arrow::Array$create(vec, type = arrow::boolean())
    return(list(
      array       = arr,
      data_type   = "boolean",
      measure     = measure_override %||% "nominal",
      format      = .normalize_column_format(fmt),
      levels      = NULL,
      levels_blob = NULL
    ))
  }
  arr <- arrow::Array$create(as.double(vec), type = arrow::float64())
  list(
    array       = arr,
    data_type   = "float64",
    measure     = measure_override %||% "scale",
    format      = .normalize_column_format(fmt),
    levels      = NULL,
    levels_blob = NULL
  )
}

#' Build a real `jasp-table-v3` JSON manifest (`kind = "dataset"` or `"view"`) + pure `.arrow`
#' blob(s) (with automatic `meta/levels_<blake3_24>.json` spill when `length(levels) > 256`).
#'
#' Returns a `jasp_dataset` handle (with `attr(ds, "manifest_path")` and
#' `attr(ds, "display_to_token")` when `encoded = TRUE`).
#' @export
jasp_test_dataset <- function(df, dest_dir, dataset_id = "test-ds",
                              kind = c("dataset", "view"), encoded = FALSE,
                              measures = NULL, formats = NULL, descriptions = NULL,
                              labels = NULL, empty_values = NULL,
                              coerce_chr_to_factor = isTRUE(encoded)) {
  kind <- match.arg(kind)
  is_view <- identical(kind, "view")
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  cols_dir <- file.path(dest_dir, "cols")
  dir.create(cols_dir, recursive = TRUE, showWarnings = FALSE)
  if (is_view) {
    dir.create(file.path(dest_dir, "rows"), recursive = TRUE, showWarnings = FALSE)
  }

  n_rows <- if (is.data.frame(df)) nrow(df) else if (length(df) > 0L) length(df[[1L]]) else 0L
  col_names <- names(df)
  if (is.null(col_names)) col_names <- character(0)

  blob_arrays <- list()
  blob_fields <- list()
  columns_meta <- list()
  display_to_token <- character(0)
  ds_uid <- paste0("uid-", dataset_id)

  for (i in seq_along(col_names)) {
    nm <- col_names[i]
    tok <- if (isTRUE(encoded)) .d11_encode_name(nm) else nm
    display_to_token[[nm]] <- tok
    vec <- df[[nm]]
    bcol <- paste0("c", i - 1L)
    conv <- .r_vec_to_v3_blob_column(
      vec,
      dest_dir = dest_dir,
      measure_override = if (!is.null(measures)) measures[[nm]] else NULL,
      format_override = if (!is.null(formats)) formats[[nm]] else NULL,
      coerce_chr_to_factor = coerce_chr_to_factor
    )
    blob_arrays[[bcol]] <- conv$array
    blob_fields[[i]] <- arrow::field(bcol, conv$array$type)

    phys_name <- if (is_view && isTRUE(encoded)) paste0(tok, "_", conv$measure) else tok
    sink <- arrow::BufferOutputStream$create()
    arrow::write_feather(
      arrow::arrow_table(col = conv$array, schema = arrow::schema(arrow::field("col", conv$array$type))),
      sink,
      compression = "uncompressed"
    )
    col_hash <- jasp_blake3_chunks(list(
      charToRaw("jasp-testcol-v3"), as.raw(0L),
      charToRaw(ds_uid), as.raw(0L),
      charToRaw(phys_name), as.raw(0L),
      charToRaw(conv$data_type), as.raw(0L),
      charToRaw(conv$measure), as.raw(0L),
      charToRaw(enc2utf8(jasp_to_json(conv[["format"]]))), as.raw(0L),
      charToRaw(enc2utf8(jasp_to_json(conv[["levels"]]))), as.raw(0L),
      charToRaw(conv[["levels_blob"]] %||% ""), as.raw(0L),
      as.raw(sink$finish()$data())
    ))

    col_entry <- list(
      name         = phys_name,
      display_name = nm,
      measure      = conv[["measure"]],
      data_type    = conv[["data_type"]],
      nullable     = TRUE,
      col_hash     = col_hash,
      blob         = "cols/g_0.arrow",
      blob_col     = bcol
    )
    if (!is.null(conv[["format"]]) && length(conv[["format"]]) > 0L) col_entry$format <- conv[["format"]]
    if (!is.null(conv[["levels"]])) col_entry$levels <- conv[["levels"]]
    if (!is.null(conv[["levels_blob"]])) col_entry$levels_blob <- conv[["levels_blob"]]
    if (!is.null(descriptions) && !is.null(descriptions[[nm]])) {
      col_entry$description <- as.character(descriptions[[nm]])[1L]
    }
    if (!is_view) {
      if (!is.null(labels) && !is.null(labels[[nm]]) && length(labels[[nm]]) > 0L) {
        col_entry$labels <- as.list(labels[[nm]])
      }
      if (!is.null(empty_values) && !is.null(empty_values[[nm]]) && length(empty_values[[nm]]) > 0L) {
        col_entry$empty_values <- I(as.list(as.character(empty_values[[nm]])))
      }
      col_entry$storage <- list(
        col_rev    = 1L,
        data_rev   = 1L,
        block_rows = I(list(as.integer(n_rows)))
      )
    } else {
      col_entry$view <- list(
        source_token = tok,
        cast         = if (isTRUE(encoded)) conv$measure else "native"
      )
    }
    columns_meta[[i]] <- col_entry
  }

  blob_path <- file.path(cols_dir, "g_0.arrow")
  if (length(blob_arrays) > 0L) {
    sch <- do.call(arrow::schema, blob_fields)
    tbl <- do.call(arrow::arrow_table, c(blob_arrays, list(schema = sch)))
    arrow::write_feather(tbl, blob_path, compression = "lz4")
  } else {
    arrow::write_feather(arrow::arrow_table(schema = arrow::schema()), blob_path, compression = "lz4")
  }

  manifest <- list(
    format_version = .TABLE_FORMAT_VERSION,
    kind           = kind,
    dataset_id     = dataset_id,
    dataset_uid    = ds_uid,
    revision       = 0L,
    rows           = as.integer(n_rows),
    row_rev        = 0L,
    columns        = I(columns_meta)
  )

  if (is_view) {
    row_path <- file.path(dest_dir, "rows", "r_0.arrow")
    br_arr <- arrow::Array$create(seq.int(0L, length.out = n_rows), type = arrow::int32())
    br_tbl <- arrow::arrow_table(
      "__base_row" = br_arr,
      schema = arrow::schema(arrow::field("__base_row", arrow::int32()))
    )
    arrow::write_feather(br_tbl, row_path, compression = "lz4")
    rmh <- jasp_blake3_chunks(list(
      charToRaw("jasp-testrow-v3"), as.raw(0L),
      charToRaw(ds_uid), as.raw(0L),
      charToRaw(as.character(n_rows))
    ))
    manifest$view <- list(
      view_id       = paste0("v-", dataset_id),
      row_mask_hash = rmh,
      base_row      = list(
        blob         = "rows/r_0.arrow",
        blob_col     = "__base_row",
        base_rows    = as.integer(n_rows),
        base_row_rev = 0L
      ),
      spec          = structure(list(), names = character(0))
    )
  } else {
    manifest$storage <- list(
      next_rev = 1L,
      filters  = I(list())
    )
  }

  manifest_path <- file.path(dest_dir, paste0(dataset_id, ".json"))
  writeLines(jasp_to_json(manifest), manifest_path, useBytes = TRUE)
  ds <- jasp_dataset(manifest_path, dataset_id = dataset_id)
  attr(ds, "manifest_path") <- normalizePath(manifest_path, winslash = "/", mustWork = FALSE)
  attr(ds, "display_to_token") <- display_to_token
  ds
}

#' Build a realistic `jasp-table-v3` (`kind = "view"`) clumped-blob manifest with D11
#' `jasp_enc_hex_*` tokens and pure `.arrow` blobs for tests.
#' Returns `list(dataset = jasp_dataset, display_to_token = named_chr, manifest_path = chr)`.
#' @export
jasp_make_encoded_dataset <- function(df, dest_dir, dataset_id = "test-ds",
                                      kind = c("view", "dataset")) {
  kind <- match.arg(kind)
  ds <- jasp_test_dataset(
    df,
    dest_dir = dest_dir,
    dataset_id = dataset_id,
    kind = kind,
    encoded = TRUE,
    coerce_chr_to_factor = TRUE
  )
  list(
    dataset          = ds,
    display_to_token = attr(ds, "display_to_token"),
    manifest_path    = attr(ds, "manifest_path")
  )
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
    if (identical(n$type, "data") && identical(n$status, "complete")) {
      if (!is.list(n$data)) {
        stop(sprintf("DataNode '%s' missing list `data` payload", n$id), call. = FALSE)
      }
    }
  }
  invisible(parsed)
}

#' Assert that zero raw `jasp_enc_hex_*` D11 tokens leaked into user-visible result fields,
#' `node$export`, `DataNode$data`, or `node$id` (when `check_ids = TRUE`, since `ApaTable` uses
#' `node$id` for CSV export filenames).
#' @export
expect_no_leaked_tokens <- function(doc, check_ids = TRUE) {
  parsed <- jsonlite::fromJSON(jasp_to_json(doc), simplifyVector = FALSE)
  skip_keys <- if (isTRUE(check_ids)) setdiff(.RESULT_STRUCTURAL_KEYS, "id") else .RESULT_STRUCTURAL_KEYS
  walk_strict <- function(obj, path) {
    if (is.character(obj)) {
      if (any(grepl(.TOKEN_PREFIX, obj, fixed = TRUE))) {
        stop(sprintf("Leaked D11 token at %s: %s", path, paste(obj, collapse = ", ")), call. = FALSE)
      }
    } else if (is.list(obj)) {
      nms <- names(obj)
      for (i in seq_along(obj)) {
        k <- if (!is.null(nms)) nms[i] else ""
        if (nzchar(k) && grepl(.TOKEN_PREFIX, k, fixed = TRUE)) {
          stop(sprintf("Leaked D11 token in key at %s.%s", path, k), call. = FALSE)
        }
        sub_path <- if (nzchar(k)) paste0(path, ".", k) else sprintf("%s[%d]", path, i)
        walk_strict(obj[[i]], sub_path)
      }
    }
  }
  walk <- function(obj, path = "$") {
    if (is.character(obj)) {
      if (any(grepl(.TOKEN_PREFIX, obj, fixed = TRUE))) {
        stop(sprintf("Leaked D11 token at %s: %s", path, paste(obj, collapse = ", ")), call. = FALSE)
      }
    } else if (is.list(obj)) {
      nms <- names(obj)
      is_data_node <- !is.null(nms) && identical(obj[["type"]], "data")
      for (i in seq_along(obj)) {
        k <- if (!is.null(nms)) nms[i] else ""
        sub_path <- if (nzchar(k)) paste0(path, ".", k) else sprintf("%s[%d]", path, i)
        if (identical(k, "export") || (is_data_node && identical(k, "data"))) {
          walk_strict(obj[[i]], sub_path)
          next
        }
        if (nzchar(k) && k %in% skip_keys) next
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
#' `encoded = TRUE` D11 `jasp-table-v3` manifests, streaming capture, CAS, limits, and staged outputs).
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
        enc <- jasp_make_encoded_dataset(as.data.frame(slot_val), file.path(work_dir, paste0(sid, "_v3")), dataset_id = sid)
        slotted[[sn]] <- enc$dataset
        combined_d2t[names(enc$display_to_token)] <- enc$display_to_token
      } else {
        slotted[[sn]] <- jasp_test_dataset(
          as.data.frame(slot_val),
          file.path(work_dir, paste0(sid, "_ds")),
          dataset_id = sid,
          kind = "dataset",
          encoded = FALSE,
          coerce_chr_to_factor = FALSE
        )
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
      enc <- jasp_make_encoded_dataset(as.data.frame(data), file.path(work_dir, paste0(dataset_id, "_v3")), dataset_id = dataset_id)
      run_data <- enc$dataset
      eff_options <- .encode_opt_refs(options, enc$display_to_token)
    } else {
      run_data <- jasp_test_dataset(
        as.data.frame(data),
        file.path(work_dir, paste0(dataset_id, "_ds")),
        dataset_id = dataset_id,
        kind = "dataset",
        encoded = FALSE,
        coerce_chr_to_factor = FALSE
      )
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
  col_descriptors <- list()
  ds_descriptors <- list()
  col_levels_resolved <- list()
  ds_levels_resolved <- list()
  eff_out_dir <- out$output_dir %||% results_dir
  if (!is.null(out$data_outputs)) {
    parsed_outputs <- jsonlite::fromJSON(jasp_to_json(out$data_outputs), simplifyVector = FALSE)
    for (sp in (parsed_outputs$columns %||% list())) {
      p <- file.path(eff_out_dir, sp$staging_path)
      if (file.exists(p)) col_tables[[sp$output_key]] <- as.data.frame(arrow::read_feather(p, as_data_frame = FALSE))
      if (is.list(sp$column)) {
        col_descriptors[[sp$output_key]] <- sp$column
        lvls <- .resolve_column_levels(sp$column, eff_out_dir, allow_absolute = FALSE)
        if (!is.null(lvls)) col_levels_resolved[[sp$output_key]] <- lvls
      }
    }
    for (sp in (parsed_outputs$datasets %||% list())) {
      p <- file.path(eff_out_dir, sp$staging_path)
      if (file.exists(p)) ds_tables[[sp$output_key]] <- as.data.frame(arrow::read_feather(p, as_data_frame = FALSE))
      if (is.list(sp$columns)) {
        ds_descriptors[[sp$output_key]] <- sp$columns
        per_col_lvls <- list()
        for (cd in sp$columns) {
          lvls <- .resolve_column_levels(cd, eff_out_dir, allow_absolute = FALSE)
          if (!is.null(lvls) && !is.null(cd$name)) per_col_lvls[[cd$name]] <- lvls
        }
        ds_levels_resolved[[sp$output_key]] <- per_col_lvls
      }
    }
  }

  all_nodes <- .iter_result_nodes(out$document$nodes)
  by_id <- stats::setNames(all_nodes, vapply(all_nodes, function(n) n$id, character(1L)))

  res <- list(
    document                   = out$document,
    used_keys                  = out$used_keys,
    stats                      = out$stats,
    partials                   = partials,
    progress_events            = progress_events,
    data_outputs               = out$data_outputs,
    output_column_frames          = col_tables,
    output_dataset_frames         = ds_tables,
    output_column_descriptor_map  = col_descriptors,
    output_dataset_descriptor_map = ds_descriptors,
    output_column_levels          = col_levels_resolved,
    output_dataset_levels         = ds_levels_resolved,
    node_ids                   = names(by_id),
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
    data = function(id) {
      n <- by_id[[id]]
      if (is.null(n) || !identical(n$type, "data")) stop(sprintf("DataNode '%s' not found", id), call. = FALSE)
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
    },
    output_column_descriptor = function(key) {
      d <- col_descriptors[[key]]
      if (is.null(d)) stop(sprintf("Output column descriptor '%s' not found", key), call. = FALSE)
      d
    },
    output_dataset_descriptors = function(key) {
      d <- ds_descriptors[[key]]
      if (is.null(d)) stop(sprintf("Output dataset descriptors '%s' not found", key), call. = FALSE)
      d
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
        # Also cross-check QML RadioButtonGroup / DropDown literal string values against opt_enum choices
        # (recursively across nested opt_list(item_schema = ...) schemas).
        qml_enums <- .extract_qml_enum_values(qml_text)
        if (length(qml_enums) > 0L && inherits(spec$options, "jasp_options_schema")) {
          alias_to_choices <- list()
          collect_enums <- function(sch) {
            for (fname in names(sch$fields)) {
              fld <- sch$fields[[fname]]
              if (identical(fld$kind, "enum") && length(fld$choices) > 0L) {
                keys <- unique(c(fname, .to_camel_case(fname), fld$alias))
                keys <- keys[!is.null(keys) & nzchar(keys)]
                for (k in keys) {
                  alias_to_choices[[k]] <<- unique(c(alias_to_choices[[k]], fld$choices))
                }
              }
              if (!is.null(fld$item_schema) && inherits(fld$item_schema, "jasp_options_schema")) {
                collect_enums(fld$item_schema)
              }
            }
          }
          collect_enums(spec$options)
          for (ctrl_nm in names(qml_enums)) {
            choices <- alias_to_choices[[ctrl_nm]]
            if (!is.null(choices) && length(choices) > 0L) {
              bad_vals <- setdiff(qml_enums[[ctrl_nm]], choices)
              if (length(bad_vals) > 0L) {
                warnings <- c(warnings, sprintf(
                  "%s.qml control '%s' emits value(s) [%s] not accepted by opt_enum choices [%s]",
                  aname, ctrl_nm, paste(bad_vals, collapse = ", "), paste(choices, collapse = ", ")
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
