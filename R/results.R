# Declarative `neo-v2` results schema, `jasp_report()` builder, strict IEEE 754 JSON hygiene,
# lazy Vega-Lite Arrow IPC sidecar externalization, and declarative data output staging.

ARROW_SIDECAR_MIN_ROWS <- 3000L

.arrow_sidecar_threshold <- function() {
  raw <- Sys.getenv("JASP_PLOT_ARROW_MIN_ROWS", "")
  if (nzchar(raw)) {
    v <- suppressWarnings(as.integer(raw))
    if (!is.na(v) && v >= 0L) return(v)
  }
  ARROW_SIDECAR_MIN_ROWS
}

.safe_file_token <- function(x, fallback = "item", max_len = 40L) {
  clean <- gsub("[^A-Za-z0-9_\\-]+", "_", as.character(x))
  clean <- gsub("^_+|_+$", "", clean)
  if (!nzchar(clean)) fallback else substr(clean, 1L, max_len)
}

# Normalize IEEE special floats (NaN/Inf/-Inf -> sentinel strings), temporal values, and scalar NA -> NULL.
.normalize_cell <- function(val) {
  if (is.null(val)) return(NULL)
  if (is.factor(val)) val <- as.character(val)
  if (inherits(val, "POSIXct") && length(val) == 1L) {
    if (is.na(val)) return(NULL)
    return(format(val, "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
  }
  if (inherits(val, "Date") && length(val) == 1L) {
    if (is.na(val)) return(NULL)
    return(format(val, "%Y-%m-%d"))
  }
  if (inherits(val, "hms") && length(val) == 1L) {
    if (is.na(val)) return(NULL)
    return(as.character(val))
  }
  if (inherits(val, "difftime") && length(val) == 1L) {
    if (is.na(val)) return(NULL)
    return(as.numeric(val, units = "secs") * 1e6)
  }
  if (is.numeric(val) && length(val) == 1L) {
    if (is.nan(val)) return("NaN")
    if (is.na(val)) return(NULL)
    if (is.infinite(val)) return(if (val > 0) "Inf" else "-Inf")
    return(val)
  }
  if (is.atomic(val) && length(val) == 1L) {
    if (is.na(val)) return(NULL)
    return(val)
  }
  val
}

.sanitize_json_tree <- function(obj) {
  if (is.null(obj)) return(NULL)
  is_asis <- inherits(obj, "AsIs")
  if (is.factor(obj)) obj <- as.character(obj)

  if (is.atomic(obj) && !is.list(obj)) {
    if (length(obj) == 0L) return(if (is_asis) I(list()) else list())
    if (length(obj) == 1L) {
      v <- .normalize_cell(obj)
      return(if (is_asis) I(if (is.null(v)) list(NULL) else list(v)) else v)
    }
    # Multi-element atomic vector: if numeric has NaN/Inf, convert elementwise into JSON-safe list
    if (is.double(obj) && (any(is.nan(obj)) || any(is.infinite(obj)))) {
      out <- lapply(seq_along(obj), function(i) .normalize_cell(obj[i]))
      return(I(out))
    }
    return(if (is_asis) I(as.list(obj)) else obj)
  }

  if (is.data.frame(obj)) {
    return(.sanitize_df_for_json(obj))
  }

  if (is.list(obj)) {
    nms <- names(obj)
    out <- vector("list", length(obj))
    if (!is.null(nms)) names(out) <- nms
    for (i in seq_along(obj)) {
      v <- .sanitize_json_tree(obj[[i]])
      if (is.null(v)) {
        out[i] <- list(NULL)
      } else {
        out[[i]] <- v
      }
    }
    return(if (is_asis) I(out) else out)
  }
  obj
}

.sanitize_json_object <- function(obj, arg_name = "data") {
  if (is.null(obj)) return(NULL)
  if (!is.list(obj) || is.data.frame(obj)) {
    stop(sprintf("`%s` must be a named list (or NULL).", arg_name), call. = FALSE)
  }
  if (length(obj) == 0L) {
    return(structure(list(), names = character(0)))
  }
  nms <- names(obj)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop(sprintf("`%s` must be a named list.", arg_name), call. = FALSE)
  }
  .sanitize_json_tree(obj)
}

.sanitize_df_for_json <- function(df) {
  n <- nrow(df)
  if (n == 0L) return(I(list()))
  cols <- names(df)
  out <- vector("list", length(cols))
  names(out) <- cols
  for (i in seq_along(cols)) {
    col <- df[[i]]
    if (is.factor(col)) col <- as.character(col)
    if (is.double(col) && (any(is.nan(col)) || any(is.infinite(col)))) {
      # Mixed numeric + IEEE sentinel strings require per-row list representation
      return(.df_to_records(df))
    }
    out[[i]] <- col
  }
  structure(out, class = "data.frame", row.names = .set_row_names(n))
}

.df_to_records <- function(df) {
  n <- nrow(df)
  if (n == 0L) return(I(list()))
  cols <- names(df)
  col_lists <- lapply(cols, function(cn) {
    col <- df[[cn]]
    if (is.factor(col)) as.character(col) else col
  })
  names(col_lists) <- cols
  recs <- vector("list", n)
  for (r in seq_len(n)) {
    row_obj <- vector("list", length(cols))
    names(row_obj) <- cols
    for (c_idx in seq_along(cols)) {
      col_c <- col_lists[[c_idx]]
      elem <- if (is.list(col_c)) col_c[[r]] else col_c[r]
      v <- .normalize_cell(elem)
      if (is.null(v)) row_obj[c_idx] <- list(NULL) else row_obj[[c_idx]] <- v
    }
    recs[[r]] <- row_obj
  }
  I(recs)
}

#' Sanitize a numeric table cell (scalar or vector) with explicit `NaN` / `±Inf` controls.
#'
#' For scalar or empty inputs (`NULL`, length 0, length 1): converts `NULL`, empty,
#' non-`NaN` `NA`, and disallowed `NaN`/`±Inf` to `NULL` (blank JSON cell), while
#' preserving allowed `NaN` and `±Inf` so `report$table()` / `.normalize_cell()` emits
#' `"NaN"`, `"Inf"`, and `"-Inf"`.
#' For multi-element vectors (`length(x) > 1L`): returns a `double` vector of the same
#' length where disallowed `NaN`/`±Inf` are converted to non-`NaN` `NA_real_` (which
#' `jasp_df_to_rows()` and `report$table(rows = df)` render as `NULL` blank cells).
#' @export
jasp_cell_num <- function(x, allow_nan = TRUE, allow_inf = TRUE) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  if (is.list(x)) {
    if (length(x) == 1L) {
      return(jasp_cell_num(x[[1L]], allow_nan = allow_nan, allow_inf = allow_inf))
    }
    v <- vapply(x, function(el) {
      if (is.null(el) || length(el) == 0L) return(NA_real_)
      num <- jasp_to_numeric(el)
      if (length(num) == 0L) NA_real_ else as.double(num[1L])
    }, double(1L), USE.NAMES = FALSE)
  } else {
    v <- as.double(jasp_to_numeric(x))
  }

  if (length(v) == 0L) return(NULL)
  if (length(v) == 1L) {
    if (is.nan(v)) return(if (isTRUE(allow_nan)) NaN else NULL)
    if (is.na(v)) return(NULL)
    if (is.infinite(v)) return(if (isTRUE(allow_inf)) v else NULL)
    return(v)
  }

  if (!isTRUE(allow_nan)) {
    v[is.nan(v)] <- NA_real_
  }
  if (!isTRUE(allow_inf)) {
    v[is.infinite(v)] <- NA_real_
  }
  v
}

#' Sanitize an integer table cell (scalar or vector) to a finite rounded integer or `NULL`.
#'
#' Scalar/empty inputs return an `integer(1L)` or `NULL` (on `NULL`, empty, `NA`, `NaN`,
#' `±Inf`, non-numeric text, or 32-bit integer overflow). Multi-element vectors return an
#' `integer` vector with `NA_integer_` for non-finite/out-of-range entries.
#' @export
jasp_cell_int <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NULL)
  if (is.list(x)) {
    if (length(x) == 1L) return(jasp_cell_int(x[[1L]]))
    v <- vapply(x, function(el) {
      if (is.null(el) || length(el) == 0L) return(NA_real_)
      num <- jasp_to_numeric(el)
      if (length(num) == 0L) NA_real_ else as.double(num[1L])
    }, double(1L), USE.NAMES = FALSE)
  } else {
    v <- as.double(jasp_to_numeric(x))
  }

  if (length(v) == 0L) return(NULL)
  if (length(v) == 1L) {
    if (is.na(v) || !is.finite(v)) return(NULL)
    r <- round(v)
    if (abs(r) > .Machine$integer.max) return(NULL)
    return(as.integer(r))
  }

  out <- rep.int(NA_integer_, length(v))
  ok <- !is.na(v) & is.finite(v)
  if (any(ok)) {
    r <- round(v[ok])
    in_range <- abs(r) <= .Machine$integer.max
    idx_ok <- which(ok)[in_range]
    if (length(idx_ok) > 0L) {
      out[idx_ok] <- as.integer(r[in_range])
    }
  }
  out
}

#' Sanitize a string table cell to a clean scalar character string or `default`.
#'
#' Returns `default` on `NULL`, empty inputs, `NA`/`NaN`, empty string `""`, or
#' whitespace-only strings. Preserves factor labels via `as.character()`.
#' @export
jasp_cell_str <- function(x, default = NULL) {
  if (is.null(x) || length(x) == 0L) return(default)
  if (is.list(x)) {
    return(jasp_cell_str(x[[1L]], default = default))
  }
  val <- x[1L]
  if (is.factor(val)) val <- as.character(val)
  if (is.na(val)) return(default)
  s <- as.character(val)[1L]
  if (is.na(s) || !nzchar(trimws(s))) return(default)
  s
}

#' Convert a `data.frame` into a clean list of table row records matching `report$table()`.
#'
#' Applies `.normalize_cell()` elementwise (converting `NA` to `NULL`, `NaN`/`±Inf` to
#' IEEE sentinel strings, factors to strings, and temporal columns to ISO-8601) and wraps
#' the row list in `I()` for guaranteed JSON array serialization.
#' @export
jasp_df_to_rows <- function(df) {
  if (is.null(df)) return(I(list()))
  if (!is.data.frame(df)) {
    stop("jasp_df_to_rows: `df` must be a data.frame (or NULL).", call. = FALSE)
  }
  .df_to_records(df)
}

#' Serialize any JASP `ResultDocument` or wire envelope to strict RFC 8259 JSON
#' (no raw IEEE NaN/Infinity tokens, full float64 precision, guaranteed JSON arrays via `I()`).
#' @export
jasp_to_json <- function(obj) {
  clean <- .sanitize_json_tree(obj)
  as.character(jsonlite::toJSON(
    clean,
    dataframe  = "rows",
    auto_unbox = TRUE,
    null       = "null",
    na         = "null",
    digits     = NA
  ))
}

# ── Lazy Vega-Lite data.frame -> Arrow IPC sidecar externalizer ───────────────

.write_plot_arrow_sidecar <- function(df, output_dir, prefix) {
  # Normalize factors to plain utf8 strings so Vega-Lite + @uwdata/flechette read cleanly
  norm_cols <- lapply(names(df), function(cn) {
    col <- df[[cn]]
    if (is.factor(col)) as.character(col) else col
  })
  names(norm_cols) <- names(df)
  df_clean <- as.data.frame(norm_cols, stringsAsFactors = FALSE, check.names = FALSE)

  sink <- arrow::BufferOutputStream$create()
  arrow::write_feather(df_clean, sink, compression = "uncompressed")
  raw_bytes <- as.raw(sink$finish()$data())
  digest <- substr(jasp_blake3(raw_bytes), 1L, 12L)
  safe_prefix <- .safe_file_token(prefix, fallback = "plot", max_len = 40L)
  fname <- sprintf("plotdata_%s_%s.arrow", safe_prefix, digest)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  dst <- file.path(output_dir, fname)
  if (!file.exists(dst)) {
    tmp <- file.path(output_dir, sprintf(".%s.%d.tmp", fname, Sys.getpid()))
    writeBin(raw_bytes, tmp)
    file.rename(tmp, dst)
  }
  fname
}

.write_data_arrow_sidecar <- function(df, output_dir, node_id) {
  if (inherits(df, "Table") || inherits(df, "RecordBatch")) {
    tbl <- df
  } else if (is.data.frame(df)) {
    tbl <- df
  } else {
    stop("report$data(): `df` must be a data.frame or Arrow Table.", call. = FALSE)
  }
  sink <- arrow::BufferOutputStream$create()
  arrow::write_feather(tbl, sink, compression = "lz4")
  raw_bytes <- as.raw(sink$finish()$data())
  digest <- substr(jasp_blake3(raw_bytes), 1L, 12L)
  safe_prefix <- .safe_file_token(jasp_slug_id(node_id), fallback = "data", max_len = 40L)
  fname <- sprintf("data_%s_%s.arrow", safe_prefix, digest)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  dst <- file.path(output_dir, fname)
  if (!file.exists(dst)) {
    tmp <- file.path(output_dir, sprintf(".%s.%d.tmp", fname, Sys.getpid()))
    writeBin(raw_bytes, tmp)
    file.rename(tmp, dst)
  }
  fname
}

.externalize_vl_spec <- function(spec, plot_id, output_dir = NULL, min_rows = .arrow_sidecar_threshold()) {
  # Accept jasp_vl_spec, vegawidget vegaspec, or plain Vega-Lite list
  if (inherits(spec, "jasp_vl_spec")) {
    raw_spec <- unclass(spec)
  } else if (is.list(spec)) {
    raw_spec <- unclass(spec)
  } else {
    stop("report$plot() expects a jasp_vl_spec or Vega-Lite list.", call. = FALSE)
  }

  state <- new.env(parent = emptyenv())
  state$total_rows <- 0L
  state$has_row_id <- FALSE
  state$layer_idx  <- 0L

  visit <- function(node) {
    if (!is.list(node)) return(node)
    if (inherits(node, "jasp_vl_spec")) node <- unclass(node)

    # Check lazy `data` field (either raw data.frame or list(values = data.frame))
    d <- node$data
    df <- NULL
    if (is.data.frame(d)) {
      df <- d
    } else if (is.list(d) && is.data.frame(d$values)) {
      df <- d$values
    }
    if (!is.null(df)) {
      nr <- nrow(df)
      state$total_rows <- state$total_rows + nr
      if ("_row_id" %in% names(df)) state$has_row_id <- TRUE
      if (!is.null(output_dir) && nzchar(output_dir) && nr > min_rows) {
        fname <- .write_plot_arrow_sidecar(df, output_dir, paste0(plot_id, "_", state$layer_idx))
        state$layer_idx <- state$layer_idx + 1L
        node$data <- list(url = fname, format = list(type = "arrow"))
      } else {
        node$data <- list(values = .sanitize_df_for_json(df))
      }
    } else if (is.list(d) && is.list(d$values) && length(d$values) > 0L) {
      # Inline pre-converted records list
      state$total_rows <- state$total_rows + length(d$values)
      first_rec <- d$values[[1L]]
      if (is.list(first_rec) && !is.null(first_rec[["_row_id"]])) state$has_row_id <- TRUE
      node$data$values <- I(d$values)
    }

    # Walk child view containers preserving I() JSON array wrapping
    for (k in c("layer", "hconcat", "vconcat", "concat")) {
      if (!is.null(node[[k]]) && is.list(node[[k]])) {
        node[[k]] <- I(lapply(unclass(node[[k]]), visit))
      }
    }
    if (!is.null(node$spec) && is.list(node$spec)) {
      node$spec <- visit(node$spec)
    }
    if (!is.null(node$params) && is.list(node$params)) {
      node$params <- I(lapply(unclass(node$params), function(p) {
        if (is.list(p) && is.list(p$select) && !is.null(p$select$fields)) {
          p$select$fields <- I(as.list(as.character(unlist(p$select$fields, use.names = FALSE))))
        }
        p
      }))
    }
    node
  }

  out_spec <- visit(raw_spec)
  list(
    spec       = out_spec,
    row_count  = if (state$total_rows > 0L) state$total_rows else NULL,
    selectable = if (state$total_rows > 0L) state$has_row_id else NULL
  )
}

# ── Declarative data outputs Arrow IPC staging helpers ────────────────────────

.normalize_r_vec_to_arrow <- function(values) {
  inferred_levels <- NULL
  inferred_measure <- NULL
  inferred_data_type <- NULL
  inferred_decimal_scale <- NULL
  inferred_timezone <- NULL

  if (inherits(values, "Array") || inherits(values, "ChunkedArray")) {
    arr <- if (inherits(values, "ChunkedArray")) arrow::as_arrow_array(values) else values
    t_str <- arr$type$ToString()
    if (startsWith(t_str, "dictionary")) {
      v <- arr$as_vector()
      if (is.factor(v)) {
        inferred_levels <- levels(v)
        inferred_measure <- if (is.ordered(v)) "ordinal" else "nominal"
      } else {
        inferred_measure <- "nominal"
      }
      inferred_data_type <- "dictionary"
      arr <- arr$cast(arrow::utf8())
    } else if (t_str %in% c("large_string", "string_view", "string", "utf8")) {
      if (t_str %in% c("large_string", "string_view")) arr <- arr$cast(arrow::utf8())
      inferred_measure <- "nominal"
      inferred_data_type <- NULL
    } else if (t_str == "null") {
      arr <- arrow::Array$create(rep(NA_real_, length(arr)), type = arrow::float64())
      inferred_measure <- "scale"
      inferred_data_type <- "float64"
    } else if (grepl("^decimal(128|256)?\\(", t_str)) {
      cls <- .classify_arrow_type_r(arr$type)
      inferred_measure <- "scale"
      inferred_data_type <- "decimal128"
      inferred_decimal_scale <- cls$decimal_scale
    } else if (grepl("^date(32|64)", t_str)) {
      inferred_measure <- "scale"
      inferred_data_type <- "date32"
    } else if (grepl("^timestamp\\[", t_str)) {
      cls <- .classify_arrow_type_r(arr$type)
      inferred_measure <- "scale"
      inferred_data_type <- "timestamp"
      inferred_timezone <- cls$arrow_tz
    } else if (grepl("^time(32|64)", t_str)) {
      inferred_measure <- "ordinal"
      inferred_data_type <- "time64"
    } else if (grepl("^duration\\[", t_str)) {
      inferred_measure <- "scale"
      inferred_data_type <- "duration"
    } else if (identical(t_str, "bool")) {
      inferred_measure <- "nominal"
      inferred_data_type <- "boolean"
    } else if (grepl("^u?int(8|16|32|64)$", t_str)) {
      inferred_measure <- "scale"
      inferred_data_type <- "int64"
    } else if (t_str %in% c("double", "float", "halffloat")) {
      inferred_measure <- "scale"
      inferred_data_type <- "float64"
    } else {
      inferred_measure <- "nominal"
      inferred_data_type <- NULL
    }
    return(list(
      array         = arr,
      levels        = inferred_levels,
      measure       = inferred_measure,
      data_type     = inferred_data_type,
      decimal_scale = inferred_decimal_scale,
      timezone      = inferred_timezone
    ))
  }

  if (inherits(values, "POSIXlt")) values <- as.POSIXct(values)
  if (inherits(values, "Date")) {
    arr <- arrow::Array$create(values, type = arrow::date32())
    return(list(array = arr, levels = NULL, measure = "scale", data_type = "date32",
                decimal_scale = NULL, timezone = NULL))
  }
  if (inherits(values, "POSIXct")) {
    tz <- attr(values, "tzone")
    tz <- if (is.character(tz) && length(tz) >= 1L && !is.na(tz[1L]) && nzchar(tz[1L])) tz[1L] else ""
    dt <- if (nzchar(tz)) arrow::timestamp("us", timezone = tz) else arrow::timestamp("us")
    arr <- arrow::Array$create(values, type = dt)
    return(list(array = arr, levels = NULL, measure = "scale", data_type = "timestamp",
                decimal_scale = NULL, timezone = if (nzchar(tz)) tz else NULL))
  }
  if (inherits(values, "hms")) {
    arr <- arrow::Array$create(values, type = arrow::time64("us"))
    return(list(array = arr, levels = NULL, measure = "ordinal", data_type = "time64",
                decimal_scale = NULL, timezone = NULL))
  }
  if (inherits(values, "difftime")) {
    secs <- as.difftime(as.numeric(values, units = "secs"), units = "secs")
    arr <- arrow::Array$create(secs, type = arrow::duration("us"))
    return(list(array = arr, levels = NULL, measure = "scale", data_type = "duration",
                decimal_scale = NULL, timezone = NULL))
  }
  if (inherits(values, "integer64")) {
    arr <- arrow::Array$create(values, type = arrow::int64())
    return(list(array = arr, levels = NULL, measure = "scale", data_type = "int64",
                decimal_scale = NULL, timezone = NULL))
  }
  if (is.factor(values)) {
    inferred_levels <- levels(values)
    inferred_measure <- if (is.ordered(values)) "ordinal" else "nominal"
    arr <- arrow::Array$create(as.character(values), type = arrow::utf8())
    return(list(array = arr, levels = inferred_levels, measure = inferred_measure,
                data_type = "dictionary", decimal_scale = NULL, timezone = NULL))
  }
  if (is.character(values)) {
    arr <- arrow::Array$create(values, type = arrow::utf8())
    return(list(array = arr, levels = NULL, measure = "nominal", data_type = NULL,
                decimal_scale = NULL, timezone = NULL))
  }
  if (is.integer(values)) {
    arr <- arrow::Array$create(values, type = arrow::int64())
    return(list(array = arr, levels = NULL, measure = "scale", data_type = "int64",
                decimal_scale = NULL, timezone = NULL))
  }
  if (is.numeric(values)) {
    arr <- arrow::Array$create(as.double(values), type = arrow::float64())
    return(list(array = arr, levels = NULL, measure = "scale", data_type = "float64",
                decimal_scale = NULL, timezone = NULL))
  }
  if (is.logical(values)) {
    if (all(is.na(values))) {
      arr <- arrow::Array$create(rep(NA_real_, length(values)), type = arrow::float64())
      return(list(array = arr, levels = NULL, measure = "scale", data_type = "float64",
                  decimal_scale = NULL, timezone = NULL))
    }
    arr <- arrow::Array$create(values, type = arrow::boolean())
    return(list(array = arr, levels = NULL, measure = "nominal", data_type = "boolean",
                decimal_scale = NULL, timezone = NULL))
  }
  arr <- arrow::Array$create(as.character(values), type = arrow::utf8())
  list(array = arr, levels = NULL, measure = "nominal", data_type = NULL,
       decimal_scale = NULL, timezone = NULL)
}

.normalize_column_format <- function(fmt = NULL, decimal_scale = NULL, timezone = NULL) {
  f <- if (is.list(fmt)) fmt else list()
  out <- list()

  ds <- .norm_int(f[["decimal_scale"]] %||% decimal_scale)
  if (!is.null(ds)) out$decimal_scale <- ds

  sem_raw <- f[["semantic"]]
  if (is.character(sem_raw) && length(sem_raw) == 1L && !is.na(sem_raw)) {
    sem_v <- tolower(trimws(sem_raw))
    if (sem_v %in% c("general", .VALID_SEMANTICS)) {
      out$semantic <- sem_v
    }
  }

  cc <- .norm_nonempty_str(f[["currency_code"]] %||% f[["currencyCode"]])
  if (!is.null(cc)) out$currency_code <- toupper(cc)

  tz <- .norm_nonempty_str(f[["timezone"]] %||% timezone)
  if (!is.null(tz)) out$timezone <- tz

  dec <- .norm_nonneg_int(f[["decimals"]])
  if (!is.null(dec)) out$decimals <- dec

  du <- .norm_nonempty_str(f[["duration_unit"]] %||% f[["durationUnit"]])
  if (!is.null(du)) out$duration_unit <- tolower(du)

  ul <- .norm_nonempty_str(f[["unit_label"]] %||% f[["unitLabel"]] %||% f[["unit"]])
  if (!is.null(ul)) out$unit_label <- ul

  df <- .norm_nonempty_str(f[["date_format"]] %||% f[["dateFormat"]])
  if (!is.null(df)) out$date_format <- df

  if (length(out) == 0L) NULL else out
}

.build_column_descriptor <- function(display_name, measure, staging_dir,
                                     name = NULL, data_type = NULL, format = NULL,
                                     levels = NULL, labels = NULL,
                                     description = NULL, empty_values = NULL) {
  measure <- tolower(trimws(as.character(measure)[1L]))
  if (!(measure %in% .VALID_MEASURES)) {
    stop(sprintf("Invalid column_type '%s'; expected 'scale', 'ordinal', or 'nominal'", measure),
         call. = FALSE)
  }

  desc <- list()
  if (!is.null(name) && nzchar(as.character(name)[1L])) {
    desc$name <- as.character(name)[1L]
  }
  desc$display_name <- as.character(display_name)[1L]
  desc$measure <- measure

  if (!is.null(data_type)) {
    dt <- tolower(trimws(as.character(data_type)[1L]))
    if (!(dt %in% .VALID_TABLE_DATA_TYPES)) {
      stop(sprintf("Invalid data_type '%s'; expected one of: %s",
                   dt, paste(.VALID_TABLE_DATA_TYPES, collapse = ", ")),
           call. = FALSE)
    }
    desc$data_type <- dt
  }

  if (!is.null(format) && length(format) > 0L) {
    desc$format <- format
  }

  if (!is.null(levels)) {
    stored <- .store_column_levels(staging_dir, levels)
    if (!is.null(stored[["levels"]])) {
      desc$levels <- stored[["levels"]]
    } else if (!is.null(stored[["levels_blob"]])) {
      desc$levels_blob <- stored[["levels_blob"]]
    }
  }

  if (!is.null(labels) && length(labels) > 0L) {
    lab_list <- as.list(labels)
    lab_nms <- names(lab_list)
    if (!is.null(lab_nms)) {
      clean_labs <- list()
      for (k in lab_nms) {
        if (!nzchar(k)) next
        v <- lab_list[[k]]
        if (!is.null(v) && !is.na(v) && nzchar(as.character(v)[1L])) {
          clean_labs[[k]] <- as.character(v)[1L]
        }
      }
      if (length(clean_labs) > 0L) {
        desc$labels <- clean_labs
      }
    }
  }

  if (!is.null(description) && nzchar(as.character(description)[1L])) {
    desc$description <- as.character(description)[1L]
  }

  if (!is.null(empty_values) && length(empty_values) > 0L) {
    ev <- as.character(unlist(empty_values, use.names = FALSE))
    ev <- ev[!is.na(ev) & nzchar(ev)]
    if (length(ev) > 0L) {
      desc$empty_values <- I(as.list(ev))
    }
  }

  desc
}

.write_staging_arrow_ipc <- function(tbl, output_dir, rel_path) {
  sink <- arrow::BufferOutputStream$create()
  arrow::write_feather(tbl, sink, compression = "lz4")
  raw_bytes <- as.raw(sink$finish()$data())

  dst <- file.path(output_dir, rel_path)
  dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
  tmp <- file.path(dirname(dst), sprintf(".%s.%d.tmp", basename(dst), Sys.getpid()))
  writeBin(raw_bytes, tmp)
  file.rename(tmp, dst)
  raw_bytes
}

# ── Table column, formatSpec & footnote constructors ──────────────────────────

.VALID_FORMAT_KINDS <- c(
  "general", "currency", "percent", "fixed", "scientific",
  "unit", "date", "datetime", "time", "duration", "boolean"
)

.VALID_DURATION_UNITS <- c("auto", "ms", "s", "min", "h", "d")

.ISO_4217_SYMBOLS <- c(
  AED = "\u062f.\u0625", AFN = "\u060b", ALL = "L", AMD = "\u058f",
  ARS = "$", AUD = "A$", AZN = "\u20bc", BAM = "KM", BDT = "\u09f3",
  BGN = "\u043b\u0432", BHD = ".\u062f.\u0628", BOB = "Bs.", BRL = "R$",
  CAD = "CA$", CHF = "CHF", CLP = "$", CNY = "\u00a5", COP = "$",
  CRC = "\u20a1", CZK = "K\u010d", DKK = "kr", DOP = "RD$",
  DZD = "\u062f.\u062c", EGP = "E\u00a3", ETB = "Br", EUR = "\u20ac",
  GBP = "\u00a3", GEL = "\u20be", GHS = "\u20b5", GTQ = "Q",
  HKD = "HK$", HUF = "Ft", IDR = "Rp", ILS = "\u20aa", INR = "\u20b9",
  IQD = "\u0639.\u062f", IRR = "\ufdfc", ISK = "kr", JMD = "J$",
  JOD = "JD", JPY = "\u00a5", KES = "KSh", KRW = "\u20a9",
  KWD = "\u062f.\u0643", KZT = "\u20b8", LBP = "L\u00a3", LKR = "Rs",
  MAD = "\u062f.\u0645.", MDL = "L", MKD = "\u0434\u0435\u043d", MMK = "K",
  MNT = "\u20ae", MXN = "MX$", MYR = "RM", NGN = "\u20a6", NOK = "kr",
  NPR = "\u0930\u0942", NZD = "NZ$", OMR = "\u0631.\u0639.", PAB = "B/.",
  PEN = "S/", PHP = "\u20b1", PKR = "\u20a8", PLN = "z\u0142",
  PYG = "\u20b2", QAR = "\u0631.\u0642", RON = "lei", RSD = "\u0434\u0438\u043d.",
  RUB = "\u20bd", SAR = "\ufdfc", SEK = "kr", SGD = "S$", THB = "\u0e3f",
  TND = "\u062f.\u062a", TRY = "\u20ba", TWD = "NT$", TZS = "TSh",
  UAH = "\u20b4", UGX = "USh", USD = "$", UYU = "$U", UZS = "so'm",
  VND = "\u20ab", XAF = "FCFA", XOF = "CFA", ZAR = "R"
)

.normalize_format_spec <- function(format_spec) {
  if (is.null(format_spec)) return(NULL)
  if (!is.list(format_spec)) {
    stop("format_spec must be a named list or NULL", call. = FALSE)
  }
  kind <- format_spec$kind
  if (!is.character(kind) || length(kind) != 1L || !(kind %in% .VALID_FORMAT_KINDS)) {
    stop(sprintf("Invalid format_spec$kind '%s'; expected one of: %s",
                 as.character(kind %||% ""), paste(.VALID_FORMAT_KINDS, collapse = ", ")),
         call. = FALSE)
  }
  out <- list(kind = kind)
  cc <- format_spec$currencyCode %||% format_spec$currency_code
  if (!is.null(cc) && nzchar(as.character(cc)[1L])) out$currencyCode <- toupper(trimws(as.character(cc)[1L]))
  cs <- format_spec$currencySymbol %||% format_spec$currency_symbol
  if (!is.null(cs) && nzchar(as.character(cs)[1L])) out$currencySymbol <- as.character(cs)[1L]
  tz <- format_spec$timezone
  if (!is.null(tz) && nzchar(as.character(tz)[1L])) out$timezone <- trimws(as.character(tz)[1L])
  dec <- format_spec$decimals
  if (!is.null(dec) && !is.na(dec)) out$decimals <- as.integer(dec)[1L]
  du <- format_spec$durationUnit %||% format_spec$duration_unit
  if (!is.null(du) && nzchar(as.character(du)[1L])) {
    du_str <- tolower(trimws(as.character(du)[1L]))
    if (du_str %in% .VALID_DURATION_UNITS) out$durationUnit <- du_str
  }
  ul <- format_spec$unitLabel %||% format_spec$unit_label
  if (!is.null(ul) && nzchar(as.character(ul)[1L])) out$unitLabel <- trimws(as.character(ul)[1L])
  df <- format_spec$dateFormat %||% format_spec$date_format
  if (!is.null(df) && nzchar(as.character(df)[1L])) out$dateFormat <- trimws(as.character(df)[1L])
  out
}

#' Derive a `neo-v2` `ColumnFormatSpec` list from a `data$column_meta(col)` list
#' (or `NULL` for plain unformatted columns).
#' @export
jasp_format_spec_from_meta <- function(meta) {
  if (is.null(meta) || !is.list(meta)) return(NULL)
  sem <- meta$semantic
  dec <- meta$decimals

  if (identical(sem, "currency")) {
    cc <- if (!is.null(meta$currency_code) && nzchar(meta$currency_code)) toupper(trimws(meta$currency_code)) else NULL
    sym <- if (!is.null(cc) && cc %in% names(.ISO_4217_SYMBOLS)) unname(.ISO_4217_SYMBOLS[[cc]]) else NULL
    return(.normalize_format_spec(list(
      kind = "currency", currencyCode = cc, currencySymbol = sym, decimals = dec
    )))
  }
  if (identical(sem, "percent")) {
    return(.normalize_format_spec(list(kind = "percent", decimals = dec)))
  }
  if (identical(sem, "fixed")) {
    return(.normalize_format_spec(list(kind = "fixed", decimals = dec)))
  }
  if (identical(sem, "scientific")) {
    return(.normalize_format_spec(list(kind = "scientific", decimals = dec)))
  }
  if (identical(sem, "unit")) {
    return(.normalize_format_spec(list(kind = "unit", unitLabel = meta$unit_label, decimals = dec)))
  }

  dt <- meta$data_type
  if (identical(dt, "date")) {
    return(.normalize_format_spec(list(kind = "date", dateFormat = meta$date_format)))
  }
  if (identical(dt, "datetime")) {
    return(.normalize_format_spec(list(kind = "datetime", timezone = meta$timezone, dateFormat = meta$date_format)))
  }
  if (identical(dt, "time")) {
    return(.normalize_format_spec(list(kind = "time", dateFormat = meta$date_format)))
  }
  if (identical(dt, "duration")) {
    return(.normalize_format_spec(list(kind = "duration", durationUnit = meta$duration_unit, decimals = dec)))
  }
  if (identical(dt, "boolean")) {
    return(.normalize_format_spec(list(kind = "boolean")))
  }
  if (!is.null(dec) && !is.na(dec)) {
    return(.normalize_format_spec(list(kind = "fixed", decimals = dec)))
  }
  NULL
}

#' Declare a `TableColumn` for `report$table()`.
#' @export
jasp_col <- function(key, label, type = c("number", "string", "int", "pvalue", "percent", "boolean"),
                     overtitle = NULL, combine_above = FALSE, symbol = NULL,
                     format_spec = NULL) {
  type <- match.arg(type)
  col <- list(key = as.character(key)[1L], label = as.character(label)[1L], type = type)
  if (!is.null(overtitle)) col$overtitle <- as.character(overtitle)[1L]
  if (isTRUE(combine_above)) col$combineAbove <- TRUE
  if (!is.null(symbol)) col$symbol <- as.character(symbol)[1L]
  if (!is.null(format_spec)) col$formatSpec <- .normalize_format_spec(format_spec)
  col
}

#' Alias for `jasp_col()` declaring a `TableColumn` for `report$table()`.
#' @export
jasp_column <- jasp_col

#' Declare a `Footnote` for `report$table()`.
#' @export
jasp_footnote <- function(id, text, target = "table", row = NULL, col = NULL) {
  tgt <- if (!is.null(row) || !is.null(col)) {
    t <- list()
    if (!is.null(row)) t$row <- as.integer(row)
    if (!is.null(col)) t$col <- as.character(col)[1L]
    t
  } else {
    target
  }
  list(id = as.character(id)[1L], text = as.character(text)[1L], target = tgt)
}

#' Normalize plain strings, character vectors, or mixed lists of strings and `jasp_footnote()`
#' objects into a clean list of D11-safe `jasp_footnote` objects (dropping `NULL`, `NA`, and
#' empty/whitespace-only entries). Returns `NULL` when empty.
#' @export
jasp_make_footnotes <- function(texts, prefix = "fn") {
  if (is.null(texts) || length(texts) == 0L) return(NULL)
  pref <- as.character(prefix)[1L]
  if (is.na(pref) || !nzchar(pref)) pref <- "fn"

  # Support a single jasp_footnote() object passed directly
  if (is.list(texts) && !is.null(names(texts)) && all(c("id", "text") %in% names(texts))) {
    texts <- list(texts)
  }

  items <- if (is.list(texts)) texts else as.list(texts)
  out <- list()
  idx <- 0L

  add_text <- function(txt) {
    if (is.null(txt) || length(txt) == 0L) return(invisible(NULL))
    for (s in as.character(txt)) {
      if (is.na(s)) next
      trimmed <- trimws(s)
      if (!nzchar(trimmed)) next
      idx <<- idx + 1L
      out[[length(out) + 1L]] <<- jasp_footnote(
        id   = jasp_slug_id(paste0(pref, "_", idx)),
        text = trimmed
      )
    }
    invisible(NULL)
  }

  for (item in items) {
    if (is.null(item)) next
    if (is.list(item) && !is.null(names(item)) && ("text" %in% names(item))) {
      raw_txt <- item[["text"]]
      if (is.null(raw_txt) || length(raw_txt) == 0L || is.na(raw_txt[1L])) next
      txt_s <- trimws(as.character(raw_txt)[1L])
      if (!nzchar(txt_s)) next
      raw_id <- item[["id"]]
      fn_id <- if (!is.null(raw_id) && length(raw_id) > 0L && !is.na(raw_id[1L]) && nzchar(as.character(raw_id)[1L])) {
        jasp_slug_id(as.character(raw_id)[1L])
      } else {
        idx <- idx + 1L
        jasp_slug_id(paste0(pref, "_", idx))
      }
      tgt <- item[["target"]] %||% "table"
      out[[length(out) + 1L]] <- list(id = fn_id, text = txt_s, target = tgt)
    } else if (is.character(item)) {
      add_text(item)
    } else if (is.atomic(item)) {
      add_text(item)
    }
  }

  if (length(out) == 0L) return(NULL)
  out
}

# ── Ergonomic `jasp_report()` builder ─────────────────────────────────────────

#' Create a `neo-v2` Report builder with progressive streaming, `optional()` limits,
#' automatic Arrow plot sidecars, and declarative `output_column()` / `output_dataset()`.
#' @export
jasp_report <- function(output_dir = NULL) {
  rep <- new.env(parent = emptyenv())
  rep$.nodes <- list()
  rep$.index_by_id <- new.env(parent = emptyenv())
  rep$.diagnostics <- list()
  rep$.output_columns <- list()
  rep$.output_datasets <- list()
  rep$.default_output_dir <- if (!is.null(output_dir) && nzchar(output_dir)) {
    normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  } else {
    NULL
  }
  rep$.fallback_staging_dir <- NULL

  resolve_staging_dir <- function(output_dir = NULL) {
    if (!is.null(output_dir) && nzchar(output_dir)) return(output_dir)
    if (!is.null(rep$.default_output_dir)) return(rep$.default_output_dir)
    ctx <- jasp_current_context()
    if (!is.null(ctx)) {
      if (is.null(ctx$output_dir) || !nzchar(ctx$output_dir)) {
        td <- tempfile("jasp-staging-")
        dir.create(td, recursive = TRUE, showWarnings = FALSE)
        ctx$output_dir <- td
      }
      return(ctx$output_dir)
    }
    if (is.null(rep$.fallback_staging_dir)) {
      td <- tempfile("jasp-staging-")
      dir.create(td, recursive = TRUE, showWarnings = FALSE)
      rep$.fallback_staging_dir <- td
    }
    rep$.fallback_staging_dir
  }

  emit_partial <- function() {
    ctx <- jasp_current_context()
    if (is.null(ctx) || !is.function(ctx$on_partial_results)) return(invisible(NULL))
    now <- proc.time()[["elapsed"]]
    if ((now - ctx$last_partial_emit) >= ctx$partial_min_interval_s) {
      ctx$last_partial_emit <- now
      ctx$on_partial_results(rep$to_document(status = "running"))
    }
    invisible(NULL)
  }

  sanitize_node_ids <- function(node) {
    if (!is.list(node)) return(node)
    if (is.character(node$id) && length(node$id) == 1L && nzchar(node$id)) {
      node$id <- jasp_slug_id(node$id)
    }
    if (identical(node$type, "table") && is.list(node$footnotes) && length(node$footnotes) > 0L) {
      node$footnotes <- I(lapply(unclass(node$footnotes), function(fn) {
        if (is.list(fn) && is.character(fn$id) && length(fn$id) == 1L && nzchar(fn$id)) {
          fn$id <- jasp_slug_id(fn$id)
        }
        fn
      }))
    }
    if (identical(node$type, "section") && is.list(node$children) && length(node$children) > 0L) {
      node$children <- I(lapply(unclass(node$children), sanitize_node_ids))
    }
    node
  }

  upsert <- function(node, emit = TRUE) {
    node <- sanitize_node_ids(node)
    idx <- rep$.index_by_id[[node$id]]
    if (!is.null(idx)) {
      rep$.nodes[[idx]] <- node
    } else {
      next_i <- length(rep$.nodes) + 1L
      rep$.index_by_id[[node$id]] <- next_i
      rep$.nodes[[next_i]] <- node
    }
    if (isTRUE(emit)) emit_partial()
    invisible(node)
  }

  rep$pending <- function(id, title = NULL, node_type = c("plot", "table", "section", "text")) {
    node_type <- match.arg(node_type)
    node <- if (node_type == "table") {
      list(type = "table", id = id, title = title, status = "pending", columns = I(list()))
    } else if (node_type == "section") {
      list(type = "section", id = id, title = title, status = "pending", children = I(list()))
    } else if (node_type == "text") {
      list(type = "text", id = id, title = title, status = "pending", format = "markdown", content = "")
    } else {
      list(type = "plot", kind = "vega_lite", id = id, title = title, status = "pending",
           defaultWidth = 480L, defaultHeight = 320L, spec = structure(list(), names = character(0)))
    }
    upsert(node)
  }

  rep$table <- function(id, title, columns, rows = NULL, rows_ref = NULL, footnotes = NULL,
                        export = NULL) {
    norm_rows <- if (!is.null(rows)) {
      if (is.data.frame(rows)) {
        .df_to_records(rows)
      } else {
        I(lapply(unname(rows), function(r) {
          out <- lapply(r, .normalize_cell)
          out
        }))
      }
    } else {
      NULL
    }
    node <- list(
      type    = "table",
      id      = as.character(id)[1L],
      title   = as.character(title)[1L],
      status  = "complete",
      columns = I(unname(columns))
    )
    if (!is.null(norm_rows)) node$rows <- norm_rows
    if (!is.null(rows_ref)) node$rowsRef <- as.character(rows_ref)[1L]
    norm_footnotes <- jasp_make_footnotes(footnotes, prefix = paste0(jasp_slug_id(as.character(id)[1L]), "_fn"))
    if (!is.null(norm_footnotes) && length(norm_footnotes) > 0L) node$footnotes <- I(unname(norm_footnotes))
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$plot <- function(id, title, spec_or_chart, caption = NULL,
                       width = 480L, height = 320L, data_ref = NULL, output_dir = NULL,
                       export = NULL) {
    ctx <- jasp_current_context()
    eff_out <- output_dir %||% rep$.default_output_dir %||% (if (!is.null(ctx)) ctx$output_dir else NULL)
    clean_id <- jasp_slug_id(as.character(id)[1L])
    ext <- .externalize_vl_spec(spec_or_chart, plot_id = clean_id, output_dir = eff_out)
    node <- list(
      type          = "plot",
      kind          = "vega_lite",
      id            = clean_id,
      title         = as.character(title)[1L],
      status        = "complete",
      defaultWidth  = as.integer(width),
      defaultHeight = as.integer(height),
      spec          = ext$spec
    )
    if (!is.null(caption)) node$caption <- as.character(caption)[1L]
    if (!is.null(data_ref)) node$dataRef <- as.character(data_ref)[1L]
    if (!is.null(ext$row_count)) node$rowCount <- as.integer(ext$row_count)
    if (!is.null(ext$selectable)) node$selectable <- isTRUE(ext$selectable)
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$custom_plot <- function(id,
                              title,
                              asset = NULL,
                              recipe = NULL,
                              args = NULL,
                              data = NULL,
                              format = NULL,
                              resizable = NULL,
                              lock_aspect_ratio = NULL,
                              recipe_key = NULL,
                              editable = NULL,
                              caption = NULL,
                              width = 480L,
                              height = 320L,
                              dpi = NULL,
                              output_dir = NULL,
                              export = NULL) {
    clean_id <- jasp_slug_id(as.character(id)[1L])
    recipe_spec <- NULL
    resolved_fmt <- NULL
    resolved_asset <- asset
    resolved_dpi <- if (!is.null(dpi)) as.integer(dpi) else NULL
    resolved_key <- recipe_key

    if (!is.null(recipe)) {
      rec_def <- if (inherits(recipe, "jasp_plot_recipe")) {
        recipe
      } else {
        jasp_get_registered_plot_recipe(as.character(recipe)[1L])
      }
      if (is.null(rec_def)) {
        stop(sprintf(
          "Plot recipe '%s' is not registered (declare it with jaspNg::jasp_plot_recipe('%s', ...)).",
          as.character(recipe)[1L], as.character(recipe)[1L]
        ), call. = FALSE)
      }
      ctx <- jasp_current_context()
      eff_out <- output_dir %||% rep$.default_output_dir %||% (if (!is.null(ctx)) ctx$output_dir else NULL)
      if (is.null(eff_out) || !nzchar(eff_out)) {
        eff_out <- tempfile("jasp-custom-plot-")
        rep$.default_output_dir <- eff_out
      }
      rendered <- .persist_and_render_initial_recipe(
        rec_def,
        output_dir        = eff_out,
        args              = args,
        data              = data,
        format_override   = format,
        width             = width,
        height            = height,
        dpi               = dpi,
        resizable         = resizable,
        lock_aspect_ratio = lock_aspect_ratio
      )
      resolved_fmt <- rendered$format
      resolved_asset <- rendered$asset
      resolved_dpi <- rendered$dpi
      recipe_spec <- rendered$recipe
      resolved_key <- recipe_spec$key
      eff_editable <- if (is.null(editable)) TRUE else isTRUE(editable)
    } else {
      if (is.null(resolved_asset) || !nzchar(as.character(resolved_asset)[1L])) {
        stop("report$custom_plot() requires either `recipe` or `asset`.", call. = FALSE)
      }
      resolved_asset <- as.character(resolved_asset)[1L]
      resolved_fmt <- if (!is.null(format) && nzchar(as.character(format)[1L])) {
        tolower(trimws(as.character(format)[1L]))
      } else if (endsWith(tolower(resolved_asset), ".png")) {
        "png"
      } else {
        "svg"
      }
      eff_editable <- isTRUE(editable)
    }

    node <- list(
      type          = "plot",
      kind          = "custom",
      id            = clean_id,
      title         = as.character(title)[1L],
      status        = "complete",
      format        = resolved_fmt,
      defaultWidth  = as.integer(width),
      defaultHeight = as.integer(height),
      asset         = resolved_asset,
      editable      = eff_editable
    )
    if (!is.null(resolved_dpi)) node$defaultDpi <- as.integer(resolved_dpi)
    if (!is.null(caption)) node$caption <- as.character(caption)[1L]
    if (!is.null(recipe_spec)) node$recipe <- recipe_spec
    if (!is.null(resolved_key)) node$recipeKey <- as.character(resolved_key)[1L]
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$text <- function(id, content, title = NULL, format = c("markdown", "plain"), export = NULL) {
    format <- match.arg(format)
    node <- list(
      type    = "text",
      id      = as.character(id)[1L],
      status  = "complete",
      format  = format,
      content = as.character(content)[1L]
    )
    if (!is.null(title)) node$title <- as.character(title)[1L]
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$callout <- function(id, content, level = c("info", "warning", "error"),
                          title = NULL, limit_info = NULL, export = NULL) {
    level <- match.arg(level)
    node <- list(
      type    = "callout",
      id      = as.character(id)[1L],
      status  = "complete",
      level   = level,
      content = as.character(content)[1L]
    )
    if (!is.null(title)) node$title <- as.character(title)[1L]
    if (!is.null(limit_info)) node$limitInfo <- limit_info
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$optional <- function(id, expr, title = NULL) {
    tryCatch(
      {
        val <- force(expr)
        if (is.function(val)) val() else val
      },
      jasp_step_limit_exceeded = function(exc) {
        rep$callout(
          id         = id,
          content    = exc$message,
          level      = "warning",
          title      = title %||% exc$title,
          limit_info = list(
            stepId      = exc$step_id,
            metric      = exc$metric,
            actual      = exc$actual,
            limit       = exc$limit,
            overridable = isTRUE(exc$overridable)
          )
        )
      }
    )
  }

  rep$code <- function(id, content, language = c("r", "python"), title = NULL, export = NULL) {
    language <- match.arg(language)
    node <- list(
      type     = "code",
      id       = as.character(id)[1L],
      status   = "complete",
      language = language,
      content  = as.character(content)[1L]
    )
    if (!is.null(title)) node$title <- as.character(title)[1L]
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$section <- function(id, title, children, collapsed_by_default = FALSE, export = NULL) {
    node <- list(
      type               = "section",
      id                 = as.character(id)[1L],
      title              = as.character(title)[1L],
      status             = "complete",
      collapsedByDefault = isTRUE(collapsed_by_default),
      children           = I(unname(children))
    )
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$data <- function(id, data = list(), title = NULL, data_ref = NULL, df = NULL,
                       output_dir = NULL, export = NULL) {
    clean_id <- jasp_slug_id(as.character(id)[1L])
    clean_data <- if (is.null(data)) {
      structure(list(), names = character(0))
    } else {
      .sanitize_json_object(data, arg_name = "data")
    }
    resolved_ref <- if (!is.null(data_ref) && nzchar(as.character(data_ref)[1L])) {
      as.character(data_ref)[1L]
    } else if (!is.null(df)) {
      staging_dir <- resolve_staging_dir(output_dir)
      .write_data_arrow_sidecar(df, staging_dir, clean_id)
    } else {
      NULL
    }
    node <- list(
      type   = "data",
      id     = clean_id,
      status = "complete",
      data   = clean_data
    )
    if (!is.null(title)) node$title <- as.character(title)[1L]
    if (!is.null(resolved_ref)) node$dataRef <- resolved_ref
    if (!is.null(export)) node$export <- .sanitize_json_object(export, arg_name = "export")
    upsert(node)
  }

  rep$diagnose <- function(level = c("info", "warning", "error"), code, message) {
    level <- match.arg(level)
    rep$.diagnostics[[length(rep$.diagnostics) + 1L]] <- list(
      level   = level,
      code    = as.character(code)[1L],
      message = as.character(message)[1L]
    )
    invisible(NULL)
  }

  rep$output_column <- function(key, name, values, target = NULL,
                                column_type = NULL, row_ids = NULL,
                                levels = NULL, labels = NULL, description = NULL,
                                empty_values = NULL,
                                data_type = NULL, format = NULL,
                                on_collision = c("disambiguate", "error"),
                                commit = c("auto", "manual"),
                                show_card = TRUE, card_id = NULL, title = NULL,
                                output_dir = NULL) {
    on_collision <- match.arg(on_collision)
    commit <- match.arg(commit)
    if (!is.character(key) || !nzchar(trimws(key))) stop("output_column: 'key' must be non-empty", call. = FALSE)
    if (!is.character(name) || !nzchar(trimws(name))) stop("output_column: 'name' must be non-empty", call. = FALSE)

    name <- jasp_decode(name)
    if (!is.null(description)) description <- jasp_decode(description)
    if (!is.null(title)) title <- jasp_decode(title)

    ctx <- jasp_current_context()
    target_obj <- target
    if (is.null(target_obj) && !is.null(ctx)) target_obj <- ctx$dataset
    if (is.character(target_obj) && !is.null(ctx) && !is.null(ctx$datasets[[target_obj]])) {
      target_obj <- ctx$datasets[[target_obj]]
    }
    if (is.null(target_obj)) {
      stop("output_column: no target dataset available", call. = FALSE)
    }

    target_base_rows <- NULL
    target_view_rows <- NULL
    target_base_row_path <- NULL
    target_expected_row_rev <- NULL
    if (inherits(target_obj, "jasp_dataset") || inherits(target_obj, "jasp_dataset_view")) {
      target_dataset_id <- target_obj$dataset_id
      target_base_rows <- target_obj$base_rows
      target_view_rows <- target_obj$num_rows
      target_base_row_path <- target_obj$base_row_path
      target_expected_row_rev <- target_obj$base_row_rev
    } else if (is.character(target_obj) && nzchar(trimws(target_obj))) {
      target_dataset_id <- trimws(target_obj)
    } else {
      stop("output_column: target must be jasp_dataset, jasp_dataset_view, or dataset_id string", call. = FALSE)
    }

    norm <- .normalize_r_vec_to_arrow(values)
    val_arr <- norm$array
    eff_type <- column_type %||% norm$measure %||% "scale"
    eff_levels <- if (!is.null(levels)) {
      levels
    } else if (!identical(eff_type, "scale")) {
      norm$levels
    } else {
      NULL
    }
    eff_data_type <- if (!is.null(data_type)) {
      data_type
    } else if (!is.null(eff_levels) && eff_type %in% c("nominal", "ordinal")) {
      "dictionary"
    } else if (identical(eff_type, "scale") && identical(norm$data_type, "dictionary")) {
      NULL
    } else {
      norm$data_type
    }
    eff_format <- .normalize_column_format(
      fmt = format,
      decimal_scale = norm$decimal_scale,
      timezone = norm$timezone
    )

    staging_col <- "value"
    row_id_col <- NULL
    base_row_path_spec <- NULL
    n_val <- length(val_arr)

    if (!is.null(row_ids)) {
      rid_arr <- arrow::Array$create(as.integer(row_ids), type = arrow::int32())
      if (length(rid_arr) != n_val) {
        stop(sprintf("output_column('%s'): len(row_ids) (%d) != len(values) (%d)",
                     key, length(rid_arr), n_val), call. = FALSE)
      }
      row_id_col <- "__row_id"
      sch <- arrow::schema(
        arrow::field(row_id_col, arrow::int32()),
        arrow::field(staging_col, val_arr$type)
      )
      tbl <- arrow::arrow_table("__row_id" = rid_arr, value = val_arr, schema = sch)
    } else {
      if (!is.null(target_base_row_path) && !is.null(target_view_rows) &&
          !is.null(target_base_rows) && target_view_rows != target_base_rows &&
          n_val == target_view_rows) {
        base_row_path_spec <- target_base_row_path
      } else if (!is.null(target_base_rows) && n_val != target_base_rows) {
        if (!is.null(target_base_row_path) && n_val == target_view_rows) {
          base_row_path_spec <- target_base_row_path
        } else {
          stop(sprintf(
            "output_column('%s'): length %d does not match base dataset row count %d (pass row_ids=df[['__row_id']] for sparse/filtered outputs)",
            key, n_val, target_base_rows
          ), call. = FALSE)
        }
      }
      sch <- arrow::schema(arrow::field(staging_col, val_arr$type))
      tbl <- arrow::arrow_table(value = val_arr, schema = sch)
    }

    staging_dir <- resolve_staging_dir(output_dir)
    col_desc <- .build_column_descriptor(
      display_name = name,
      measure      = eff_type,
      staging_dir  = staging_dir,
      name         = NULL,
      data_type    = eff_data_type,
      format       = eff_format,
      levels       = eff_levels,
      labels       = labels,
      description  = description,
      empty_values = empty_values
    )

    safe_key <- .safe_file_token(jasp_slug_id(key), fallback = "col", max_len = 48L)
    rel_path <- paste0("_outputs/col_", safe_key, ".arrow")
    raw_bytes <- .write_staging_arrow_ipc(tbl, staging_dir, rel_path)

    content_hash <- jasp_blake3_chunks(list(
      charToRaw("jasp-col-out-v3"), as.raw(0L),
      charToRaw(target_dataset_id), as.raw(0L),
      charToRaw(name), as.raw(0L),
      charToRaw(row_id_col %||% ""), as.raw(0L),
      charToRaw(base_row_path_spec %||% ""), as.raw(0L),
      charToRaw(on_collision), as.raw(0L),
      charToRaw(enc2utf8(jasp_to_json(col_desc))), as.raw(0L),
      raw_bytes
    ))

    spec <- list(
      output_key        = key,
      target_dataset_id = target_dataset_id,
      display_name      = name,
      staging_path      = rel_path,
      staging_column    = staging_col,
      on_collision      = on_collision,
      commit            = commit,
      content_hash      = content_hash,
      column            = col_desc
    )
    if (!is.null(row_id_col)) spec$row_id_column <- row_id_col
    if (!is.null(base_row_path_spec)) spec$base_row_path <- base_row_path_spec
    if (!is.null(target_expected_row_rev)) spec$expected_row_rev <- as.integer(target_expected_row_rev)
    rep$.output_columns[[key]] <- spec

    if (!isTRUE(show_card)) return(invisible(NULL))

    non_null <- as.integer(n_val - val_arr$null_count)
    total_rows <- as.integer(target_base_rows %||% n_val)
    node <- list(
      type            = "column_output",
      id              = card_id %||% paste0("output_column/", key),
      title           = title %||% name,
      status          = "complete",
      outputKey       = key,
      columnName      = name,
      targetDatasetId = target_dataset_id,
      measureType     = eff_type,
      nonNullCount    = non_null,
      totalRows       = total_rows
    )
    if (!is.null(description)) node$description <- description
    upsert(node)
  }

  rep$output_dataset <- function(key, title, data, description = NULL,
                                 column_types = NULL, levels = NULL, labels = NULL,
                                 column_descriptions = NULL, empty_values = NULL,
                                 column_data_types = NULL, column_formats = NULL,
                                 commit = c("auto", "manual"),
                                 show_card = TRUE, preview_rows = 5L, preview_cols = 6L,
                                 card_id = NULL, output_dir = NULL) {
    commit <- match.arg(commit)
    if (!is.character(key) || !nzchar(trimws(key))) stop("output_dataset: 'key' must be non-empty", call. = FALSE)
    if (!is.character(title) || !nzchar(trimws(title))) stop("output_dataset: 'title' must be non-empty", call. = FALSE)

    title <- jasp_decode(title)
    if (!is.null(description)) description <- jasp_decode(description)

    if (inherits(data, "Table")) {
      col_names <- data$ColumnNames()
      raw_cols <- lapply(col_names, function(cn) data[[cn]])
      names(raw_cols) <- col_names
    } else if (is.data.frame(data) || is.list(data)) {
      df <- if (is.data.frame(data)) data else as.data.frame(data, stringsAsFactors = FALSE, check.names = FALSE)
      col_names <- names(df)
      raw_cols <- as.list(df)
    } else {
      stop("output_dataset: expects a data.frame, arrow::Table, or named list of columns", call. = FALSE)
    }

    staging_dir <- resolve_staging_dir(output_dir)
    norm_fields <- vector("list", length(col_names))
    norm_arrays <- vector("list", length(col_names))
    col_descs <- vector("list", length(col_names))
    names(norm_arrays) <- col_names
    for (i in seq_along(col_names)) {
      cn <- col_names[i]
      norm <- .normalize_r_vec_to_arrow(raw_cols[[cn]])
      ctype <- if (!is.null(column_types) && !is.null(column_types[[cn]])) column_types[[cn]] else (norm$measure %||% "scale")
      eff_lvls <- if (!is.null(levels) && !is.null(levels[[cn]])) {
        levels[[cn]]
      } else if (!identical(ctype, "scale")) {
        norm$levels
      } else {
        NULL
      }
      explicit_dt <- if (!is.null(column_data_types)) column_data_types[[cn]] else NULL
      eff_dt <- if (!is.null(explicit_dt)) {
        explicit_dt
      } else if (!is.null(eff_lvls) && ctype %in% c("nominal", "ordinal")) {
        "dictionary"
      } else if (identical(ctype, "scale") && identical(norm$data_type, "dictionary")) {
        NULL
      } else {
        norm$data_type
      }
      eff_fmt <- .normalize_column_format(
        fmt = if (!is.null(column_formats)) column_formats[[cn]] else NULL,
        decimal_scale = norm$decimal_scale,
        timezone = norm$timezone
      )
      col_desc_text <- if (!is.null(column_descriptions) && !is.null(column_descriptions[[cn]])) {
        jasp_decode(column_descriptions[[cn]])
      } else {
        NULL
      }
      col_descs[[i]] <- .build_column_descriptor(
        display_name = jasp_decode(cn),
        measure      = ctype,
        staging_dir  = staging_dir,
        name         = cn,
        data_type    = eff_dt,
        format       = eff_fmt,
        levels       = eff_lvls,
        labels       = if (!is.null(labels)) labels[[cn]] else NULL,
        description  = col_desc_text,
        empty_values = if (!is.null(empty_values)) empty_values[[cn]] else NULL
      )
      norm_fields[[i]] <- arrow::field(cn, norm$array$type)
      norm_arrays[[i]] <- norm$array
    }

    sch <- do.call(arrow::schema, norm_fields)
    norm_tbl <- do.call(arrow::arrow_table, c(norm_arrays, list(schema = sch)))

    safe_key <- .safe_file_token(jasp_slug_id(key), fallback = "dataset", max_len = 48L)
    rel_path <- paste0("_outputs/ds_", safe_key, ".arrow")
    raw_bytes <- .write_staging_arrow_ipc(norm_tbl, staging_dir, rel_path)

    content_hash <- jasp_blake3_chunks(list(
      charToRaw("jasp-ds-out-v3"), as.raw(0L),
      charToRaw(title), as.raw(0L),
      charToRaw(description %||% ""), as.raw(0L),
      charToRaw(enc2utf8(jasp_to_json(I(col_descs)))), as.raw(0L),
      raw_bytes
    ))

    spec <- list(
      output_key   = key,
      title        = title,
      staging_path = rel_path,
      commit       = commit,
      content_hash = content_hash,
      columns      = I(col_descs)
    )
    if (!is.null(description)) spec$description <- description
    rep$.output_datasets[[key]] <- spec

    if (!isTRUE(show_card)) return(invisible(NULL))

    nr <- as.integer(norm_tbl$num_rows)
    nc <- as.integer(norm_tbl$num_columns)
    preview <- NULL
    if (preview_rows > 0L && preview_cols > 0L && nc > 0L && nr > 0L) {
      p_cols <- col_names[seq_len(min(preview_cols, nc))]
      p_n <- min(preview_rows, nr)
      p_df <- as.data.frame(norm_tbl$Slice(0L, p_n)$SelectColumns(seq_along(p_cols) - 1L))
      p_rows <- lapply(seq_len(p_n), function(r) {
        I(lapply(seq_along(p_cols), function(c_idx) .normalize_cell(p_df[[c_idx]][r])))
      })
      preview <- list(columns = I(as.list(p_cols)), rows = I(p_rows))
    }

    node <- list(
      type        = "dataset_output",
      id          = card_id %||% paste0("output_dataset/", key),
      title       = title,
      status      = "complete",
      outputKey   = key,
      rows        = nr,
      cols        = nc,
      columnNames = I(as.list(col_names))
    )
    if (!is.null(description)) node$description <- description
    if (!is.null(preview)) node$preview <- preview
    upsert(node)
  }

  rep$data_outputs <- function() {
    if (length(rep$.output_columns) == 0L && length(rep$.output_datasets) == 0L) return(NULL)
    list(
      columns  = I(unname(rep$.output_columns)),
      datasets = I(unname(rep$.output_datasets))
    )
  }

  rep$to_document <- function(status = "complete") {
    doc <- list(
      schemaVersion = "neo-v2",
      status        = status,
      nodes         = I(unname(rep$.nodes))
    )
    if (length(rep$.diagnostics) > 0L) {
      doc$diagnostics <- I(unname(rep$.diagnostics))
    }
    doc
  }

  rep$to_json <- function(status = "complete") {
    jasp_to_json(rep$to_document(status = status))
  }

  class(rep) <- "jasp_report"
  rep
}

#' Sanitize name/prefix, verify length alignment, and emit a declarative output column.
#'
#' Convenience wrapper around `report$output_column()` that decodes `prefix`, `name`,
#' and `description` via `jasp_decode()` (and `target$decode_text()` when available),
#' joins an optional `prefix` cleanly without duplicating separators, validates length
#' alignment against `row_ids` or `target` row count, and emits `report$output_column()`.
#'
#' @param report A `jasp_report()` builder.
#' @param target Target `jasp_dataset`, `jasp_dataset_view`, multi-dataset list, dataset ID
#'   string, or `NULL` (resolved from active context).
#' @param key Non-empty output key string.
#' @param name Column display name (decoded via `jasp_decode()`).
#' @param values Vector, factor, or Arrow Array of column values.
#' @param row_ids Optional integer vector of 0-based `__row_id` indices for sparse/filtered outputs.
#' @param column_type Optional measure type (`"scale"`, `"ordinal"`, or `"nominal"`).
#' @param description Optional human-readable column description.
#' @param prefix Optional column name prefix prepended cleanly to `name`.
#' @param ... Additional arguments forwarded to `report$output_column()`.
#' @export
jasp_emit_output_column <- function(report,
                                    target,
                                    key,
                                    name,
                                    values,
                                    row_ids = NULL,
                                    column_type = NULL,
                                    description = NULL,
                                    prefix = NULL,
                                    ...) {
  if (is.null(report) || !inherits(report, "jasp_report") || !is.function(report$output_column)) {
    stop("jasp_emit_output_column: `report` must be a `jasp_report()` object.", call. = FALSE)
  }
  if (!is.character(key) || length(key) != 1L || is.na(key) || !nzchar(trimws(key))) {
    stop("jasp_emit_output_column: `key` must be a non-empty character scalar.", call. = FALSE)
  }
  if (is.null(values)) {
    stop(sprintf("jasp_emit_output_column('%s'): `values` must not be NULL.", key), call. = FALSE)
  }

  eff_target <- target
  if (is.list(eff_target) && !is.data.frame(eff_target) &&
      !inherits(eff_target, "jasp_dataset") && !inherits(eff_target, "jasp_dataset_view")) {
    eff_target <- jasp_resolve_dataset(eff_target)
  }

  decode_str <- function(s) {
    s <- jasp_decode(s)
    if ((inherits(eff_target, "jasp_dataset") || inherits(eff_target, "jasp_dataset_view")) &&
        is.function(eff_target$decode_text) && grepl(.TOKEN_PREFIX, s, fixed = TRUE)) {
      s <- eff_target$decode_text(s)
    }
    s
  }

  raw_name <- if (is.null(name) || length(name) == 0L || is.na(name[1L])) {
    ""
  } else {
    decode_str(as.character(name)[1L])
  }
  clean_name <- trimws(gsub("[\\r\\n\\t]+", " ", raw_name, perl = TRUE))

  raw_prefix <- if (is.null(prefix) || length(prefix) == 0L || is.na(prefix[1L])) {
    ""
  } else {
    decode_str(as.character(prefix)[1L])
  }
  raw_prefix <- gsub("[\\r\\n\\t]+", " ", raw_prefix, perl = TRUE)
  clean_prefix <- trimws(raw_prefix)

  if (nzchar(clean_prefix) && nzchar(clean_name)) {
    prefix_no_lead <- sub("^\\s+", "", raw_prefix, perl = TRUE)
    if (grepl("[._\\-\\s:/]$", prefix_no_lead, perl = TRUE) ||
        grepl("^[._\\-:/]", clean_name, perl = TRUE)) {
      final_name <- paste0(prefix_no_lead, clean_name)
    } else {
      final_name <- paste0(clean_prefix, "_", clean_name)
    }
  } else if (nzchar(clean_name)) {
    final_name <- clean_name
  } else if (nzchar(clean_prefix)) {
    final_name <- clean_prefix
  } else {
    stop(sprintf("jasp_emit_output_column('%s'): `name` must be non-empty.", key), call. = FALSE)
  }
  final_name <- trimws(final_name)

  clean_desc <- if (!is.null(description) && length(description) > 0L && !is.na(description[1L])) {
    d <- trimws(decode_str(as.character(description)[1L]))
    if (nzchar(d)) d else NULL
  } else {
    NULL
  }

  n_val <- length(values)
  if (!is.null(row_ids)) {
    if (length(row_ids) != n_val) {
      stop(sprintf(
        "jasp_emit_output_column('%s'): length(row_ids) (%d) != length(values) (%d).",
        key, length(row_ids), n_val
      ), call. = FALSE)
    }
  } else if (inherits(eff_target, "jasp_dataset") || inherits(eff_target, "jasp_dataset_view")) {
    base_rows <- eff_target$base_rows
    view_rows <- eff_target$num_rows
    has_view_map <- !is.null(eff_target$base_row_path) && !is.null(view_rows) && n_val == view_rows
    if (!has_view_map) {
      expected_rows <- if (!is.null(base_rows)) base_rows else view_rows
      if (!is.null(expected_rows) && n_val != expected_rows) {
        stop(sprintf(
          "jasp_emit_output_column('%s'): length(values) (%d) does not match target row count (%d); pass `row_ids` for sparse/filtered outputs.",
          key, n_val, expected_rows
        ), call. = FALSE)
      }
    }
  }

  invisible(report$output_column(
    key         = key,
    name        = final_name,
    values      = values,
    target      = eff_target,
    column_type = column_type,
    row_ids     = row_ids,
    description = clean_desc,
    ...
  ))
}
