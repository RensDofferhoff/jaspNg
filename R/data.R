# Zero-copy Arrow dataset handles with enforced column projection, O(1) BLAKE3 fingerprinting,
# unified `jasp-table-v3` JSON manifest support (`dataset` & `view`), and schema-gated D11 decoding.

.VIEW_CAST_SUFFIXES <- c("_scale", "_nominal", "_ordinal", "_unstructured")
.VALID_VIEW_CASTS <- c("scale", "nominal", "ordinal", "unstructured")
.TOKEN_PREFIX <- "jasp_enc_hex_"
.TOKEN_SUFFIX <- "_end"
.TABLE_FORMAT_VERSION <- "jasp-table-v3"
.INLINE_LEVELS_THRESHOLD <- 256L
.VALID_MEASURES <- c("scale", "ordinal", "nominal", "unstructured")
.VALID_SEMANTICS <- c("currency", "percent", "fixed", "scientific", "unit")
.VALID_TABLE_DATA_TYPES <- c(
  "float64", "int64", "decimal128", "date32", "timestamp",
  "time64", "duration", "boolean", "dictionary", "utf8"
)

.TABLE_ARROW_TYPE_TO_WIRE <- c(
  float64     = "float64",
  double      = "float64",
  float       = "float64",
  float32     = "float64",
  int64       = "int64",
  int32       = "int64",
  int16       = "int64",
  int8        = "int64",
  uint64      = "int64",
  uint32      = "int64",
  integer     = "int64",
  decimal128  = "decimal",
  decimal256  = "decimal",
  decimal     = "decimal",
  date32      = "date",
  date64      = "date",
  date        = "date",
  timestamp   = "datetime",
  datetime    = "datetime",
  time64      = "time",
  time32      = "time",
  time        = "time",
  duration    = "duration",
  boolean     = "boolean",
  bool        = "boolean",
  dictionary  = "categorical",
  categorical = "categorical",
  utf8        = "text",
  large_utf8  = "text",
  utf8_view   = "text",
  string      = "text",
  text        = "text"
)

.default_measure_for_data_type <- function(data_type, ordered_dict = FALSE) {
  if (identical(data_type, "categorical")) {
    return(if (isTRUE(ordered_dict)) "ordinal" else "nominal")
  }
  if (identical(data_type, "time")) return("ordinal")
  if (identical(data_type, "boolean")) return("nominal")
  if (identical(data_type, "text")) return("unstructured")
  "scale"
}

.norm_measure <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    v <- tolower(trimws(x))
    if (v %in% .VALID_MEASURES) return(v)
  }
  NULL
}

.norm_semantic <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    v <- tolower(trimws(x))
    if (v %in% .VALID_SEMANTICS) return(v)
  }
  NULL
}

.norm_nonempty_str <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    v <- trimws(x)
    if (nzchar(v)) return(v)
  }
  NULL
}

.norm_nonneg_int <- function(x) {
  if (is.null(x) || is.logical(x) || length(x) != 1L || is.na(x)) return(NULL)
  v <- suppressWarnings(as.integer(x))
  if (!is.na(v) && v >= 0L) v else NULL
}

.norm_int <- function(x) {
  if (is.null(x) || is.logical(x) || length(x) != 1L || is.na(x)) return(NULL)
  v <- suppressWarnings(as.integer(x))
  if (!is.na(v)) v else NULL
}

.classify_arrow_type_r <- function(arrow_type) {
  t_str <- arrow_type$ToString()
  if (t_str %in% c("double", "float", "halffloat")) {
    return(list(data_type = "float64", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (grepl("^u?int(8|16|32|64)$", t_str)) {
    return(list(data_type = "int64", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (grepl("^decimal(128|256)?\\(", t_str)) {
    sc <- tryCatch(as.integer(arrow_type$scale()), error = function(e) NULL)
    if (is.null(sc) || is.na(sc)) {
      m <- regexec(",\\s*(-?[0-9]+)\\)$", t_str)
      reg <- regmatches(t_str, m)[[1L]]
      sc <- if (length(reg) >= 2L) suppressWarnings(as.integer(reg[2L])) else NULL
    }
    return(list(data_type = "decimal", decimal_scale = sc, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (grepl("^date(32|64)", t_str)) {
    return(list(data_type = "date", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (grepl("^timestamp\\[", t_str)) {
    tz <- tryCatch(.norm_nonempty_str(arrow_type$timezone()), error = function(e) NULL)
    return(list(data_type = "datetime", decimal_scale = NULL, arrow_tz = tz, ordered_dict = FALSE))
  }
  if (grepl("^time(32|64)", t_str)) {
    return(list(data_type = "time", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (grepl("^duration\\[", t_str)) {
    return(list(data_type = "duration", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (identical(t_str, "bool")) {
    return(list(data_type = "boolean", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE))
  }
  if (startsWith(t_str, "dictionary")) {
    ord <- isTRUE(tryCatch(arrow_type$ordered, error = function(e) FALSE))
    return(list(data_type = "categorical", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = ord))
  }
  list(data_type = "text", decimal_scale = NULL, arrow_tz = NULL, ordered_dict = FALSE)
}

.is_abs_path <- function(p) {
  grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", p)
}

.resolve_manifest_blob_path <- function(raw_path, manifest_dir, allow_absolute = FALSE,
                                        expected_ext = NULL, context = "blob") {
  if (!is.character(raw_path) || length(raw_path) != 1L || is.na(raw_path) || !nzchar(raw_path)) {
    stop(sprintf("Invalid empty %s path in manifest", context), call. = FALSE)
  }
  if (!is.null(expected_ext) && !endsWith(tolower(raw_path), tolower(expected_ext))) {
    stop(sprintf("Unsafe %s path '%s': expected '%s' extension", context, raw_path, expected_ext),
         call. = FALSE)
  }
  parts <- strsplit(raw_path, "[/\\\\]")[[1L]]
  if (any(parts == "..")) {
    stop(sprintf("Unsafe %s path '%s': parent directory traversal ('..') is forbidden", context, raw_path),
         call. = FALSE)
  }
  if (.is_abs_path(raw_path)) {
    if (!isTRUE(allow_absolute)) {
      stop(sprintf("Absolute %s path '%s' is not permitted on kind='dataset' manifests", context, raw_path),
           call. = FALSE)
    }
    return(normalizePath(raw_path, winslash = "/", mustWork = FALSE))
  }
  if (grepl("\\\\|:", raw_path)) {
    stop(sprintf("Unsafe relative %s path '%s': backslashes and drive prefixes are forbidden", context, raw_path),
         call. = FALSE)
  }
  normalizePath(file.path(manifest_dir, raw_path), winslash = "/", mustWork = FALSE)
}

.levels_blob_compact_json <- function(levels) {
  lvls <- as.character(unlist(levels, use.names = FALSE))
  as.character(jsonlite::toJSON(lvls, auto_unbox = FALSE))
}

.levels_blob_hash <- function(levels) {
  compact_json <- .levels_blob_compact_json(levels)
  raw_bytes <- charToRaw(enc2utf8(compact_json))
  substr(jasp_blake3_chunks(list(charToRaw("jasp-levels-v1"), as.raw(0L), raw_bytes)), 1L, 24L)
}

.write_levels_blob <- function(base_dir, levels) {
  compact_json <- .levels_blob_compact_json(levels)
  raw_bytes <- charToRaw(enc2utf8(compact_json))
  hash24 <- substr(jasp_blake3_chunks(list(charToRaw("jasp-levels-v1"), as.raw(0L), raw_bytes)), 1L, 24L)
  rel_path <- paste0("meta/levels_", hash24, ".json")
  abs_path <- file.path(base_dir, rel_path)
  if (file.exists(abs_path)) return(rel_path)
  dir.create(dirname(abs_path), recursive = TRUE, showWarnings = FALSE)
  tmp_path <- file.path(dirname(abs_path), sprintf(".levels_%s.%d.tmp", hash24, Sys.getpid()))
  writeBin(raw_bytes, tmp_path)
  if (!file.rename(tmp_path, abs_path)) {
    if (file.exists(abs_path)) {
      unlink(tmp_path)
    } else {
      file.copy(tmp_path, abs_path, overwrite = TRUE)
      unlink(tmp_path)
    }
  }
  rel_path
}

.store_column_levels <- function(base_dir, levels) {
  if (is.null(levels)) return(list(levels = NULL, levels_blob = NULL))
  lvls <- as.character(unlist(levels, use.names = FALSE))
  if (length(lvls) <= .INLINE_LEVELS_THRESHOLD) {
    return(list(levels = I(as.list(lvls)), levels_blob = NULL))
  }
  rel_path <- .write_levels_blob(base_dir, lvls)
  list(levels = NULL, levels_blob = rel_path)
}

.read_levels_blob_file <- function(abs_path) {
  if (!file.exists(abs_path)) {
    stop(sprintf("Levels blob file not found: '%s'", abs_path), call. = FALSE)
  }
  sz <- file.info(abs_path)$size
  con <- file(abs_path, open = "rb")
  raw_bytes <- tryCatch(
    if (!is.na(sz) && sz > 0) readBin(con, what = "raw", n = sz) else raw(0),
    finally = close(con)
  )
  txt <- rawToChar(raw_bytes)
  Encoding(txt) <- "UTF-8"
  parsed <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (!is.list(parsed)) {
    stop(sprintf("Levels blob '%s' must contain a JSON array of strings", abs_path), call. = FALSE)
  }
  if (length(parsed) == 0L) return(character(0))
  as.character(unlist(parsed, use.names = FALSE))
}

.resolve_column_levels <- function(col_entry, manifest_dir, allow_absolute = FALSE) {
  lvls_val <- col_entry[["levels"]]
  blob_val <- col_entry[["levels_blob"]]
  has_inline <- !is.null(lvls_val)
  has_blob <- !is.null(blob_val)
  if (has_inline && has_blob) {
    stop(sprintf(
      "Column '%s': `levels` and `levels_blob` are mutually exclusive",
      as.character(col_entry[["name"]] %||% "<unknown>")
    ), call. = FALSE)
  }
  if (has_inline) {
    if (length(lvls_val) == 0L) return(character(0))
    return(as.character(unlist(lvls_val, use.names = FALSE)))
  }
  if (has_blob) {
    abs_path <- .resolve_manifest_blob_path(
      blob_val,
      manifest_dir,
      allow_absolute = allow_absolute,
      expected_ext = ".json",
      context = "levels_blob"
    )
    return(.read_levels_blob_file(abs_path))
  }
  NULL
}

.column_meta_from_arrow_field <- function(field,
                                          name_override = NULL,
                                          display_name_override = NULL,
                                          measure_override = NULL) {
  meta <- as.list(field$metadata %||% list())

  name <- name_override %||% field$name
  display_name <- display_name_override %||% .norm_nonempty_str(meta[["jasp:display_name"]]) %||% name

  cls <- .classify_arrow_type_r(field$type)
  decimal_scale <- cls$decimal_scale

  measure <- .norm_measure(meta[["jasp:measure"]]) %||%
    .norm_measure(meta[["jasp:type"]]) %||%
    .norm_measure(measure_override) %||%
    .default_measure_for_data_type(cls$data_type, ordered_dict = cls$ordered_dict)

  semantic <- .norm_semantic(meta[["jasp:semantic"]])
  raw_cc <- .norm_nonempty_str(meta[["jasp:currency_code"]])
  currency_code <- if (!is.null(raw_cc)) toupper(raw_cc) else NULL

  timezone <- .norm_nonempty_str(meta[["jasp:timezone"]]) %||% cls$arrow_tz
  decimals <- .norm_nonneg_int(meta[["jasp:decimals"]])
  raw_du <- .norm_nonempty_str(meta[["jasp:duration_unit"]])
  duration_unit <- if (!is.null(raw_du)) tolower(raw_du) else NULL

  unit_label <- .norm_nonempty_str(meta[["jasp:unit"]]) %||%
    .norm_nonempty_str(meta[["jasp:unit_label"]])

  date_format <- .norm_nonempty_str(meta[["jasp:date_format"]])
  description <- .norm_nonempty_str(meta[["jasp:description"]])

  list(
    name          = name,
    display_name  = display_name,
    measure       = measure,
    data_type     = cls$data_type,
    semantic      = semantic,
    currency_code = currency_code,
    timezone      = timezone,
    decimals      = decimals,
    decimal_scale = decimal_scale,
    duration_unit = duration_unit,
    unit_label    = unit_label,
    date_format   = date_format,
    description   = description,
    labels        = NULL,
    empty_values  = NULL
  )
}

.column_meta_from_table_column <- function(entry) {
  phys <- as.character(entry[["name"]])
  disp <- .norm_nonempty_str(entry[["display_name"]]) %||% phys

  raw_dt <- tolower(trimws(as.character(entry[["data_type"]] %||% "")))
  data_type <- if (nzchar(raw_dt) && raw_dt %in% names(.TABLE_ARROW_TYPE_TO_WIRE)) {
    unname(.TABLE_ARROW_TYPE_TO_WIRE[[raw_dt]])
  } else {
    "float64"
  }

  measure <- .norm_measure(entry[["measure"]]) %||% .default_measure_for_data_type(data_type)
  fmt <- if (is.list(entry[["format"]])) entry[["format"]] else list()

  semantic <- .norm_semantic(fmt[["semantic"]])
  raw_cc <- .norm_nonempty_str(fmt[["currency_code"]])
  currency_code <- if (!is.null(raw_cc)) toupper(raw_cc) else NULL

  timezone <- .norm_nonempty_str(fmt[["timezone"]])
  decimals <- .norm_nonneg_int(fmt[["decimals"]])
  decimal_scale <- .norm_int(fmt[["decimal_scale"]])

  raw_du <- .norm_nonempty_str(fmt[["duration_unit"]])
  duration_unit <- if (!is.null(raw_du)) tolower(raw_du) else NULL

  unit_label <- .norm_nonempty_str(fmt[["unit_label"]])
  date_format <- .norm_nonempty_str(fmt[["date_format"]])
  description <- .norm_nonempty_str(entry[["description"]])

  raw_labels <- entry[["labels"]]
  labels <- if (is.list(raw_labels) && length(raw_labels) > 0L) {
    lapply(raw_labels, as.character)
  } else {
    NULL
  }

  raw_ev <- entry[["empty_values"]]
  empty_values <- if (!is.null(raw_ev) && length(raw_ev) > 0L) {
    ev <- as.character(unlist(raw_ev, use.names = FALSE))
    if (length(ev) > 0L) ev else NULL
  } else {
    NULL
  }

  list(
    name          = phys,
    display_name  = disp,
    measure       = measure,
    data_type     = data_type,
    semantic      = semantic,
    currency_code = currency_code,
    timezone      = timezone,
    decimals      = decimals,
    decimal_scale = decimal_scale,
    duration_unit = duration_unit,
    unit_label    = unit_label,
    date_format   = date_format,
    description   = description,
    labels        = labels,
    empty_values  = empty_values
  )
}

.RESULT_STRUCTURAL_KEYS <- c(
  "id", "key", "col", "field", "dataRef", "rowsRef", "asset", "recipeKey",
  "recipe", "argsRef", "dataRefs", "format", "name",
  "schemaVersion", "type", "kind", "status", "stepId", "metric", "url",
  "outputKey", "targetDatasetId", "output_key", "dataset_id", "token"
)

#' Stateless D11 hex decoder for `jasp_enc_hex_<hex>_end` or `jasp_enc_hex_<hex>_end_<type>`.
#' @export
decode_jasp_token <- function(value) {
  if (!is.character(value) || length(value) != 1L || is.na(value) || !startsWith(value, .TOKEN_PREFIX)) {
    return(NULL)
  }
  rest <- substring(value, nchar(.TOKEN_PREFIX) + 1L)
  for (suf in .VIEW_CAST_SUFFIXES) {
    if (endsWith(rest, suf)) {
      rest <- substr(rest, 1L, nchar(rest) - nchar(suf))
      break
    }
  }
  if (!endsWith(rest, .TOKEN_SUFFIX)) {
    return(NULL)
  }
  rest <- substr(rest, 1L, nchar(rest) - nchar(.TOKEN_SUFFIX))
  if (!nzchar(rest) || (nchar(rest) %% 2L) != 0L || !grepl("^[0-9a-f]+$", rest)) {
    return(NULL)
  }
  idx <- seq.int(1L, nchar(rest), by = 2L)
  bytes <- as.raw(strtoi(substring(rest, idx, idx + 1L), base = 16L))
  out <- rawToChar(bytes)
  Encoding(out) <- "UTF-8"
  out
}

#' Replace embedded D11 `jasp_enc_hex_<hex>_end` tokens in a structural node ID with a clean,
#' deterministic, path-safe ASCII slug.
#'
#' Plain IDs without D11 tokens are returned untouched. When a decoded column name contains
#' characters outside `[A-Za-z0-9_-]`, a deterministic 6-hex BLAKE3 suffix of the original
#' token is appended to prevent collisions.
#' @export
jasp_slug_id <- function(raw_id) {
  if (!is.character(raw_id) || length(raw_id) == 0L) return(raw_id)
  s <- as.character(raw_id)[1L]
  if (is.na(s) || !nzchar(s) || !grepl(.TOKEN_PREFIX, s, fixed = TRUE)) return(s)

  pat <- "jasp_enc_hex_((?:[0-9a-f]{2})+)_end(?:_(?:scale|nominal|ordinal|unstructured))?"
  m <- gregexpr(pat, s, perl = TRUE)[[1L]]
  if (length(m) == 1L && m[1L] == -1L) return(s)
  lens <- attr(m, "match.length")
  matches <- regmatches(s, list(m))[[1L]]

  repls <- vapply(matches, function(full) {
    decoded <- decode_jasp_token(full)
    if (is.null(decoded)) return(full)
    cleaned <- gsub("[^A-Za-z0-9_\\-]+", "_", decoded, perl = TRUE)
    cleaned <- gsub("^_+|_+$", "", cleaned, perl = TRUE)
    digest <- substr(jasp_blake3(charToRaw(full)), 1L, 6L)
    if (grepl(.TOKEN_PREFIX, cleaned, fixed = TRUE)) return(paste0("col_", digest))
    if (identical(cleaned, decoded) && nzchar(cleaned)) return(cleaned)
    if (nzchar(cleaned)) paste0(cleaned, "_", digest) else paste0("col_", digest)
  }, character(1L), USE.NAMES = FALSE)

  out <- character(2L * length(m) + 1L)
  pos <- 1L
  k <- 1L
  for (i in seq_along(m)) {
    start_i <- m[i]
    if (start_i > pos) {
      out[k] <- substr(s, pos, start_i - 1L)
      k <- k + 1L
    }
    out[k] <- repls[i]
    k <- k + 1L
    pos <- start_i + lens[i]
  }
  if (pos <= nchar(s)) out[k] <- substr(s, pos, nchar(s))
  paste0(out, collapse = "")
}

#' Build a clean, deterministic, D11-token-free ASCII node ID (wrapping `jasp_slug_id()`).
#' E.g. `jasp_safe_slug_id("plot", col_token, 0L)` -> `"plot_0_Score_1a2b3c"`.
#' @export
jasp_safe_slug_id <- function(prefix, text = "", idx = NULL) {
  pref <- jasp_slug_id(as.character(prefix)[1L])
  txt <- if (is.null(text) || length(text) == 0L || is.na(text[1L])) "" else as.character(text)[1L]
  slug <- jasp_slug_id(txt)
  cleaned <- gsub("[^A-Za-z0-9_\\-]+", "_", slug, perl = TRUE)
  cleaned <- gsub("^_+|_+$", "", cleaned, perl = TRUE)
  if (!is.null(idx) && length(idx) > 0L && !is.na(idx[1L])) {
    idx_s <- as.character(idx[1L])
    if (nzchar(cleaned)) paste0(pref, "_", idx_s, "_", cleaned) else paste0(pref, "_", idx_s)
  } else {
    if (nzchar(cleaned)) paste0(pref, "_", cleaned) else pref
  }
}

#' Format a factor level cleanly (integers and integral floats without `.0`,
#' booleans as `"TRUE"`/`"FALSE"`, factors and strings intact, `NULL`/`NA` -> `""`).
#' Supports both scalar values and vectors.
#' @export
jasp_format_level <- function(val) {
  if (is.null(val) || length(val) == 0L) return("")
  if (length(val) > 1L) {
    if (is.list(val)) {
      return(vapply(val, jasp_format_level, character(1L)))
    }
    return(vapply(seq_along(val), function(i) jasp_format_level(val[i]), character(1L)))
  }
  if (is.list(val)) return(jasp_format_level(val[[1L]]))
  if (is.factor(val)) {
    s <- as.character(val)
    return(if (is.na(s)) "" else s)
  }
  if (is.logical(val)) {
    if (is.na(val)) return("")
    return(if (isTRUE(val)) "TRUE" else "FALSE")
  }
  if (is.integer(val)) {
    if (is.na(val)) return("")
    return(as.character(val))
  }
  if (inherits(val, "Date")) {
    if (is.na(val)) return("")
    return(format(val, "%Y-%m-%d"))
  }
  if (inherits(val, "POSIXt")) {
    if (is.na(val)) return("")
    return(format(as.POSIXct(val), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  }
  if (is.numeric(val)) {
    if (is.nan(val)) return("NaN")
    if (is.na(val)) return("")
    if (is.infinite(val)) return(if (val > 0) "Inf" else "-Inf")
    if (val == trunc(val) && abs(val) < 1e15) {
      return(sprintf("%.0f", if (val == 0) 0 else val))
    }
    return(as.character(val))
  }
  s <- as.character(val)[1L]
  if (is.na(s)) "" else s
}

#' Format a model term (character vector of column tokens, `"a:b"` string, or
#' `list(components = ...)` term entry) into D11-decoded display labels joined by `sep`.
#' @export
jasp_format_term <- function(term, data = NULL, sep = " * ") {
  if (is.null(term) || length(term) == 0L) return("")

  resolve_one <- function(s) {
    if (is.na(s) || !nzchar(s)) return("")
    d <- if (!is.null(data)) {
      if (inherits(data, "jasp_dataset") || inherits(data, "jasp_dataset_view")) {
        data$display_name(s)
      } else if (is.function(data)) {
        data(s)
      } else if (is.character(data) || is.list(data)) {
        jasp_safe_lookup(data, s, default = s)
      } else {
        s
      }
    } else {
      jasp_decode(s)
    }
    if (is.character(d) && length(d) == 1L && !is.na(d) && startsWith(d, .TOKEN_PREFIX)) {
      dec <- decode_jasp_token(d)
      if (!is.null(dec) && nzchar(dec)) return(dec)
    }
    as.character(d)[1L]
  }

  if (is.list(term)) {
    if (!is.null(names(term)) && ("components" %in% names(term))) {
      parts <- as.character(unlist(term[["components"]], use.names = FALSE))
    } else {
      parts <- as.character(unlist(term, use.names = FALSE))
    }
  } else if (is.character(term) && length(term) == 1L) {
    if (is.na(term) || !nzchar(term)) return("")
    parts <- trimws(strsplit(term, "\\s*[:*\u00d7]\\s*", perl = TRUE)[[1L]])
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) return(resolve_one(term))
  } else {
    parts <- as.character(term)
  }

  parts <- parts[!is.na(parts) & nzchar(parts)]
  if (length(parts) == 0L) return("")
  labels <- vapply(parts, resolve_one, character(1L), USE.NAMES = FALSE)
  paste(labels, collapse = sep)
}

#' Return canonical JASP factor level order for a vector or factor.
#'
#' Preserves `levels(x)` for factors/ordered factors (including Arrow Dictionary columns),
#' sorts numeric/logical vectors in ascending numeric order, and falls back to alphabetical
#' order for plain character vectors.
#' @export
jasp_factor_levels <- function(x, observed_only = TRUE) {
  if (is.null(x) || length(x) == 0L) return(character(0))
  if (is.factor(x)) {
    lvls <- levels(x)
    if (!isTRUE(observed_only)) return(lvls)
    obs <- unique(as.character(x[!is.na(x)]))
    return(lvls[lvls %in% obs])
  }
  clean <- x[!is.na(x)]
  if (length(clean) == 0L) return(character(0))
  if (is.numeric(clean) || is.integer(clean) || is.logical(clean) ||
      inherits(clean, c("Date", "POSIXct", "POSIXlt", "difftime", "hms"))) {
    return(as.character(sort(unique(clean))))
  }
  sort(unique(as.character(clean)))
}

#' Safe named lookup across both named atomic vectors and named lists.
#'
#' Avoids R's `'subscript out of bounds'` error when indexing atomic vectors with `[[`
#' on missing keys, returning `default` whenever `key` is missing, `NULL`, or `NA`.
#' @export
jasp_safe_lookup <- function(map, key, default = key) {
  if (is.null(map) || length(map) == 0L || is.null(key) || length(key) == 0L) {
    return(default)
  }
  k <- as.character(key)[1L]
  if (is.na(k)) return(default)
  nms <- names(map)
  if (is.null(nms)) return(default)
  idx <- match(k, nms)
  if (is.na(idx)) return(default)
  val <- map[[idx]]
  if (is.null(val) || (is.atomic(val) && length(val) == 1L && is.na(val))) default else val
}

.escape_regex <- function(x) {
  gsub("([.\\^$|()*+?{\\[\\]\\\\])", "\\\\\\1", x, perl = TRUE)
}

.compile_token_regex <- function(token_to_display) {
  if (length(token_to_display) == 0L) return(NULL)
  keys <- names(token_to_display)
  keys <- keys[order(nchar(keys), decreasing = TRUE)]
  parts <- vapply(keys, function(k) {
    esc <- .escape_regex(k)
    if (endsWith(k, .TOKEN_SUFFIX) || any(endsWith(k, .VIEW_CAST_SUFFIXES))) {
      esc
    } else {
      paste0(esc, "(?![0-9a-f])")
    }
  }, character(1L), USE.NAMES = FALSE)
  paste0("(?<![A-Za-z0-9_])(?:", paste(parts, collapse = "|"), ")")
}

.decode_text_with_map <- function(text, token_map, pattern = NULL) {
  if (!is.character(text) || length(text) == 0L || length(token_map) == 0L) {
    return(text)
  }
  if (length(text) == 1L) {
    if (is.na(text) || !grepl(.TOKEN_PREFIX, text, fixed = TRUE)) return(text)
    exact <- token_map[[text]]
    if (!is.null(exact)) return(exact)
    pat <- pattern %||% .compile_token_regex(token_map)
    if (is.null(pat)) return(text)
    m <- gregexpr(pat, text, perl = TRUE)[[1L]]
    if (length(m) == 1L && m[1L] == -1L) return(text)
    lens <- attr(m, "match.length")
    matches <- regmatches(text, list(m))[[1L]]
    repls <- vapply(matches, function(tok) token_map[[tok]] %||% tok, character(1L), USE.NAMES = FALSE)
    # Single-pass manual splice so replacements are never re-scanned.
    out <- character(2L * length(m) + 1L)
    pos <- 1L
    k <- 1L
    for (i in seq_along(m)) {
      start_i <- m[i]
      if (start_i > pos) {
        out[k] <- substr(text, pos, start_i - 1L)
        k <- k + 1L
      }
      out[k] <- repls[i]
      k <- k + 1L
      pos <- start_i + lens[i]
    }
    if (pos <= nchar(text)) {
      out[k] <- substr(text, pos, nchar(text))
    }
    return(paste0(out, collapse = ""))
  }
  has_tok <- !is.na(text) & grepl(.TOKEN_PREFIX, text, fixed = TRUE)
  if (!any(has_tok)) return(text)
  pat <- pattern %||% .compile_token_regex(token_map)
  out <- text
  out[has_tok] <- vapply(text[has_tok], function(s) .decode_text_with_map(s, token_map, pat), character(1L), USE.NAMES = FALSE)
  out
}

.decode_tree_with_map <- function(obj, token_map, skip_keys = .RESULT_STRUCTURAL_KEYS, pattern = NULL) {
  if (length(token_map) == 0L || is.null(obj)) return(obj)
  pat <- pattern %||% .compile_token_regex(token_map)

  walk <- function(val) {
    if (is.null(val)) return(val)
    if (is.character(val)) {
      attrs <- attributes(val)
      res <- .decode_text_with_map(val, token_map, pat)
      if (!is.null(attrs)) attributes(res) <- attrs
      return(res)
    }
    if (is.list(val)) {
      nms <- names(val)
      for (i in seq_along(val)) {
        k <- if (!is.null(nms)) nms[i] else ""
        if (nzchar(k) && k %in% skip_keys) next
        item <- val[[i]]
        if (is.null(item) || is.numeric(item) || is.logical(item)) next
        val[[i]] <- walk(item)
      }
      return(val)
    }
    val
  }
  walk(obj)
}

.hash_arrow_column_fallback <- function(chunked_arr, field) {
  chunks <- list(
    charToRaw(field$name), as.raw(0L),
    charToRaw(field$type$ToString()), as.raw(0L)
  )
  meta <- field$metadata
  if (!is.null(meta) && length(meta) > 0L) {
    for (k in sort(names(meta))) {
      chunks[[length(chunks) + 1L]] <- charToRaw(k)
      chunks[[length(chunks) + 1L]] <- charToRaw("=")
      chunks[[length(chunks) + 1L]] <- charToRaw(as.character(meta[[k]]))
      chunks[[length(chunks) + 1L]] <- as.raw(0L)
    }
  }
  # Hash serialized uncompressed Arrow IPC bytes of the single-column table for deterministic fallback.
  tbl_one <- arrow::arrow_table(col = chunked_arr)
  sink <- arrow::BufferOutputStream$create()
  writer <- arrow::RecordBatchFileWriter$create(sink, tbl_one$schema)
  writer$write_table(tbl_one)
  writer$close()
  chunks[[length(chunks) + 1L]] <- as.raw(sink$finish()$data())
  jasp_blake3_chunks(chunks)
}

.read_feather_cols <- function(path, col_names) {
  rf <- arrow::ReadableFile$create(path)
  on.exit(try(rf$close(), silent = TRUE), add = TRUE)
  arrow::FeatherReader$create(rf)$Read(as.character(col_names))
}

.read_blobs_arrow <- function(col_specs) {
  # col_specs: list of list(path=, blob_col=, out_name=)
  n <- length(col_specs)
  if (n == 0L) return(arrow::arrow_table(schema = arrow::schema()))

  paths <- vapply(col_specs, function(s) s$path, character(1L))
  out_cols <- vector("list", n)
  out_names <- vapply(col_specs, function(s) s$out_name, character(1L))

  for (upath in unique(paths)) {
    idxs <- which(paths == upath)
    want_cols <- unique(vapply(col_specs[idxs], function(s) s$blob_col, character(1L)))
    tbl <- .read_feather_cols(upath, want_cols)
    t_names <- tbl$ColumnNames()
    for (k in idxs) {
      bc <- col_specs[[k]]$blob_col
      if (!(bc %in% t_names)) {
        stop(sprintf("Blob '%s' missing column '%s' (available: %s)",
                     upath, bc, paste(t_names, collapse = ", ")), call. = FALSE)
      }
      out_cols[[k]] <- tbl[[bc]]
    }
  }
  names(out_cols) <- out_names
  do.call(arrow::arrow_table, out_cols)
}

.fingerprints_from_table_v3 <- function(path, manifest, dataset_id, filter_hash) {
  kind <- manifest[["kind"]]
  if (!is.character(kind) || length(kind) != 1L || !(kind %in% c("dataset", "view"))) {
    stop(sprintf("Table manifest '%s' has invalid or missing kind '%s' (expected 'dataset' or 'view')",
                 path, as.character(kind %||% "")), call. = FALSE)
  }
  is_view <- identical(kind, "view")
  if (!is_view && !is.null(manifest[["view"]])) {
    stop(sprintf("Table manifest '%s': kind='dataset' must not carry a 'view' block", path), call. = FALSE)
  }
  if (is_view && !is.null(manifest[["storage"]])) {
    stop(sprintf("Table manifest '%s': kind='view' must not carry a 'storage' block", path), call. = FALSE)
  }

  raw_cols <- manifest[["columns"]]
  if (!is.list(raw_cols)) {
    stop(sprintf("Table manifest '%s' missing 'columns' array", path), call. = FALSE)
  }

  manifest_dir <- dirname(path)
  ds_uid <- as.character(manifest[["dataset_uid"]] %||% "")
  row_rev_str <- as.character(manifest[["row_rev"]] %||% 0L)

  alias <- list()
  token_aliases <- list()
  display_aliases <- list()
  cast_aliases <- list()
  token_to_display <- list()
  column_paths <- list()
  column_blob_cols <- list()
  ordered_fields <- character(length(raw_cols))
  phys_hashes <- list()
  column_metas <- list()
  column_entries <- list()

  for (i in seq_along(raw_cols)) {
    entry <- raw_cols[[i]]
    phys <- as.character(entry[["name"]] %||% "")
    if (!nzchar(phys)) {
      stop(sprintf("Table manifest '%s' column %d missing 'name'", path, i), call. = FALSE)
    }

    if (!is.null(entry[["levels"]]) && !is.null(entry[["levels_blob"]])) {
      stop(sprintf("Table manifest '%s' column '%s': `levels` and `levels_blob` are mutually exclusive",
                   path, phys), call. = FALSE)
    }
    if (is_view) {
      if (!is.null(entry[["storage"]])) {
        stop(sprintf("Table manifest '%s': kind='view' column '%s' must not carry 'storage'", path, phys),
             call. = FALSE)
      }
      if (!is.null(entry[["labels"]])) {
        stop(sprintf("Table manifest '%s': kind='view' column '%s' must not carry 'labels'", path, phys),
             call. = FALSE)
      }
      if (!is.null(entry[["empty_values"]])) {
        stop(sprintf("Table manifest '%s': kind='view' column '%s' must not carry 'empty_values'", path, phys),
             call. = FALSE)
      }
    } else if (!is.null(entry[["view"]])) {
      stop(sprintf("Table manifest '%s': kind='dataset' column '%s' must not carry 'view'", path, phys),
           call. = FALSE)
    }

    blob_col <- entry[["blob_col"]]
    if (!is.character(blob_col) || length(blob_col) != 1L || !nzchar(blob_col)) {
      stop(sprintf("Table manifest '%s' column '%s' missing 'blob_col'", path, phys), call. = FALSE)
    }
    blob_path <- .resolve_manifest_blob_path(
      entry[["blob"]],
      manifest_dir,
      allow_absolute = is_view,
      expected_ext = ".arrow",
      context = sprintf("column '%s' blob", phys)
    )
    if (!is.null(entry[["levels_blob"]])) {
      # Validate levels_blob path eagerly; read JSON lazily on column access (O(1) FDs).
      .resolve_manifest_blob_path(
        entry[["levels_blob"]],
        manifest_dir,
        allow_absolute = is_view,
        expected_ext = ".json",
        context = sprintf("column '%s' levels_blob", phys)
      )
    }

    col_hash <- .norm_nonempty_str(entry[["col_hash"]])
    if (is.null(col_hash)) {
      stop(sprintf("Table manifest '%s' column '%s' missing 'col_hash'", path, phys), call. = FALSE)
    }

    column_paths[[phys]] <- blob_path
    column_blob_cols[[phys]] <- blob_col
    ordered_fields[i] <- phys
    alias[[phys]] <- phys
    phys_hashes[[phys]] <- col_hash
    column_metas[[phys]] <- .column_meta_from_table_column(entry)
    column_entries[[phys]] <- entry

    disp <- column_metas[[phys]][["display_name"]]
    if (!identical(phys, disp)) {
      token_to_display[[phys]] <- disp
    }

    col_view <- if (is.list(entry[["view"]])) entry[["view"]] else NULL
    raw_cast <- if (!is.null(col_view)) .norm_nonempty_str(col_view[["cast"]]) else NULL
    cast_as <- if (!is.null(raw_cast) && raw_cast %in% .VALID_VIEW_CASTS) {
      raw_cast
    } else if (identical(raw_cast, "native")) {
      column_metas[[phys]][["measure"]]
    } else {
      NULL
    }
    if (is.null(cast_as) && is_view) {
      for (suf in .VIEW_CAST_SUFFIXES) {
        if (endsWith(phys, suf)) {
          cast_as <- substring(suf, 2L)
          break
        }
      }
    }

    base_tok <- if (!is.null(col_view)) .norm_nonempty_str(col_view[["source_token"]]) else NULL
    if (is.null(base_tok) && is_view) {
      for (suf in .VIEW_CAST_SUFFIXES) {
        if (endsWith(phys, suf)) {
          base_tok <- substr(phys, 1L, nchar(phys) - nchar(suf))
          break
        }
      }
    }

    if (!is.null(base_tok)) {
      if (!identical(base_tok, disp) && is.null(token_to_display[[base_tok]])) {
        token_to_display[[base_tok]] <- disp
      }
      if (is.null(token_aliases[[base_tok]])) {
        token_aliases[[base_tok]] <- phys
      }
      if (!is.null(cast_as)) {
        if (is.null(cast_aliases[[base_tok]])) cast_aliases[[base_tok]] <- list()
        if (is.null(cast_aliases[[base_tok]][[cast_as]])) cast_aliases[[base_tok]][[cast_as]] <- phys
      }
    }

    if (nzchar(disp)) {
      if (is.null(display_aliases[[disp]])) {
        display_aliases[[disp]] <- phys
      }
      if (!is.null(cast_as)) {
        if (is.null(cast_aliases[[disp]])) cast_aliases[[disp]] <- list()
        if (is.null(cast_aliases[[disp]][[cast_as]])) cast_aliases[[disp]][[cast_as]] <- phys
      }
    }
  }

  for (tk in names(token_aliases)) {
    if (is.null(alias[[tk]])) alias[[tk]] <- token_aliases[[tk]]
  }
  for (disp in names(display_aliases)) {
    if (is.null(alias[[disp]])) alias[[disp]] <- display_aliases[[disp]]
  }

  num_rows <- if (!is.null(manifest[["rows"]])) as.integer(manifest[["rows"]]) else NULL
  base_row_col <- NULL
  base_row_path <- NULL
  base_rows <- num_rows
  base_row_rev <- if (!is.null(manifest[["row_rev"]])) as.integer(manifest[["row_rev"]]) else NULL
  row_h <- NULL

  man_view <- manifest[["view"]]
  if (is_view && is.list(man_view)) {
    rmh <- .norm_nonempty_str(man_view[["row_mask_hash"]])
    if (!is.null(rmh)) row_h <- rmh
    br <- man_view[["base_row"]]
    if (is.list(br)) {
      base_row_col <- .norm_nonempty_str(br[["blob_col"]])
      if (!is.null(.norm_nonempty_str(br[["blob"]]))) {
        base_row_path <- .resolve_manifest_blob_path(
          br[["blob"]],
          manifest_dir,
          allow_absolute = TRUE,
          expected_ext = ".arrow",
          context = "view.base_row.blob"
        )
      }
      if (!is.null(br[["base_rows"]])) base_rows <- as.integer(br[["base_rows"]])
      if (!is.null(br[["base_row_rev"]])) base_row_rev <- as.integer(br[["base_row_rev"]])
    }
  }

  if (is.null(row_h)) {
    row_h <- jasp_blake3_chunks(list(
      charToRaw("jasp-baserow-v1"), as.raw(0L),
      charToRaw(ds_uid), as.raw(0L),
      charToRaw(row_rev_str)
    ))
  }

  col_hashes <- phys_hashes
  for (logical_nm in names(alias)) {
    phys <- alias[[logical_nm]]
    if (!is.null(phys_hashes[[phys]])) col_hashes[[logical_nm]] <- phys_hashes[[phys]]
  }

  .new_fingerprints(
    dataset_id = dataset_id,
    row_structure_hash = row_h,
    filter_hash = filter_hash,
    col_hashes = col_hashes,
    column_aliases = alias,
    token_to_display = token_to_display,
    base_row_column = base_row_col,
    column_paths = column_paths,
    column_blob_cols = column_blob_cols,
    ordered_fields = ordered_fields,
    base_row_path = base_row_path,
    num_rows = num_rows,
    base_rows = base_rows,
    base_row_rev = base_row_rev,
    cast_aliases = cast_aliases,
    column_metas = column_metas,
    column_entries = column_entries,
    manifest_dir = manifest_dir,
    manifest_kind = kind
  )
}

.fingerprints_from_arrow <- function(path, dataset_id = "ds-1", filter_hash = "") {
  if (grepl("\\.json$", path, ignore.case = TRUE)) {
    manifest <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    fmt <- manifest$format_version %||% manifest$format
    if (identical(fmt, .TABLE_FORMAT_VERSION)) {
      return(.fingerprints_from_table_v3(path, manifest, dataset_id, filter_hash))
    }
    stop(sprintf("Unsupported manifest format_version '%s' in '%s' (expected '%s')",
                 as.character(fmt %||% ""), path, .TABLE_FORMAT_VERSION),
         call. = FALSE)
  }

  # Footer-only schema read (never materializes record batches!).
  rf <- arrow::ReadableFile$create(path)
  on.exit(try(rf$close(), silent = TRUE), add = TRUE)
  reader <- arrow::RecordBatchFileReader$create(rf)
  sch <- reader$schema
  fnames <- sch$names

  alias <- list()
  display_aliases <- list()
  token_to_display <- list()
  column_metas <- list()
  base_row_col <- if ("__base_row" %in% fnames) "__base_row" else NULL
  ordered_fields <- setdiff(fnames, base_row_col)

  for (i in seq_along(fnames)) {
    phys <- fnames[i]
    if (!is.null(base_row_col) && identical(phys, base_row_col)) next
    alias[[phys]] <- phys
    fld <- sch$field(i - 1L)
    fmeta <- fld$metadata
    disp <- fmeta[["jasp:display_name"]]
    if (is.character(disp) && length(disp) == 1L && nzchar(disp)) {
      if (is.null(display_aliases[[disp]])) display_aliases[[disp]] <- phys
      if (!identical(phys, disp)) token_to_display[[phys]] <- disp
    }
    column_metas[[phys]] <- .column_meta_from_arrow_field(fld)
  }
  for (disp in names(display_aliases)) {
    if (is.null(alias[[disp]])) alias[[disp]] <- display_aliases[[disp]]
  }

  smeta <- sch$metadata
  row_h <- NULL
  phys_hashes <- NULL
  num_rows <- NULL
  base_row_rev <- NULL

  if (!is.null(smeta) && length(smeta) > 0L) {
    ds_uid <- smeta[["jasp:dataset_uid"]]
    row_rev <- smeta[["jasp:row_rev"]]
    if (!is.null(row_rev) && nzchar(row_rev)) {
      base_row_rev <- suppressWarnings(as.integer(row_rev))
      if (is.na(base_row_rev)) base_row_rev <- NULL
    }
    if (!is.null(ds_uid) && nzchar(ds_uid) && !is.null(row_rev) && nzchar(row_rev)) {
      cand <- list()
      ok <- TRUE
      for (i in seq_along(fnames)) {
        f <- sch$field(i - 1L)
        fmeta <- f$metadata
        if (!is.null(fmeta[["jasp:col_rev"]])) {
          crev <- as.character(fmeta[["jasp:col_rev"]])
          cand[[f$name]] <- jasp_blake3_chunks(list(
            charToRaw("jasp-basecol-v1"), as.raw(0L),
            charToRaw(ds_uid), as.raw(0L),
            charToRaw(row_rev), as.raw(0L),
            charToRaw(f$name), as.raw(0L),
            charToRaw(f$type$ToString()), as.raw(0L),
            charToRaw(crev)
          ))
        } else if (!is.null(fmeta[["jasp:filter_mask_hash"]])) {
          cand[[f$name]] <- as.character(fmeta[["jasp:filter_mask_hash"]])
        } else {
          ok <- FALSE
          break
        }
      }
      if (ok) {
        row_h <- jasp_blake3_chunks(list(
          charToRaw("jasp-baserow-v1"), as.raw(0L),
          charToRaw(ds_uid), as.raw(0L),
          charToRaw(row_rev)
        ))
        phys_hashes <- cand
      }
    }
  }

  if (is.null(phys_hashes) || is.null(row_h)) {
    tbl <- if (identical(as.integer(reader$num_record_batches), 0L)) {
      arrow::arrow_table(schema = sch)
    } else {
      reader$read_table()
    }
    num_rows <- as.integer(tbl$num_rows)
    phys_hashes <- list()
    for (i in seq_along(fnames)) {
      phys_hashes[[fnames[i]]] <- .hash_arrow_column_fallback(tbl[[i]], sch$field(i - 1L))
    }
    rh_chunks <- list(charToRaw(paste0("rows:", num_rows)))
    if (!is.null(base_row_col) && !is.null(phys_hashes[[base_row_col]])) {
      rh_chunks[[length(rh_chunks) + 1L]] <- as.raw(0L)
      rh_chunks[[length(rh_chunks) + 1L]] <- charToRaw("baserow:")
      rh_chunks[[length(rh_chunks) + 1L]] <- charToRaw(phys_hashes[[base_row_col]])
    }
    row_h <- jasp_blake3_chunks(rh_chunks)
  }

  col_hashes <- phys_hashes
  for (logical_nm in names(alias)) {
    phys <- alias[[logical_nm]]
    if (!is.null(phys_hashes[[phys]])) col_hashes[[logical_nm]] <- phys_hashes[[phys]]
  }

  .new_fingerprints(
    dataset_id = dataset_id,
    row_structure_hash = row_h,
    filter_hash = filter_hash,
    col_hashes = col_hashes,
    column_aliases = alias,
    token_to_display = token_to_display,
    base_row_column = base_row_col,
    column_paths = list(),
    column_blob_cols = list(),
    ordered_fields = ordered_fields,
    base_row_path = NULL,
    num_rows = num_rows,
    base_rows = num_rows,
    base_row_rev = base_row_rev,
    column_metas = column_metas
  )
}

.new_fingerprints <- function(dataset_id, row_structure_hash, filter_hash,
                              col_hashes, column_aliases, token_to_display,
                              base_row_column, column_paths, column_blob_cols,
                              ordered_fields, base_row_path,
                              num_rows, base_rows, base_row_rev,
                              cast_aliases = list(),
                              column_metas = list(),
                              column_entries = list(),
                              manifest_dir = NULL,
                              manifest_kind = NULL) {
  fp <- new.env(parent = emptyenv())
  fp$dataset_id <- dataset_id
  fp$row_structure_hash <- row_structure_hash
  fp$filter_hash <- filter_hash
  fp$col_hashes <- col_hashes
  fp$column_aliases <- column_aliases
  fp$cast_aliases <- cast_aliases
  fp$token_to_display <- token_to_display
  fp$base_row_column <- base_row_column
  fp$column_paths <- column_paths
  fp$column_blob_cols <- column_blob_cols
  fp$ordered_fields <- ordered_fields
  fp$base_row_path <- base_row_path
  fp$num_rows <- num_rows
  fp$base_rows <- base_rows
  fp$base_row_rev <- base_row_rev
  fp$column_metas <- column_metas
  fp$.column_entries <- column_entries
  fp$.manifest_dir <- manifest_dir
  fp$.manifest_kind <- manifest_kind
  fp$.levels_cache <- new.env(parent = emptyenv())
  fp$.token_regex <- NULL
  fp$.token_regex_ready <- FALSE

  fp$resolve_physical <- function(col) {
    fp$column_aliases[[col]] %||% col
  }
  fp$column_meta <- function(col) {
    phys <- fp$resolve_physical(as.character(col)[1L])
    cached <- fp$column_metas[[phys]]
    if (!is.null(cached)) return(cached)
    stop(sprintf("Column '%s' not found in dataset '%s'", as.character(col)[1L], fp$dataset_id),
         call. = FALSE)
  }
  fp$column_levels <- function(col) {
    phys <- fp$resolve_physical(as.character(col)[1L])
    if (exists(phys, envir = fp$.levels_cache, inherits = FALSE)) {
      return(get(phys, envir = fp$.levels_cache, inherits = FALSE))
    }
    entry <- fp$.column_entries[[phys]]
    if (is.null(entry)) return(NULL)
    lvls <- .resolve_column_levels(
      entry,
      fp$.manifest_dir,
      allow_absolute = identical(fp$.manifest_kind, "view")
    )
    assign(phys, lvls, envir = fp$.levels_cache)
    lvls
  }
  fp$resolve_cast <- function(col, cast) {
    if (!is.character(col) || length(col) != 1L || !nzchar(col)) return(col)
    if (!is.character(cast) || length(cast) != 1L || !(cast %in% .VALID_VIEW_CASTS)) return(col)
    casts <- fp$cast_aliases[[col]]
    if (is.null(casts)) return(col)
    target <- casts[[cast]]
    if (is.null(target) || identical(fp$resolve_physical(col), target)) return(col)
    target
  }
  fp$display_name <- function(col) {
    fp$token_to_display[[col]] %||% col
  }
  fp$get_token_regex <- function() {
    if (!fp$.token_regex_ready) {
      fp$.token_regex <- .compile_token_regex(fp$token_to_display)
      fp$.token_regex_ready <- TRUE
    }
    fp$.token_regex
  }
  fp$decode_text <- function(text) {
    .decode_text_with_map(text, fp$token_to_display, fp$get_token_regex())
  }
  fp$decode_result_tree <- function(obj) {
    .decode_tree_with_map(obj, fp$token_to_display, pattern = fp$get_token_regex())
  }
  fp$fingerprint_for_columns <- function(columns = NULL) {
    if (is.null(columns)) {
      keys <- sort(names(fp$col_hashes))
    } else {
      keys <- sort(unique(as.character(columns)))
      missing_cols <- setdiff(keys, names(fp$col_hashes))
      if (length(missing_cols) > 0L) {
        stop(sprintf("Column(s) not present in dataset '%s': %s",
                     fp$dataset_id, paste(missing_cols, collapse = ", ")), call. = FALSE)
      }
    }
    chunks <- list(
      charToRaw("jasp-data-v1"), as.raw(0L),
      charToRaw(fp$dataset_id), as.raw(0L),
      charToRaw(fp$row_structure_hash), as.raw(0L),
      charToRaw(fp$filter_hash), as.raw(0L)
    )
    for (col in keys) {
      chunks[[length(chunks) + 1L]] <- charToRaw(col)
      chunks[[length(chunks) + 1L]] <- charToRaw("=")
      chunks[[length(chunks) + 1L]] <- charToRaw(fp$col_hashes[[col]])
      chunks[[length(chunks) + 1L]] <- as.raw(0L)
    }
    jasp_blake3_chunks(chunks)
  }

  class(fp) <- "jasp_fingerprints"
  fp
}

.resolve_num_rows <- function(path, fp) {
  if (!is.null(fp$num_rows)) return(fp$num_rows)
  if (length(fp$column_paths) > 0L) {
    first_blob <- fp$column_paths[[1L]]
    rf <- arrow::ReadableFile$create(first_blob)
    on.exit(try(rf$close(), silent = TRUE), add = TRUE)
    r <- arrow::RecordBatchFileReader$create(rf)
    n <- 0L
    for (i in seq_len(r$num_record_batches)) n <- n + as.integer(r$get_batch(i - 1L)$num_rows)
    fp$num_rows <- n
  } else {
    rf <- arrow::ReadableFile$create(path)
    on.exit(try(rf$close(), silent = TRUE), add = TRUE)
    r <- arrow::RecordBatchFileReader$create(rf)
    n <- 0L
    for (i in seq_len(r$num_record_batches)) n <- n + as.integer(r$get_batch(i - 1L)$num_rows)
    fp$num_rows <- n
  }
  fp$num_rows
}

.materialize_columns_arrow <- function(path, fp, columns, include_row_id = FALSE) {
  # Map logical requested column names -> physical field names while preserving order & deduping.
  phys_cols <- character(0)
  out_names <- character(0)
  seen_phys <- character(0)
  for (logical_nm in columns) {
    phys <- fp$resolve_physical(logical_nm)
    if (!(phys %in% seen_phys)) {
      seen_phys <- c(seen_phys, phys)
      phys_cols <- c(phys_cols, phys)
      out_names <- c(out_names, logical_nm)
    }
  }

  if (length(fp$column_paths) > 0L) {
    specs <- lapply(seq_along(phys_cols), function(i) {
      p <- phys_cols[i]
      list(path = fp$column_paths[[p]], blob_col = fp$column_blob_cols[[p]], out_name = out_names[i])
    })
    has_ext_br <- isTRUE(include_row_id) && !is.null(fp$base_row_column) && !is.null(fp$base_row_path)
    if (has_ext_br) {
      specs <- c(list(list(path = fp$base_row_path, blob_col = fp$base_row_column, out_name = "__row_id")), specs)
    }
    tbl <- .read_blobs_arrow(specs)
    if (isTRUE(include_row_id)) {
      if (has_ext_br) {
        # Ensure __row_id is Int32
        br_arr <- tbl[["__row_id"]]$cast(arrow::int32())
        cols <- lapply(tbl$ColumnNames(), function(nm) if (nm == "__row_id") br_arr else tbl[[nm]])
        names(cols) <- tbl$ColumnNames()
        tbl <- do.call(arrow::arrow_table, cols)
      } else {
        nr <- as.integer(tbl$num_rows)
        br_arr <- arrow::Array$create(seq.int(0L, length.out = nr), type = arrow::int32())
        cols <- c(list("__row_id" = br_arr), stats::setNames(lapply(tbl$ColumnNames(), function(nm) tbl[[nm]]), tbl$ColumnNames()))
        tbl <- do.call(arrow::arrow_table, cols)
      }
    }
    return(tbl)
  }

  # Monolithic Feather / Arrow file
  has_emb_br <- isTRUE(include_row_id) && !is.null(fp$base_row_column) && !(fp$base_row_column %in% phys_cols)
  sel_cols <- if (has_emb_br) c(fp$base_row_column, phys_cols) else phys_cols
  if (length(sel_cols) == 0L) {
    nr <- .resolve_num_rows(path, fp)
    if (isTRUE(include_row_id)) {
      return(arrow::arrow_table("__row_id" = arrow::Array$create(seq.int(0L, length.out = nr), type = arrow::int32())))
    }
    return(arrow::arrow_table(schema = arrow::schema()))
  }
  tbl <- .read_feather_cols(path, sel_cols)
  final_names <- if (has_emb_br) c("__row_id", out_names) else out_names
  cols <- lapply(seq_along(sel_cols), function(i) {
    arr <- tbl[[sel_cols[i]]]
    if (has_emb_br && i == 1L) arr$cast(arrow::int32()) else arr
  })
  names(cols) <- final_names
  if (isTRUE(include_row_id) && !has_emb_br) {
    nr <- as.integer(tbl$num_rows)
    br_arr <- arrow::Array$create(seq.int(0L, length.out = nr), type = arrow::int32())
    cols <- c(list("__row_id" = br_arr), cols)
  }
  do.call(arrow::arrow_table, cols)
}

.normalize_df_columns <- function(df, fp) {
  for (nm in names(df)) {
    if (identical(nm, "__row_id")) next
    vec <- df[[nm]]
    meta <- tryCatch(fp$column_meta(nm), error = function(e) NULL)
    if (!is.null(meta) && identical(meta$data_type, "categorical")) {
      resolved_levels <- tryCatch(fp$column_levels(nm), error = function(e) NULL)
      is_ord <- identical(meta$measure, "ordinal")
      if (!is.null(resolved_levels)) {
        if (is.factor(vec) && identical(levels(vec), resolved_levels)) {
          class(vec) <- if (is_ord) c("ordered", "factor") else "factor"
        } else {
          vec <- factor(as.character(vec), levels = resolved_levels, ordered = is_ord)
        }
      } else if (is.factor(vec)) {
        class(vec) <- if (is_ord) c("ordered", "factor") else "factor"
      }
      df[[nm]] <- vec
    } else if (inherits(vec, "POSIXct")) {
      tz_meta <- if (!is.null(meta)) meta$timezone else NULL
      if (!is.null(tz_meta) && nzchar(tz_meta)) {
        attr(vec, "tzone") <- tz_meta
        df[[nm]] <- vec
      } else {
        cur_tz <- attr(vec, "tzone")
        if (is.null(cur_tz) || length(cur_tz) == 0L || !nzchar(cur_tz[1L])) {
          attr(vec, "tzone") <- "UTC"
          df[[nm]] <- vec
        }
      }
    }
  }
  df
}

#' Construct an enforced column-projected lazy `jasp_dataset_view`.
#' @export
jasp_dataset_view <- function(path, fingerprints, columns) {
  req <- as.character(columns)
  seen <- character(0)
  for (col_nm in req) {
    if (is.null(fingerprints$col_hashes[[col_nm]])) {
      stop(sprintf("Column '%s' not found in dataset '%s'", col_nm, fingerprints$dataset_id), call. = FALSE)
    }
    if (!(col_nm %in% seen)) seen <- c(seen, col_nm)
  }

  v <- new.env(parent = emptyenv())
  v$.path <- path
  v$.fingerprints <- fingerprints
  v$dataset_id <- fingerprints$dataset_id
  v$columns <- seen
  v$fingerprint <- fingerprints$fingerprint_for_columns(seen)
  v$num_cols <- length(seen)
  v$base_row_rev <- fingerprints$base_row_rev
  v$base_row_path <- fingerprints$base_row_path

  makeActiveBinding("num_rows", function() .resolve_num_rows(v$.path, v$.fingerprints), v)
  makeActiveBinding("base_rows", function() v$.fingerprints$base_rows %||% v$num_rows, v)

  v$display_name <- function(column) v$.fingerprints$display_name(column)
  v$decode_text  <- function(text) v$.fingerprints$decode_text(text)
  v$column_meta  <- function(column) {
    col_str <- as.character(column)[1L]
    phys <- v$.fingerprints$resolve_physical(col_str)
    allowed_phys <- vapply(v$columns, v$.fingerprints$resolve_physical, character(1L), USE.NAMES = FALSE)
    if (!(col_str %in% v$columns) && !(phys %in% allowed_phys)) {
      stop(structure(
        list(message = sprintf("Cannot inspect column_meta('%s') outside projected DatasetView [%s]",
                               col_str, paste(v$columns, collapse = ", "))),
        class = c("jasp_projection_error", "error", "condition")
      ))
    }
    v$.fingerprints$column_meta(col_str)
  }

  v$select <- function(cols) {
    req2 <- as.character(cols)
    disallowed <- setdiff(req2, v$columns)
    if (length(disallowed) > 0L) {
      stop(structure(
        list(message = sprintf("Cannot select column(s) [%s] outside projected DatasetView [%s]",
                               paste(disallowed, collapse = ", "),
                               paste(v$columns, collapse = ", "))),
        class = c("jasp_projection_error", "error", "condition")
      ))
    }
    jasp_dataset_view(v$.path, v$.fingerprints, req2)
  }

  v$to_arrow <- function(include_row_id = FALSE) {
    .materialize_columns_arrow(v$.path, v$.fingerprints, v$columns, include_row_id = include_row_id)
  }

  v$to_data_frame <- function(include_row_id = FALSE) {
    tbl <- v$to_arrow(include_row_id = include_row_id)
    if (tbl$num_columns == 0L) {
      return(structure(list(), class = "data.frame", row.names = c(NA_integer_, as.integer(v$num_rows))))
    }
    .normalize_df_columns(as.data.frame(tbl), v$.fingerprints)
  }

  v$to_tibble <- function(include_row_id = FALSE) {
    df <- v$to_data_frame(include_row_id = include_row_id)
    if (requireNamespace("tibble", quietly = TRUE)) tibble::as_tibble(df) else df
  }

  v$base_row_ids <- function() {
    brc <- v$.fingerprints$base_row_column
    if (is.null(brc)) return(NULL)
    if (!is.null(v$.fingerprints$base_row_path)) {
      tbl <- arrow::read_feather(v$.fingerprints$base_row_path, as_data_frame = FALSE)
      return(as.integer(tbl[[brc]]$as_vector()))
    }
    tbl <- .read_feather_cols(v$.path, brc)
    as.integer(tbl[[brc]]$as_vector())
  }

  class(v) <- "jasp_dataset_view"
  v
}

#' Construct a `jasp_dataset` backed by a `jasp-table-v3` JSON manifest (`dataset` or `view`)
#' or standalone Arrow/Feather file.
#' @export
jasp_dataset <- function(path, fingerprints = NULL, dataset_id = "ds-1", filter_hash = "") {
  norm_path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  fp <- fingerprints %||% .fingerprints_from_arrow(norm_path, dataset_id = dataset_id, filter_hash = filter_hash)

  ds <- new.env(parent = emptyenv())
  ds$.path <- norm_path
  ds$path <- norm_path
  ds$fingerprints <- fp
  ds$dataset_id <- fp$dataset_id
  ds$columns <- names(fp$col_hashes)
  ds$fingerprint <- fp$fingerprint_for_columns(NULL)
  ds$base_row_rev <- fp$base_row_rev
  ds$base_row_path <- fp$base_row_path

  makeActiveBinding("display_columns", function() {
    ord <- if (length(fp$ordered_fields) > 0L) fp$ordered_fields else names(fp$col_hashes)
    vapply(ord, fp$display_name, character(1L), USE.NAMES = FALSE)
  }, ds)
  makeActiveBinding("num_rows", function() .resolve_num_rows(ds$.path, fp), ds)
  makeActiveBinding("num_cols", function() {
    if (length(fp$ordered_fields) > 0L) length(fp$ordered_fields)
    else length(unique(unlist(fp$column_aliases, use.names = FALSE)))
  }, ds)
  makeActiveBinding("base_rows", function() fp$base_rows %||% ds$num_rows, ds)

  ds$display_name <- function(column) fp$display_name(column)
  ds$column_meta  <- function(column) fp$column_meta(column)
  ds$resolve_cast <- function(column, cast) fp$resolve_cast(column, cast)
  ds$decode_text  <- function(text) fp$decode_text(text)
  ds$decode_result_tree <- function(obj) fp$decode_result_tree(obj)

  ds$select <- function(columns) {
    cols <- as.character(columns)
    # Salsa dynamic read-tracking hook: record accessed columns when called inside a tracked step.
    .record_dataset_col_reads(ds$dataset_id, cols)
    jasp_dataset_view(ds$.path, fp, cols)
  }

  ds$to_arrow <- function(include_row_id = FALSE) {
    .record_dataset_read_all(ds$dataset_id)
    ord <- if (length(fp$ordered_fields) > 0L) fp$ordered_fields else names(fp$col_hashes)
    .materialize_columns_arrow(ds$.path, fp, ord, include_row_id = include_row_id)
  }

  ds$to_data_frame <- function(include_row_id = FALSE, display_names = FALSE) {
    tbl <- ds$to_arrow(include_row_id = include_row_id)
    if (tbl$num_columns == 0L) {
      return(structure(list(), class = "data.frame", row.names = c(NA_integer_, as.integer(ds$num_rows))))
    }
    df <- .normalize_df_columns(as.data.frame(tbl), fp)
    if (isTRUE(display_names) && length(fp$token_to_display) > 0L) {
      used <- character(0)
      new_names <- names(df)
      for (i in seq_along(new_names)) {
        col <- new_names[i]
        if (identical(col, "__row_id")) {
          used <- c(used, col)
          next
        }
        disp <- fp$display_name(col)
        cand <- disp
        suffix <- 2L
        while (cand %in% used) {
          cand <- paste0(disp, "_", suffix)
          suffix <- suffix + 1L
        }
        used <- c(used, cand)
        new_names[i] <- cand
      }
      names(df) <- new_names
    }
    df
  }

  ds$to_tibble <- function(include_row_id = FALSE, display_names = FALSE) {
    df <- ds$to_data_frame(include_row_id = include_row_id, display_names = display_names)
    if (requireNamespace("tibble", quietly = TRUE)) tibble::as_tibble(df) else df
  }

  class(ds) <- "jasp_dataset"
  ds
}

#' Convenience helper (mainly for tests): write a data.frame to Arrow IPC and open as `jasp_dataset`.
#' @export
jasp_dataset_from_df <- function(df, path, dataset_id = "test-ds", filter_hash = "") {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_feather(df, path, compression = "lz4")
  jasp_dataset(path, dataset_id = dataset_id, filter_hash = filter_hash)
}

#' Uniformly resolve a `jasp_dataset` or `jasp_dataset_view` from single- or multi-dataset inputs.
#'
#' @param datasets A `jasp_dataset`, `jasp_dataset_view`, named/unnamed list of datasets
#'   (as passed to `input_mode = "multi"` analyses), or `NULL`.
#' @param slot Optional character slot name (e.g. `"data"`, `"predictionData"`, `"trainedModel"`).
#' @param index Optional 1-based fallback index (default `1L`) used only when `fallback_first = TRUE`.
#' @param fallback_first Logical; defaults to `is.null(slot)` so requesting an absent optional
#'   named slot returns `NULL` cleanly instead of falling back to the primary dataset
#'   (including when `datasets` is a bare single `jasp_dataset` or `jasp_dataset_view`).
#' @return A `jasp_dataset`, `jasp_dataset_view`, or `NULL`.
#' @export
jasp_resolve_dataset <- function(datasets,
                                 slot = NULL,
                                 index = 1L,
                                 fallback_first = is.null(slot)) {
  if (is.null(datasets)) return(NULL)
  if (inherits(datasets, "jasp_dataset") || inherits(datasets, "jasp_dataset_view")) {
    if (!is.null(slot) && !isTRUE(fallback_first)) {
      return(NULL)
    }
    return(datasets)
  }
  if (!is.list(datasets) || is.data.frame(datasets) || length(datasets) == 0L) {
    return(NULL)
  }

  is_ds <- function(x) {
    !is.null(x) && (inherits(x, "jasp_dataset") || inherits(x, "jasp_dataset_view"))
  }

  if (!is.null(slot)) {
    slot_s <- if (length(slot) > 0L && !is.na(slot[1L])) as.character(slot)[1L] else ""
    if (nzchar(slot_s)) {
      nms <- names(datasets)
      if (!is.null(nms) && (slot_s %in% nms)) {
        cand <- datasets[[slot_s]]
        if (is_ds(cand)) return(cand)
      }
    }
    if (!isTRUE(fallback_first)) return(NULL)
  }

  if (!isTRUE(fallback_first) || is.null(index) || length(index) == 0L || is.na(index[1L])) {
    return(NULL)
  }
  idx_num <- suppressWarnings(as.numeric(index)[1L])
  if (is.na(idx_num) || !is.finite(idx_num) || idx_num != trunc(idx_num)) {
    return(NULL)
  }
  idx <- as.integer(idx_num)
  if (idx < 1L || idx > length(datasets)) return(NULL)
  cand <- datasets[[idx]]
  if (is_ds(cand)) cand else NULL
}
