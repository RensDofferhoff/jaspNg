# Chunked, gzip-compressed, base64-encoded artifact dataset serialization for
# persisting fitted models or structured R artifacts through `report$output_dataset()`.

.ARTIFACT_REQUIRED_COLS <- c("chunk_index", "total_chunks", "format", "meta_json", "payload")

#' Encode an R object into a chunked `data.frame` suitable for `report$output_dataset()`.
#'
#' Strips local formula/term environments via `jasp_strip_model_env()`, asserts that no
#' unserializable external pointers or connections remain (`!jasp_has_externalptr()`),
#' serializes and gzip-compresses the payload, base64-encodes it, and splits it into
#' fixed-size UTF-8 text chunks.
#'
#' @param obj Any serializable R object (e.g., fitted model or list).
#' @param format Non-empty format identifier string (default `"jasp-artifact-v1"`).
#' @param meta Optional named list of JSON-serializable metadata.
#' @param chunk_size Positive integer maximum characters per base64 payload chunk
#'   (default `16000L`).
#' @return A `data.frame` with columns `chunk_index`, `total_chunks`, `format`,
#'   `meta_json`, and `payload`.
#' @export
jasp_encode_artifact_dataset <- function(obj,
                                         format = "jasp-artifact-v1",
                                         meta = list(),
                                         chunk_size = 16000L) {
  if (!is.character(format) || length(format) != 1L || is.na(format) || !nzchar(trimws(format))) {
    stop("jasp_encode_artifact_dataset: `format` must be a non-empty character scalar.", call. = FALSE)
  }
  fmt_str <- as.character(format)[1L]

  cs_num <- suppressWarnings(as.numeric(chunk_size)[1L])
  if (is.null(chunk_size) || length(chunk_size) != 1L || is.na(cs_num) ||
      !is.finite(cs_num) || cs_num < 1 || cs_num != trunc(cs_num) ||
      cs_num > .Machine$integer.max) {
    stop("jasp_encode_artifact_dataset: `chunk_size` must be a positive integer scalar.", call. = FALSE)
  }
  cs <- as.integer(cs_num)

  if (is.null(meta)) {
    meta_clean <- structure(list(), names = character(0))
  } else {
    meta_clean <- .sanitize_json_object(meta, arg_name = "meta")
  }
  meta_json_str <- jasp_to_json(meta_clean)

  clean_obj <- jasp_strip_model_env(obj)
  if (jasp_has_externalptr(clean_obj)) {
    stop(
      "jasp_encode_artifact_dataset: `obj` contains an unserializable external pointer, weak reference, or connection.",
      call. = FALSE
    )
  }

  raw_ser <- serialize(clean_obj, connection = NULL)
  raw_gz <- memCompress(raw_ser, type = "gzip")
  b64 <- gsub("[\\r\\n]+", "", jsonlite::base64_enc(raw_gz), perl = TRUE)

  n_chars <- nchar(b64, type = "bytes")
  if (n_chars == 0L) {
    chunks <- ""
  } else {
    starts <- seq.int(1L, n_chars, by = cs)
    ends <- pmin(starts + cs - 1L, n_chars)
    chunks <- substring(b64, starts, ends)
  }

  total_chunks <- as.integer(length(chunks))
  data.frame(
    chunk_index  = seq_len(total_chunks),
    total_chunks = rep.int(total_chunks, total_chunks),
    format       = rep.int(fmt_str, total_chunks),
    meta_json    = rep.int(meta_json_str, total_chunks),
    payload      = chunks,
    stringsAsFactors = FALSE
  )
}

#' Decode an artifact dataset created by `jasp_encode_artifact_dataset()`.
#'
#' Accepts a `jasp_dataset`, `jasp_dataset_view` (environment or list exposing
#' `to_data_frame()`, and optionally `display_name()`), or plain `data.frame`.
#' Normalizes column names via `display_name()` when available so D11-encoded artifact
#' datasets decode cleanly, then validates schema, chunk completeness, format matching,
#' base64 integrity, gzip decompression, and safe unserialization.
#'
#' @param ds A `jasp_dataset`, `jasp_dataset_view`, list/environment with `to_data_frame()`
#'   (and optional `display_name()`), or `data.frame`.
#' @param expected_format Optional character scalar (or vector of allowed format strings)
#'   that `format` must match.
#' @return A named list `list(object = ..., format = ..., meta = ...)`.
#' @export
jasp_decode_artifact_dataset <- function(ds, expected_format = NULL) {
  if (is.null(ds)) {
    stop("jasp_decode_artifact_dataset: `ds` must be a jasp_dataset, jasp_dataset_view, or data.frame.",
         call. = FALSE)
  }

  req_cols <- .ARTIFACT_REQUIRED_COLS
  disp_fn <- NULL
  normalize_col_name <- function(col_name, fn) {
    d <- col_name
    if (is.function(fn)) {
      res <- tryCatch(fn(col_name), error = function(e) NULL)
      if (is.character(res) && length(res) == 1L && !is.na(res) && nzchar(res)) {
        d <- res
      }
    }
    if (is.character(d) && length(d) == 1L && !is.na(d) && startsWith(d, .TOKEN_PREFIX)) {
      dec <- decode_jasp_token(d)
      if (!is.null(dec) && nzchar(dec)) d <- dec
    }
    d
  }

  if (is.data.frame(ds)) {
    df <- ds
  } else if ((is.environment(ds) || is.list(ds)) && is.function(ds[["to_data_frame"]])) {
    disp_fn <- tryCatch(ds[["display_name"]], error = function(e) NULL)
    if (!is.function(disp_fn)) disp_fn <- NULL

    ds_cols <- tryCatch(ds[["columns"]], error = function(e) NULL)
    if (is.function(ds[["select"]]) && is.character(ds_cols) && length(ds_cols) > 0L) {
      if (all(req_cols %in% ds_cols)) {
        df <- ds$select(req_cols)$to_data_frame()
      } else if (!is.null(disp_fn)) {
        ds_disp <- vapply(ds_cols, normalize_col_name, character(1L),
                          fn = disp_fn, USE.NAMES = FALSE)
        if (all(req_cols %in% ds_disp)) {
          sel_cols <- ds_cols[match(req_cols, ds_disp)]
          df <- ds$select(sel_cols)$to_data_frame()
        } else {
          df <- ds$to_data_frame()
        }
      } else {
        df <- ds$to_data_frame()
      }
    } else {
      df <- ds$to_data_frame()
    }
  } else {
    stop("jasp_decode_artifact_dataset: `ds` must be a jasp_dataset, jasp_dataset_view, or data.frame.",
         call. = FALSE)
  }

  if (!is.data.frame(df)) {
    stop("jasp_decode_artifact_dataset: `ds$to_data_frame()` did not return a data.frame.",
         call. = FALSE)
  }

  if (!is.null(disp_fn) && length(names(df)) > 0L) {
    norm_names <- vapply(names(df), normalize_col_name, character(1L),
                         fn = disp_fn, USE.NAMES = FALSE)
    if (anyDuplicated(norm_names) > 0L) {
      used <- character(0)
      for (i in seq_along(norm_names)) {
        base_nm <- norm_names[i]
        cand <- base_nm
        suffix <- 2L
        while (cand %in% used) {
          cand <- paste0(base_nm, "_", suffix)
          suffix <- suffix + 1L
        }
        used <- c(used, cand)
        norm_names[i] <- cand
      }
    }
    names(df) <- norm_names
  }

  missing_cols <- setdiff(req_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(sprintf(
      "jasp_decode_artifact_dataset: artifact dataset is missing required column(s): %s.",
      paste(missing_cols, collapse = ", ")
    ), call. = FALSE)
  }

  if (nrow(df) == 0L) {
    stop("jasp_decode_artifact_dataset: artifact dataset contains 0 rows.", call. = FALSE)
  }

  idx_num <- jasp_to_numeric(df[["chunk_index"]])
  tot_num <- jasp_to_numeric(df[["total_chunks"]])

  if (anyNA(idx_num) || any(!is.finite(idx_num)) || any(idx_num != trunc(idx_num)) || any(idx_num < 1)) {
    stop("jasp_decode_artifact_dataset: `chunk_index` must contain positive integers without missing values.",
         call. = FALSE)
  }
  if (anyNA(tot_num) || any(!is.finite(tot_num)) || any(tot_num != trunc(tot_num)) || any(tot_num < 1)) {
    stop("jasp_decode_artifact_dataset: `total_chunks` must contain positive integers without missing values.",
         call. = FALSE)
  }

  idx <- as.integer(idx_num)
  tot <- as.integer(tot_num)
  u_tot <- unique(tot)
  if (length(u_tot) != 1L) {
    stop("jasp_decode_artifact_dataset: inconsistent `total_chunks` values across rows.",
         call. = FALSE)
  }
  expected_total <- u_tot[1L]

  if (anyDuplicated(idx) > 0L) {
    stop("jasp_decode_artifact_dataset: duplicate `chunk_index` entries detected.", call. = FALSE)
  }

  expected_seq <- seq_len(expected_total)
  if (length(idx) != expected_total || !identical(sort(idx), expected_seq)) {
    missing_idx <- setdiff(expected_seq, idx)
    extra_idx <- setdiff(idx, expected_seq)
    parts <- character(0)
    if (length(missing_idx) > 0L) {
      parts <- c(parts, sprintf("missing chunk(s): %s", paste(missing_idx, collapse = ", ")))
    }
    if (length(extra_idx) > 0L) {
      parts <- c(parts, sprintf("unexpected chunk(s): %s", paste(extra_idx, collapse = ", ")))
    }
    stop(sprintf(
      "jasp_decode_artifact_dataset: incomplete or invalid chunk sequence (expected 1..%d; %s).",
      expected_total, paste(parts, collapse = "; ")
    ), call. = FALSE)
  }

  ord <- order(idx)

  fmt_vec <- as.character(df[["format"]][ord])
  if (anyNA(fmt_vec) || any(!nzchar(trimws(fmt_vec)))) {
    stop("jasp_decode_artifact_dataset: `format` contains missing or empty values.", call. = FALSE)
  }
  u_fmt <- unique(fmt_vec)
  if (length(u_fmt) != 1L) {
    stop("jasp_decode_artifact_dataset: inconsistent `format` values across chunks.", call. = FALSE)
  }
  actual_format <- u_fmt[1L]

  if (!is.null(expected_format)) {
    exp_fmts <- as.character(expected_format)
    exp_fmts <- exp_fmts[!is.na(exp_fmts) & nzchar(exp_fmts)]
    if (length(exp_fmts) > 0L && !(actual_format %in% exp_fmts)) {
      stop(sprintf(
        "jasp_decode_artifact_dataset: unexpected artifact format '%s' (expected %s).",
        actual_format, paste(sprintf("'%s'", exp_fmts), collapse = " or ")
      ), call. = FALSE)
    }
  }

  meta_vec <- as.character(df[["meta_json"]][ord])
  non_empty_meta <- unique(meta_vec[!is.na(meta_vec) & nzchar(trimws(meta_vec))])
  if (length(non_empty_meta) > 1L) {
    stop("jasp_decode_artifact_dataset: inconsistent `meta_json` values across chunks.", call. = FALSE)
  }
  if (length(non_empty_meta) == 0L) {
    meta <- list()
  } else {
    meta <- tryCatch(
      jsonlite::fromJSON(non_empty_meta[1L], simplifyVector = FALSE),
      error = function(e) {
        stop(sprintf("jasp_decode_artifact_dataset: invalid `meta_json`: %s", conditionMessage(e)),
             call. = FALSE)
      }
    )
    if (!is.list(meta)) {
      stop("jasp_decode_artifact_dataset: `meta_json` must decode to a JSON object.", call. = FALSE)
    }
    if (length(meta) == 0L) meta <- list()
  }

  payload_raw <- df[["payload"]][ord]
  if (anyNA(payload_raw)) {
    stop("jasp_decode_artifact_dataset: `payload` contains missing (NA) chunk(s).", call. = FALSE)
  }
  b64_full <- gsub("[\\r\\n\\s]+", "", paste0(as.character(payload_raw), collapse = ""), perl = TRUE)
  if (!nzchar(b64_full)) {
    stop("jasp_decode_artifact_dataset: `payload` is empty.", call. = FALSE)
  }
  if ((nchar(b64_full, type = "bytes") %% 4L) != 0L ||
      !grepl("^[A-Za-z0-9+/]+={0,2}$", b64_full, perl = TRUE)) {
    stop("jasp_decode_artifact_dataset: `payload` is not valid base64.", call. = FALSE)
  }

  raw_gz <- tryCatch(
    jsonlite::base64_dec(b64_full),
    error = function(e) {
      stop(sprintf("jasp_decode_artifact_dataset: failed to base64-decode payload: %s",
                   conditionMessage(e)), call. = FALSE)
    }
  )
  raw_ser <- tryCatch(
    memDecompress(raw_gz, type = "gzip"),
    error = function(e) {
      stop(sprintf("jasp_decode_artifact_dataset: failed to gzip-decompress payload: %s",
                   conditionMessage(e)), call. = FALSE)
    }
  )
  obj <- tryCatch(
    unserialize(raw_ser),
    error = function(e) {
      stop(sprintf("jasp_decode_artifact_dataset: failed to unserialize payload: %s",
                   conditionMessage(e)), call. = FALSE)
    }
  )

  list(
    object = obj,
    format = actual_format,
    meta   = meta
  )
}
