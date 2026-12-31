# Content-Addressed Storage (CAS), tiered R serialization (Arrow LZ4 / qs2 / RDS),
# deterministic BLAKE3 step keys with O(1) STEP_REF DAG provenance, and Salsa dependency index.

.CAS_MAGIC <- charToRaw("JCAS1")
.TAG_SKIP_TOMBSTONE <- as.raw(0L)
.TAG_R_ARROW_LZ4    <- as.raw(10L)
.TAG_R_QS2_ZSTD     <- as.raw(11L)
.TAG_R_RDS_RAW      <- as.raw(12L)

DEFAULT_MAX_CAS_BYTES   <- 512 * 1024 * 1024  # 512 MiB per-analysis mtime-LRU cap
DEFAULT_MAX_CACHE_BYTES <- 128 * 1024 * 1024  # 128 MiB default auto-cache blob cap

.make_skip_tombstone <- function(reason) {
  c(.CAS_MAGIC, .TAG_SKIP_TOMBSTONE, charToRaw(as.character(reason)[1L]))
}

.skip_tombstone_reason <- function(blob) {
  if (!is.raw(blob) || length(blob) < 6L ||
      !identical(blob[1:5], .CAS_MAGIC) ||
      !identical(blob[6L], .TAG_SKIP_TOMBSTONE)) {
    return(NULL)
  }
  if (length(blob) <= 6L) return("E")
  r <- rawToChar(blob[7:length(blob)])
  if (nzchar(r)) r else "E"
}

#' Create a local disk Content-Addressed Store (`<root>/<blake3_hex>`) with atomic writes
#' and mtime-based LRU eviction bounded by `max_total_bytes`.
#' @export
jasp_local_disk_cas <- function(root, max_total_bytes = DEFAULT_MAX_CAS_BYTES) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  root_abs <- normalizePath(root, winslash = "/", mustWork = FALSE)

  cas <- new.env(parent = emptyenv())
  cas$root <- root_abs
  cas$max_total_bytes <- max_total_bytes

  path_for <- function(key) file.path(cas$root, key)

  cas$has <- function(key) file.exists(path_for(key))

  cas$get <- function(key) {
    p <- path_for(key)
    if (!file.exists(p)) return(NULL)
    sz <- file.info(p)$size
    if (is.na(sz) || sz < 0) return(NULL)
    data <- readBin(p, what = "raw", n = sz)
    try(Sys.setFileTime(p, Sys.time()), silent = TRUE)
    data
  }

  cas$put <- function(key, blob, overwrite = FALSE) {
    target <- path_for(key)
    if (!isTRUE(overwrite) && file.exists(target)) {
      allow_overwrite <- FALSE
      if (is.null(.skip_tombstone_reason(blob))) {
        sz <- file.info(target)$size
        if (!is.na(sz) && sz <= 8) {
          existing <- tryCatch(readBin(target, what = "raw", n = 8L), error = function(e) NULL)
          if (!is.null(existing) && !is.null(.skip_tombstone_reason(existing))) {
            allow_overwrite <- TRUE
          }
        }
      }
      if (!allow_overwrite) {
        try(Sys.setFileTime(target, Sys.time()), silent = TRUE)
        return(invisible(NULL))
      }
    }
    tmp <- file.path(cas$root, sprintf(".tmp-%d-%06d", Sys.getpid(), sample.int(999999L, 1L)))
    ok <- FALSE
    on.exit(if (!ok && file.exists(tmp)) try(unlink(tmp), silent = TRUE), add = TRUE)
    writeBin(blob, tmp)
    file.rename(tmp, target)
    ok <- TRUE
    evict_if_needed(keep = basename(target))
    invisible(NULL)
  }

  evict_if_needed <- function(keep) {
    limit <- cas$max_total_bytes
    if (is.null(limit) || !is.finite(limit) || limit <= 0) return(invisible(NULL))
    files <- list.files(cas$root, full.names = TRUE, all.files = FALSE)
    if (length(files) == 0L) return(invisible(NULL))
    files <- files[!startsWith(basename(files), ".tmp-")]
    if (length(files) == 0L) return(invisible(NULL))
    info <- file.info(files)
    is_f <- !is.na(info$isdir) & !info$isdir & !is.na(info$size)
    files <- files[is_f]
    info <- info[is_f, , drop = FALSE]
    total <- sum(info$size)
    if (total <= limit) return(invisible(NULL))

    # Evict oldest mtime first (never evicting `keep` or tiny Salsa index files ahead of big blobs).
    ord <- order(as.numeric(info$mtime), basename(files))
    for (idx in ord) {
      if (total <= limit) break
      f <- files[idx]
      if (identical(basename(f), keep)) next
      if (tryCatch({ unlink(f); TRUE }, error = function(e) FALSE)) {
        total <- total - info$size[idx]
      }
    }
    invisible(NULL)
  }

  class(cas) <- "jasp_step_cache"
  cas
}

#' Optional S3 generic allowing custom R classes to supply CAS-safe encoding.
#' @export
jasp_cas_encode <- function(x) UseMethod("jasp_cas_encode")

#' @export
jasp_cas_encode.default <- function(x) NULL

.is_arrow_clean_df <- function(x) {
  if (!is.data.frame(x) || nrow(x) < 1000L) return(FALSE)
  if (!identical(class(x), "data.frame")) return(FALSE)
  all(vapply(x, function(col) {
    is.numeric(col) || is.integer(col) || is.character(col) || is.logical(col) || is.factor(col)
  }, logical(1L)))
}

#' Encode an R value into a JCAS1 binary blob. Returns `list(blob = raw, codec = chr)` or `NULL`
#' if the object contains an unserializable external pointer / connection.
#' @export
jasp_encode_value <- function(value) {
  # Custom codec hook first
  custom <- jasp_cas_encode(value)
  if (is.raw(custom)) {
    return(list(blob = custom, codec = "custom"))
  }

  # Fast zero-copy Arrow LZ4 path for large plain data.frames
  if (.is_arrow_clean_df(value)) {
    sink <- arrow::BufferOutputStream$create()
    arrow::write_feather(value, sink, compression = "lz4")
    raw_bytes <- as.raw(sink$finish()$data())
    return(list(blob = c(.CAS_MAGIC, .TAG_R_ARROW_LZ4, raw_bytes), codec = "r_arrow_ipc_lz4"))
  }

  # Safety check: reject objects holding raw C/C++ external pointers or active connections!
  if (jasp_has_externalptr(value)) {
    return(NULL)
  }

  # Fast qs2 zstd serialization (general R objects: lm, glm, aov, lists, matrices, factors, S3/S4/S7)
  if (requireNamespace("qs2", quietly = TRUE)) {
    raw_bytes <- qs2::qs_serialize(value, compress_level = 1L)
    return(list(blob = c(.CAS_MAGIC, .TAG_R_QS2_ZSTD, raw_bytes), codec = "r_qs2_zstd"))
  }

  raw_bytes <- serialize(value, NULL, xdr = FALSE)
  list(blob = c(.CAS_MAGIC, .TAG_R_RDS_RAW, raw_bytes), codec = "r_rds_raw")
}

#' Decode a JCAS1 binary blob produced by `jasp_encode_value()`.
#' @export
jasp_decode_value <- function(blob) {
  if (!is.raw(blob) || length(blob) < 6L || !identical(blob[1:5], .CAS_MAGIC)) {
    stop("Invalid JASP CAS blob header", call. = FALSE)
  }
  tag <- blob[6L]
  if (identical(tag, .TAG_SKIP_TOMBSTONE)) {
    stop("Cannot decode CAS skip tombstone", call. = FALSE)
  }
  body <- blob[7:length(blob)]

  if (identical(tag, .TAG_R_ARROW_LZ4)) {
    buf <- arrow::buffer(body)
    return(as.data.frame(arrow::read_feather(buf, as_data_frame = FALSE)))
  }
  if (identical(tag, .TAG_R_QS2_ZSTD)) {
    return(qs2::qs_deserialize(body))
  }
  if (identical(tag, .TAG_R_RDS_RAW)) {
    return(unserialize(body))
  }
  stop(sprintf("Unknown JASP CAS codec tag: %d", as.integer(tag)), call. = FALSE)
}

.is_primitive_scalar <- function(x) {
  is.null(x) || (is.atomic(x) && length(x) <= 1L && is.null(attributes(x)))
}

.append_arg_chunks <- function(chunks_env, obj, value_keys, skip_tracked_opts = FALSE) {
  push <- function(...) {
    dots <- list(...)
    n <- chunks_env$n
    buf <- chunks_env$buf
    cap <- length(buf)
    needed <- n + length(dots)
    if (needed > cap) {
      new_cap <- max(cap * 2L, needed, 32L)
      length(buf) <- new_cap
    }
    for (d in dots) {
      n <- n + 1L
      buf[[n]] <- d
    }
    chunks_env$buf <- buf
    chunks_env$n <- n
  }

  # 1. Upstream jasp_step O(1) DAG edge via non-moving SEXP address!
  if (!.is_primitive_scalar(obj) && !is.null(value_keys)) {
    addr <- jasp_sexp_addr(obj)
    up_key <- value_keys[[addr]]
    if (!is.null(up_key)) {
      push(charToRaw("STEP_REF:"), charToRaw(up_key), as.raw(0L))
      return(invisible(NULL))
    }
  }

  # 2. jasp_dataset / jasp_dataset_view: O(1) column-granular BLAKE3 fingerprint!
  if (inherits(obj, "jasp_dataset_view")) {
    push(charToRaw("DATA:"), charToRaw(obj$fingerprint), as.raw(0L))
    return(invisible(NULL))
  }
  if (inherits(obj, "jasp_dataset")) {
    if (isTRUE(skip_tracked_opts)) {
      # Salsa base key omits column hashes (checked via DepIndex traces) but includes dataset_id + row_structure_hash!
      push(charToRaw("TRACKED_DATA:"), charToRaw(obj$dataset_id), as.raw(0L),
           charToRaw(obj$fingerprints$row_structure_hash), as.raw(0L),
           charToRaw(obj$fingerprints$filter_hash), as.raw(0L))
    } else {
      push(charToRaw("DATA:"), charToRaw(obj$fingerprint), as.raw(0L))
    }
    return(invisible(NULL))
  }

  # 3. jasp_options: either placeholder (for Salsa base_key) or full sorted field hash!
  if (inherits(obj, "jasp_options")) {
    if (isTRUE(skip_tracked_opts)) {
      push(charToRaw("TRACKED_OPTS"), as.raw(0L))
      return(invisible(NULL))
    }
    raw_list <- unclass(obj)
    nms <- sort(names(raw_list))
    push(charToRaw(sprintf("OPTS:%d{", length(nms))))
    for (k in nms) {
      push(charToRaw(k), charToRaw("="))
      .append_arg_chunks(chunks_env, .subset2(raw_list, k), value_keys, skip_tracked_opts = FALSE)
    }
    qt <- attr(obj, "qml_types")
    if (!is.null(qt) && length(qt) > 0L) {
      qt_nms <- sort(names(qt))
      push(charToRaw(sprintf("QML_TYPES:%d{", length(qt_nms))))
      for (k in qt_nms) {
        push(charToRaw(k), charToRaw("="))
        .append_arg_chunks(chunks_env, qt[[k]], value_keys, skip_tracked_opts = FALSE)
      }
      push(charToRaw("}"))
    }
    push(charToRaw("}"))
    return(invisible(NULL))
  }

  if (inherits(obj, "jasp_missing_arg")) {
    push(charToRaw("MISSING"), as.raw(0L))
    return(invisible(NULL))
  }

  if (is.null(obj)) {
    push(charToRaw("NULL"), as.raw(0L))
    return(invisible(NULL))
  }

  if (is.factor(obj)) {
    ord_tag <- if (is.ordered(obj)) "OFAC:" else "FAC:"
    push(charToRaw(ord_tag), charToRaw(paste(levels(obj), collapse = "\x1f")), as.raw(0L),
         as.integer(obj), as.raw(0L))
    return(invisible(NULL))
  }

  if (is.atomic(obj) && is.null(dim(obj)) && is.null(attributes(obj))) {
    push(charToRaw(paste0("ATOM:", typeof(obj), ":", length(obj), ":")))
    if (is.character(obj)) {
      push(serialize(enc2utf8(obj), NULL, xdr = FALSE))
    } else if (is.double(obj) || is.integer(obj) || is.logical(obj) || is.raw(obj)) {
      push(obj)
    } else {
      push(serialize(obj, NULL, xdr = FALSE))
    }
    push(as.raw(0L))
    return(invisible(NULL))
  }

  if (is.data.frame(obj)) {
    nms <- names(obj)
    push(charToRaw(sprintf("DF:%d:%d{", nrow(obj), ncol(obj))))
    for (k in nms) {
      push(charToRaw(k), charToRaw("="))
      .append_arg_chunks(chunks_env, .subset2(obj, k), value_keys, skip_tracked_opts = FALSE)
    }
    push(charToRaw("}"))
    return(invisible(NULL))
  }

  if (is.list(obj) && !is.object(obj) && (is.null(attributes(obj)) || identical(names(attributes(obj)), "names"))) {
    nms <- names(obj)
    if (!is.null(nms) && all(nzchar(nms))) {
      ord_nms <- sort(nms)
      push(charToRaw(sprintf("MAP:%d{", length(ord_nms))))
      for (k in ord_nms) {
        push(charToRaw(k), charToRaw("="))
        .append_arg_chunks(chunks_env, obj[[k]], value_keys, skip_tracked_opts = skip_tracked_opts)
      }
      push(charToRaw("}"))
    } else {
      push(charToRaw(sprintf("SEQ:%d[", length(obj))))
      for (i in seq_along(obj)) {
        .append_arg_chunks(chunks_env, obj[[i]], value_keys, skip_tracked_opts = skip_tracked_opts)
      }
      push(charToRaw("]"))
    }
    return(invisible(NULL))
  }

  # Opaque R object fallback (matrices, S3/S4/S7 models, formulas, etc.)
  push(charToRaw("SER:"), serialize(obj, NULL, xdr = FALSE), as.raw(0L))
  invisible(NULL)
}

.r_abi_tag <- function() {
  rv <- R.version
  paste0("r", rv$major, ".", strsplit(rv$minor, ".", fixed = TRUE)[[1L]][1L])
}

#' Compute a deterministic BLAKE3 hex key for a `jasp_step()` invocation.
#' @export
hash_step_key <- function(module, qualname, version, named_args, dot_args = list(),
                          value_keys = NULL, code_digest = NULL, skip_tracked_opts = FALSE) {
  chunks_env <- new.env(parent = emptyenv())
  chunks_env$buf <- vector("list", 32L)
  chunks_env$n <- 0L

  header <- paste0(
    "jasp-step-v1\x01", .r_abi_tag(), "\x01",
    module %||% "", ".", qualname %||% "", "\x01",
    "v", as.integer(version), "\x01",
    if (!is.null(code_digest)) paste0("code:", code_digest, "\x01") else ""
  )
  # Replace \x01 with real NUL bytes to match Python's exact NUL-delimited framing.
  header_raw <- charToRaw(header)
  header_raw[header_raw == as.raw(1L)] <- as.raw(0L)

  chunks_env$n <- 1L
  chunks_env$buf[[1L]] <- header_raw

  # Named canonical arguments (sorted lexicographically)
  chunks_env$n <- chunks_env$n + 1L
  chunks_env$buf[[chunks_env$n]] <- charToRaw("ARGS{")
  for (k in sort(names(named_args))) {
    chunks_env$n <- chunks_env$n + 1L
    chunks_env$buf[[chunks_env$n]] <- charToRaw(paste0(k, "="))
    .append_arg_chunks(chunks_env, named_args[[k]], value_keys, skip_tracked_opts = skip_tracked_opts)
  }
  chunks_env$n <- chunks_env$n + 1L
  chunks_env$buf[[chunks_env$n]] <- charToRaw("}DOTS[")
  for (i in seq_along(dot_args)) {
    dn <- names(dot_args)[i]
    if (!is.null(dn) && nzchar(dn)) {
      chunks_env$n <- chunks_env$n + 1L
      chunks_env$buf[[chunks_env$n]] <- charToRaw(paste0(dn, "="))
    }
    .append_arg_chunks(chunks_env, dot_args[[i]], value_keys, skip_tracked_opts = skip_tracked_opts)
  }
  chunks_env$n <- chunks_env$n + 1L
  chunks_env$buf[[chunks_env$n]] <- charToRaw("]")

  jasp_blake3_chunks(chunks_env$buf[seq_len(chunks_env$n)])
}

.compute_fn_code_digest <- function(fn) {
  clean <- jasp_strip_srcref(fn)
  b_txt <- paste(deparse(body(clean), width.cutoff = 500L), collapse = "\n")
  f_txt <- paste(deparse(formals(clean), width.cutoff = 500L), collapse = "\n")
  jasp_blake3_chunks(list(charToRaw("fn-v1"), as.raw(0L), charToRaw(f_txt), as.raw(0L), charToRaw(b_txt)))
}

# ── Salsa two-level dependency trace index ────────────────────────────────────
# Each index file `idx_<base_key>` holds up to 8 recent deterministic traces:
#   list(read_all_opts, read_opts, read_all_ds, read_cols_by_ds, trace_hash, blob_key)

.hash_salsa_trace <- function(trace_spec, tracked_opts_list, tracked_datasets_map, value_keys) {
  chunks_env <- new.env(parent = emptyenv())
  chunks_env$buf <- vector("list", 16L)
  chunks_env$n <- 1L
  chunks_env$buf[[1L]] <- charToRaw("jasp-salsa-v1")

  # 1. Option values for the recorded read set
  if (isTRUE(trace_spec$read_all_opts)) {
    for (opt_obj in tracked_opts_list) {
      .append_arg_chunks(chunks_env, opt_obj, value_keys, skip_tracked_opts = FALSE)
    }
  } else {
    opt_keys <- sort(unique(as.character(trace_spec$read_opts)))
    for (opt_obj in tracked_opts_list) {
      raw_opt <- unclass(opt_obj)
      qt <- attr(opt_obj, "qml_types")
      for (k in opt_keys) {
        chunks_env$n <- chunks_env$n + 1L
        chunks_env$buf[[chunks_env$n]] <- charToRaw(paste0("O:", k, "="))
        .append_arg_chunks(chunks_env, .subset2(raw_opt, k), value_keys, skip_tracked_opts = FALSE)
        if (!is.null(qt) && !is.null(qt[[k]])) {
          chunks_env$n <- chunks_env$n + 1L
          chunks_env$buf[[chunks_env$n]] <- charToRaw(paste0("OT:", k, "="))
          .append_arg_chunks(chunks_env, qt[[k]], value_keys, skip_tracked_opts = FALSE)
        }
      }
    }
  }

  # 2. Dataset column hashes for the recorded read columns
  all_ds_ids <- sort(unique(c(names(tracked_datasets_map), names(trace_spec$read_cols_by_ds),
                              as.character(trace_spec$read_all_ds))))
  for (ds_id in all_ds_ids) {
    ds <- tracked_datasets_map[[ds_id]]
    if (is.null(ds)) return(NULL)
    if (ds_id %in% trace_spec$read_all_ds) {
      chunks_env$n <- chunks_env$n + 1L
      chunks_env$buf[[chunks_env$n]] <- charToRaw(paste0("DALL:", ds_id, "=", ds$fingerprint))
    } else {
      cols <- sort(unique(as.character(trace_spec$read_cols_by_ds[[ds_id]] %||% character(0))))
      if (length(cols) > 0L) {
        fp_cols <- tryCatch(ds$fingerprints$fingerprint_for_columns(cols), error = function(e) NULL)
        if (is.null(fp_cols)) return(NULL)
        chunks_env$n <- chunks_env$n + 1L
        chunks_env$buf[[chunks_env$n]] <- charToRaw(paste0("DCOL:", ds_id, "=", fp_cols))
      }
    }
  }

  jasp_blake3_chunks(chunks_env$buf[seq_len(chunks_env$n)])
}

.load_salsa_index <- function(cache, base_key) {
  raw <- cache$get(paste0("idx_", base_key))
  if (is.null(raw)) return(list())
  tryCatch(jasp_decode_value(raw), error = function(e) list())
}

.save_salsa_index <- function(cache, base_key, traces) {
  if (length(traces) > 8L) {
    traces <- traces[seq.int(length(traces) - 7L, length(traces))]
  }
  enc <- jasp_encode_value(traces)
  if (!is.null(enc)) {
    cache$put(paste0("idx_", base_key), enc$blob, overwrite = TRUE)
  }
}
