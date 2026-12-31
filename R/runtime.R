# Execution runtime: `%jasp%`, `jasp_analysis()`, `jasp_step()` (formals-preserving,
# direct + Salsa auto-depends/CAS, declarative limits), `jasp_check_limit()`,
# `jasp_check_cancelled()`, `jasp_progress()`, and `jasp_run_analysis()`.

.runtime_state <- new.env(parent = emptyenv())
.runtime_state$ctx <- NULL

#' Return the active `jasp_run_context` (or `NULL` outside an analysis run).
#' @export
jasp_current_context <- function() {
  .runtime_state$ctx
}

# ── Salsa ReadTracker helpers (invoked by `$.jasp_options` and `Dataset$select`) ─

.new_read_tracker <- function() {
  tr <- new.env(parent = emptyenv())
  tr$read_all_opts <- FALSE
  tr$opts <- new.env(parent = emptyenv())
  tr$read_all_ds <- character(0)
  tr$ds_cols <- new.env(parent = emptyenv())
  tr
}

.active_read_tracker <- function() {
  ctx <- .runtime_state$ctx
  if (is.null(ctx) || length(ctx$read_stack) == 0L) return(NULL)
  ctx$read_stack[[length(ctx$read_stack)]]
}

.record_option_read <- function(name) {
  tr <- .active_read_tracker()
  if (!is.null(tr) && !isTRUE(tr$read_all_opts)) {
    tr$opts[[name]] <- TRUE
  }
  invisible(NULL)
}

.record_option_read_all <- function() {
  tr <- .active_read_tracker()
  if (!is.null(tr)) tr$read_all_opts <- TRUE
  invisible(NULL)
}

.record_dataset_col_reads <- function(dataset_id, cols) {
  tr <- .active_read_tracker()
  if (!is.null(tr) && !(dataset_id %in% tr$read_all_ds)) {
    prev <- tr$ds_cols[[dataset_id]] %||% character(0)
    tr$ds_cols[[dataset_id]] <- unique(c(prev, cols))
  }
  invisible(NULL)
}

.record_dataset_read_all <- function(dataset_id) {
  tr <- .active_read_tracker()
  if (!is.null(tr)) {
    tr$read_all_ds <- unique(c(tr$read_all_ds, dataset_id))
  }
  invisible(NULL)
}

.merge_read_tracker_into_parent <- function(child, parent) {
  if (is.null(parent)) return(invisible(NULL))
  if (isTRUE(child$read_all_opts)) {
    parent$read_all_opts <- TRUE
  } else {
    for (nm in ls(child$opts, all.names = TRUE)) parent$opts[[nm]] <- TRUE
  }
  if (length(child$read_all_ds) > 0L) {
    parent$read_all_ds <- unique(c(parent$read_all_ds, child$read_all_ds))
  }
  for (ds_id in ls(child$ds_cols, all.names = TRUE)) {
    prev <- parent$ds_cols[[ds_id]] %||% character(0)
    parent$ds_cols[[ds_id]] <- unique(c(prev, child$ds_cols[[ds_id]]))
  }
  invisible(NULL)
}

# ── Conditions: cooperative cancellation & step limits ────────────────────────

#' Cooperative cancellation checkpoint. Signals a non-error `jasp_cancelled` condition
#' (so user `tryCatch(..., error = ...)` blocks cannot accidentally swallow cancellations).
#' @export
jasp_check_cancelled <- function() {
  ctx <- .runtime_state$ctx
  if (is.null(ctx)) return(invisible(FALSE))
  if (is.function(ctx$poll_cancel) && isTRUE(ctx$poll_cancel())) {
    ctx$cancelled <- TRUE
  }
  if (isTRUE(ctx$cancelled)) {
    stop(structure(
      list(message = "Analysis cancelled by orchestrator"),
      class = c("jasp_cancelled", "condition")
    ))
  }
  invisible(FALSE)
}

.make_step_limit_condition <- function(step_id, title, metric, actual, limit,
                                       overridable = TRUE, message = NULL) {
  actual <- as.integer(actual)
  limit  <- as.integer(limit)
  if (is.null(message)) {
    message <- sprintf(
      "%s was skipped because %s %s exceeds the recommended limit of %s.",
      title,
      format(actual, big.mark = ",", scientific = FALSE, trim = TRUE),
      metric,
      format(limit, big.mark = ",", scientific = FALSE, trim = TRUE)
    )
  }
  structure(
    list(
      message     = message,
      step_id     = step_id,
      title       = title,
      metric      = metric,
      actual      = actual,
      limit       = limit,
      overridable = isTRUE(overridable)
    ),
    class = c("jasp_step_limit_exceeded", "condition")
  )
}

#' Enforce an imperative soft or hard complexity limit (e.g. models, pairs, factor levels).
#' @export
jasp_check_limit <- function(metric, actual, limit,
                             step_id = NULL, title = NULL,
                             overridable = TRUE, message = NULL) {
  if (is.na(actual) || actual <= limit) return(invisible(NULL))
  ctx <- .runtime_state$ctx
  eff_id <- step_id %||% (if (!is.null(ctx)) ctx$active_step_id else NULL) %||% metric
  eff_title <- title %||% (if (!is.null(ctx)) ctx$active_step_title else NULL) %||%
    tools::toTitleCase(gsub("_", " ", eff_id, fixed = TRUE))
  if (isTRUE(overridable) && !is.null(ctx) &&
      (eff_id %in% ctx$limit_overrides || "*" %in% ctx$limit_overrides)) {
    return(invisible(NULL))
  }
  stop(.make_step_limit_condition(
    step_id = eff_id, title = eff_title, metric = metric,
    actual = actual, limit = limit, overridable = overridable, message = message
  ))
}

#' Decode JASP D11 column tokens in `text` using the active RunContext's merged `token_map`.
#' @export
jasp_decode <- function(text) {
  ctx <- .runtime_state$ctx
  if (is.null(ctx) || length(ctx$merged_token_map) == 0L) return(text)
  .decode_text_with_map(text, ctx$merged_token_map, ctx$merged_token_regex)
}

# ── Throttled progress bar (also acts as cooperative cancellation checkpoint) ─

#' Create a throttled progress reporter that checks cancellation on every tick.
#' @export
jasp_progress <- function(message, total = NULL, min_interval_s = 0.2) {
  pb <- new.env(parent = emptyenv())
  pb$.message <- as.character(message)[1L]
  pb$.total <- if (is.null(total)) NULL else as.numeric(total)[1L]
  pb$.current <- 0.0
  pb$.min_interval_s <- as.numeric(min_interval_s)[1L]
  pb$.last_emit <- -Inf

  emit <- function(force = FALSE) {
    jasp_check_cancelled()
    ctx <- .runtime_state$ctx
    if (is.null(ctx) || !is.function(ctx$on_progress)) return(invisible(NULL))
    now <- proc.time()[["elapsed"]]
    if (isTRUE(force) || (now - pb$.last_emit) >= pb$.min_interval_s) {
      pb$.last_emit <- now
      frac <- if (!is.null(pb$.total) && pb$.total > 0) {
        min(1.0, max(0.0, pb$.current / pb$.total))
      } else {
        NULL
      }
      ctx$on_progress(list(
        message  = pb$.message,
        current  = pb$.current,
        total    = pb$.total,
        fraction = frac
      ))
    }
    invisible(NULL)
  }

  pb$advance <- function(delta = 1.0, message = NULL) {
    if (!is.null(message)) pb$.message <- as.character(message)[1L]
    pb$.current <- pb$.current + as.numeric(delta)[1L]
    emit(force = FALSE)
  }

  pb$set <- function(current, message = NULL) {
    if (!is.null(message)) pb$.message <- as.character(message)[1L]
    pb$.current <- as.numeric(current)[1L]
    emit(force = FALSE)
  }

  pb$finish <- function(message = NULL) {
    if (!is.null(message)) pb$.message <- as.character(message)[1L]
    if (!is.null(pb$.total)) pb$.current <- pb$.total
    emit(force = TRUE)
  }

  emit(force = TRUE)
  class(pb) <- "jasp_progress_bar"
  pb
}

# ── Provenance registration & shape inspection ────────────────────────────────

.register_value_keys <- function(ctx, value, key) {
  if (is.null(ctx)) return(invisible(NULL))
  if (!.is_primitive_scalar(value)) {
    addr <- jasp_sexp_addr(value)
    ctx$value_keys[[addr]] <- key
    ctx$value_refs[[length(ctx$value_refs) + 1L]] <- value
  }
  if (is.list(value) && !is.data.frame(value)) {
    nms <- names(value)
    for (i in seq_along(value)) {
      elem <- value[[i]]
      if (!.is_primitive_scalar(elem)) {
        nm <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else NULL
        sub_key <- if (!is.null(nm)) paste0(key, "$", nm) else paste0(key, "[[", i, "]]")
        addr_e <- jasp_sexp_addr(elem)
        ctx$value_keys[[addr_e]] <- sub_key
        ctx$value_refs[[length(ctx$value_refs) + 1L]] <- elem
      }
    }
  }
  invisible(NULL)
}

.inspect_step_shape <- function(args_list, ctx) {
  # 1. Prefer DatasetView / Dataset arguments (O(1))
  for (v in args_list) {
    if (inherits(v, "jasp_dataset_view") || inherits(v, "jasp_dataset")) {
      return(list(n_rows = v$num_rows, n_cols = v$num_cols))
    }
  }
  # 2. Named list of datasets/views (multi-dataset step)
  for (v in args_list) {
    if (is.list(v) && !is.data.frame(v) && length(v) > 0L &&
        all(vapply(v, function(el) inherits(el, "jasp_dataset") || inherits(el, "jasp_dataset_view"), logical(1L)))) {
      return(list(n_rows = max(vapply(v, function(el) el$num_rows, integer(1L))),
                  n_cols = sum(vapply(v, function(el) el$num_cols, integer(1L)))))
    }
  }
  # 3. DataFrame / Arrow Table / vector arguments
  for (v in args_list) {
    if (is.data.frame(v)) return(list(n_rows = nrow(v), n_cols = ncol(v)))
    if (inherits(v, "Table")) return(list(n_rows = as.integer(v$num_rows), n_cols = as.integer(v$num_columns)))
  }
  # 4. Active RunContext primary dataset fallback
  if (!is.null(ctx) && !is.null(ctx$dataset)) {
    return(list(n_rows = ctx$dataset$num_rows, n_cols = ctx$dataset$num_cols))
  }
  list(n_rows = NULL, n_cols = NULL)
}

.collect_tracked_inputs <- function(args_list) {
  opts_list <- list()
  ds_map <- list()
  visit <- function(v) {
    if (inherits(v, "jasp_options")) {
      opts_list[[length(opts_list) + 1L]] <<- v
    } else if (inherits(v, "jasp_dataset")) {
      ds_map[[v$dataset_id]] <<- v
    } else if (is.list(v) && !is.data.frame(v) && is.null(class(v))) {
      for (el in v) visit(el)
    }
  }
  for (a in args_list) visit(a)
  list(opts = opts_list, datasets = ds_map)
}

# ── Core step execution engine ────────────────────────────────────────────────

.jasp_dispatch_step <- function(fn, meta, call_env, wrapper_fn) {
  fmls <- formals(wrapper_fn)
  fml_names <- setdiff(names(fmls), "...")
  present <- list()
  call_args <- list()
  hash_named <- list()

  # Force all call-site arguments in caller scope BEFORE pushing child Salsa ReadTracker!
  for (nm in fml_names) {
    is_miss <- eval(call("missing", as.symbol(nm)), envir = call_env)
    has_default <- !identical(fmls[[nm]], quote(expr = ))
    if (is_miss && !has_default) {
      hash_named[[nm]] <- structure(list(), class = "jasp_missing_arg")
    } else {
      val <- get(nm, envir = call_env, inherits = FALSE)
      present[nm]    <- list(val)
      hash_named[nm] <- list(val)
      if (!is_miss) call_args[nm] <- list(val)
    }
  }
  dot_args <- if ("..." %in% names(fmls)) eval(quote(list(...)), envir = call_env) else list()

  jasp_check_cancelled()
  ctx <- .runtime_state$ctx

  step_name  <- meta$name %||% "<anonymous_step>"
  step_mod   <- meta$module %||% ""
  limit_id   <- meta$limit_id %||% step_name
  step_title <- meta$title %||% tools::toTitleCase(gsub("_", " ", step_name, fixed = TRUE))

  all_vals <- c(present, dot_args)

  # 1. Declarative O(1) shape limits (enforced BEFORE cache probe or data materialization!)
  if (!is.null(meta$max_rows) || !is.null(meta$max_cols) || !is.null(meta$max_cells)) {
    shp <- .inspect_step_shape(all_vals, ctx)
    if (!is.null(meta$max_rows) && !is.null(shp$n_rows)) {
      jasp_check_limit("rows", shp$n_rows, meta$max_rows,
                       step_id = limit_id, title = step_title, overridable = meta$overridable)
    }
    if (!is.null(meta$max_cols) && !is.null(shp$n_cols)) {
      jasp_check_limit("columns", shp$n_cols, meta$max_cols,
                       step_id = limit_id, title = step_title, overridable = meta$overridable)
    }
    if (!is.null(meta$max_cells) && !is.null(shp$n_rows) && !is.null(shp$n_cols)) {
      jasp_check_limit("cells", as.numeric(shp$n_rows) * as.numeric(shp$n_cols), meta$max_cells,
                       step_id = limit_id, title = step_title, overridable = meta$overridable)
    }
  }

  invoke_scoped <- function() {
    if (is.null(ctx)) return(do.call(fn, c(call_args, dot_args)))
    prev_id <- ctx$active_step_id
    prev_title <- ctx$active_step_title
    ctx$active_step_id <- limit_id
    ctx$active_step_title <- step_title
    on.exit({
      ctx$active_step_id <- prev_id
      ctx$active_step_title <- prev_title
    }, add = TRUE)
    do.call(fn, c(call_args, dot_args))
  }

  # 2. Outside a RunContext / no cache / cache == "never" -> run inline
  if (is.null(ctx) || is.null(ctx$cache) || identical(meta$cache, "never")) {
    if (!is.null(ctx) && identical(meta$cache, "never")) {
      ctx$stats$misses_never <- ctx$stats$misses_never + 1L
    }
    res <- invoke_scoped()
    jasp_check_cancelled()
    return(res)
  }

  # Optional dev-mode AST code digest (strips srcref/comments!)
  use_code_hash <- isTRUE(meta$code_hash) ||
    (identical(meta$code_hash, "auto") && isTRUE(ctx$dev_mode))
  code_digest <- if (use_code_hash) {
    if (is.null(meta$.code_digest)) meta$.code_digest <- .compute_fn_code_digest(fn)
    meta$.code_digest
  } else {
    NULL
  }

  tracked <- .collect_tracked_inputs(all_vals)
  use_salsa <- length(tracked$opts) > 0L || length(tracked$datasets) > 0L

  if (!use_salsa) {
    # ── Fast Path (Mode A): Direct O(1) BLAKE3 step key ──────────────────────
    key <- hash_step_key(step_mod, step_name, meta$version, hash_named, dot_args,
                         value_keys = ctx$value_keys, code_digest = code_digest)
    blob <- ctx$cache$get(key)
    if (!is.null(blob)) {
      skip_reason <- .skip_tombstone_reason(blob)
      if (is.null(skip_reason)) {
        val <- jasp_decode_value(blob)
        ctx$stats$hits <- ctx$stats$hits + 1L
        if (!(key %in% ctx$used_keys)) ctx$used_keys <- c(ctx$used_keys, key)
        .register_value_keys(ctx, val, key)
        jasp_check_cancelled()
        return(val)
      }
      if (identical(meta$cache, "auto")) {
        if (identical(skip_reason, "L")) {
          ctx$stats$misses_skipped_large <- ctx$stats$misses_skipped_large + 1L
        } else {
          ctx$stats$misses_skipped_slow_encode <- ctx$stats$misses_skipped_slow_encode + 1L
        }
        val <- invoke_scoped()
        jasp_check_cancelled()
        .register_value_keys(ctx, val, key)
        return(val)
      }
      # cache == "always": ignore tombstone and fall through to recompute & overwrite.
    }

    t0 <- proc.time()[["elapsed"]]
    val <- invoke_scoped()
    elapsed_ms <- (proc.time()[["elapsed"]] - t0) * 1000.0
    jasp_check_cancelled()

    .maybe_persist_step(ctx, meta, step_mod, step_name, key, val, elapsed_ms)
    .register_value_keys(ctx, val, key)
    return(val)
  }

  # ── Salsa Dynamic Read-Tracking Path (Mode B): tracked opts / Dataset ─────
  base_key <- hash_step_key(step_mod, step_name, meta$version, hash_named, dot_args,
                            value_keys = ctx$value_keys, code_digest = code_digest,
                            skip_tracked_opts = TRUE)
  traces <- .load_salsa_index(ctx$cache, base_key)
  if (length(traces) > 0L) {
    for (tr_spec in rev(traces)) {
      th <- .hash_salsa_trace(tr_spec, tracked$opts, tracked$datasets, ctx$value_keys)
      if (!is.null(th) && identical(th, tr_spec$trace_hash)) {
        blob <- ctx$cache$get(tr_spec$blob_key)
        if (!is.null(blob)) {
          skip_reason <- .skip_tombstone_reason(blob)
          if (!is.null(skip_reason)) {
            if (identical(meta$cache, "auto")) {
              if (identical(skip_reason, "L")) {
                ctx$stats$misses_skipped_large <- ctx$stats$misses_skipped_large + 1L
              } else {
                ctx$stats$misses_skipped_slow_encode <- ctx$stats$misses_skipped_slow_encode + 1L
              }
              val <- invoke_scoped()
              jasp_check_cancelled()
              .register_value_keys(ctx, val, tr_spec$blob_key)
              return(val)
            }
            # cache == "always": break out to miss path and overwrite tombstone.
            break
          }
          # Propagate the hit step's recorded reads into any enclosing parent Salsa step!
          parent_tr <- .active_read_tracker()
          if (!is.null(parent_tr)) {
            if (isTRUE(tr_spec$read_all_opts)) parent_tr$read_all_opts <- TRUE
            else for (nm in tr_spec$read_opts) parent_tr$opts[[nm]] <- TRUE
            if (length(tr_spec$read_all_ds) > 0L) {
              parent_tr$read_all_ds <- unique(c(parent_tr$read_all_ds, tr_spec$read_all_ds))
            }
            for (ds_id in names(tr_spec$read_cols_by_ds)) {
              prev <- parent_tr$ds_cols[[ds_id]] %||% character(0)
              parent_tr$ds_cols[[ds_id]] <- unique(c(prev, tr_spec$read_cols_by_ds[[ds_id]]))
            }
          }
          val <- jasp_decode_value(blob)
          ctx$stats$hits <- ctx$stats$hits + 1L
          ctx$stats$salsa_hits <- ctx$stats$salsa_hits + 1L
          if (!(tr_spec$blob_key %in% ctx$used_keys)) ctx$used_keys <- c(ctx$used_keys, tr_spec$blob_key)
          .register_value_keys(ctx, val, tr_spec$blob_key)
          jasp_check_cancelled()
          return(val)
        }
      }
    }
  }

  # Miss: push child ReadTracker, execute, pop & merge into parent tracker
  child_tr <- .new_read_tracker()
  ctx$read_stack[[length(ctx$read_stack) + 1L]] <- child_tr
  t0 <- proc.time()[["elapsed"]]
  val <- tryCatch(
    invoke_scoped(),
    finally = {
      ctx$read_stack[[length(ctx$read_stack)]] <- NULL
      .merge_read_tracker_into_parent(child_tr, .active_read_tracker())
    }
  )
  elapsed_ms <- (proc.time()[["elapsed"]] - t0) * 1000.0
  jasp_check_cancelled()

  read_cols_by_ds <- list()
  for (ds_id in ls(child_tr$ds_cols, all.names = TRUE)) {
    read_cols_by_ds[[ds_id]] <- sort(unique(child_tr$ds_cols[[ds_id]]))
  }
  trace_spec <- list(
    read_all_opts   = isTRUE(child_tr$read_all_opts),
    read_opts       = sort(ls(child_tr$opts, all.names = TRUE)),
    read_all_ds     = sort(unique(child_tr$read_all_ds)),
    read_cols_by_ds = read_cols_by_ds
  )
  trace_hash <- .hash_salsa_trace(trace_spec, tracked$opts, tracked$datasets, ctx$value_keys)
  blob_key <- jasp_blake3_chunks(list(charToRaw(base_key), as.raw(0L), charToRaw(trace_hash)))

  outcome <- .maybe_persist_step(ctx, meta, step_mod, step_name, blob_key, val, elapsed_ms)
  if (outcome %in% c("persisted", "tombstone")) {
    trace_spec$trace_hash <- trace_hash
    trace_spec$blob_key   <- blob_key
    # Replace duplicate trace_hash if present, else append
    traces <- Filter(function(t) !identical(t$trace_hash, trace_hash), traces)
    traces[[length(traces) + 1L]] <- trace_spec
    .save_salsa_index(ctx$cache, base_key, traces)
  }
  .register_value_keys(ctx, val, blob_key)
  val
}

.maybe_persist_step <- function(ctx, meta, step_mod, step_name, key, val, elapsed_ms) {
  should_persist <- identical(meta$cache, "always") ||
    (identical(meta$cache, "auto") && elapsed_ms >= ctx$cas_threshold_ms)
  if (!should_persist) {
    ctx$stats$misses_skipped_fast <- ctx$stats$misses_skipped_fast + 1L
    return("none")
  }
  t_enc <- proc.time()[["elapsed"]]
  enc <- jasp_encode_value(val)
  encode_ms <- (proc.time()[["elapsed"]] - t_enc) * 1000.0
  if (is.null(enc)) {
    ctx$stats$misses_skipped_unserializable <- ctx$stats$misses_skipped_unserializable + 1L
    warning(sprintf(
      "[jasp.step] '%s.%s' returned an object containing an external pointer/connection; skipping CAS write. Use cache = 'never' or return plain R data.",
      step_mod, step_name
    ), call. = FALSE)
    return("none")
  }
  if (!is.null(meta$max_cache_bytes) && length(enc$blob) > meta$max_cache_bytes) {
    ctx$stats$misses_skipped_large <- ctx$stats$misses_skipped_large + 1L
    warning(sprintf(
      "[jasp.step] '%s.%s' produced a %.1f MiB blob exceeding max_cache_bytes=%.1f MiB; skipping CAS write. Strip formula environments (`jasp_strip_model_env`) or pass `jasp_dataset_view` instead of raw frames.",
      step_mod, step_name, length(enc$blob) / (1024 * 1024), meta$max_cache_bytes / (1024 * 1024)
    ), call. = FALSE)
    ctx$cache$put(key, .make_skip_tombstone("L"))
    return("tombstone")
  }
  if (identical(meta$cache, "auto") && ctx$cas_threshold_ms > 0 && encode_ms >= elapsed_ms) {
    ctx$stats$misses_skipped_slow_encode <- ctx$stats$misses_skipped_slow_encode + 1L
    ctx$cache$put(key, .make_skip_tombstone("E"))
    return("tombstone")
  }
  ctx$cache$put(key, enc$blob)
  ctx$stats$misses_persisted <- ctx$stats$misses_persisted + 1L
  ctx$stats$codecs_used[[key]] <- enc$codec
  if (!(key %in% ctx$used_keys)) ctx$used_keys <- c(ctx$used_keys, key)
  "persisted"
}

.make_step_wrapper <- function(fn, meta) {
  env <- new.env(parent = environment(fn))
  env$.__jasp_fn__       <- fn
  env$.__jasp_meta__     <- meta
  env$.__jasp_dispatch__ <- .jasp_dispatch_step

  wrapper <- function() {
    .__jasp_dispatch__(.__jasp_fn__, .__jasp_meta__, base::environment(), base::sys.function())
  }
  formals(wrapper)     <- formals(fn)
  environment(wrapper) <- env
  class(wrapper)       <- c("jasp_step_fn", "function")
  wrapper
}

# ── Public Decorators: `%jasp%`, `jasp_step()`, `jasp_analysis()` ─────────────

#' Binary infix decorator operator applying the left-hand JASP decorator to the right-hand function.
#' @export
`%jasp%` <- function(decorator, target) {
  if (!inherits(decorator, "jasp_decorator")) {
    stop("Left-hand side of `%jasp%` must be a jasp decorator (e.g. jasp_step(), jasp_analysis()).",
         call. = FALSE)
  }
  decorator(target)
}

#' Decorate a compute function for implicit-DAG CAS caching, Salsa read-tracking, limits, and abort checks.
#' Works both with `%jasp%` (`jasp_step(cache = "auto") %jasp% function(...)`) and directly
#' (`jasp_step(function(...) ...)` or `jasp_step(cache = "always", fn = function(...) ...)`).
#' @export
jasp_step <- function(fn = NULL,
                      cache = c("auto", "always", "never"),
                      version = 1L,
                      max_cache_bytes = NULL,
                      max_rows = NULL,
                      max_cols = NULL,
                      max_cells = NULL,
                      limit_id = NULL,
                      title = NULL,
                      overridable = TRUE,
                      code_hash = "auto",
                      name = NULL) {
  cache <- match.arg(cache)
  eff_max_bytes <- if (missing(max_cache_bytes)) {
    if (identical(cache, "auto")) DEFAULT_MAX_CACHE_BYTES else NULL
  } else {
    if (!is.null(max_cache_bytes) && max_cache_bytes <= 0) {
      stop("max_cache_bytes must be positive or NULL", call. = FALSE)
    }
    max_cache_bytes
  }

  for (nm in c("max_rows", "max_cols", "max_cells")) {
    val <- get(nm)
    if (!is.null(val) && val <= 0) {
      stop(sprintf("%s must be positive or NULL", nm), call. = FALSE)
    }
  }

  meta <- new.env(parent = emptyenv())
  meta$cache           <- cache
  meta$version         <- as.integer(version)
  meta$max_cache_bytes <- eff_max_bytes
  meta$max_rows        <- if (is.null(max_rows)) NULL else as.integer(max_rows)
  meta$max_cols        <- if (is.null(max_cols)) NULL else as.integer(max_cols)
  meta$max_cells       <- if (is.null(max_cells)) NULL else as.numeric(max_cells)
  meta$limit_id        <- limit_id
  meta$title           <- title
  meta$overridable     <- isTRUE(overridable)
  meta$code_hash       <- code_hash
  meta$name            <- if (is.character(name) && length(name) == 1L && nzchar(name)) name else NULL
  meta$module          <- NULL
  meta$.code_digest    <- NULL

  wrap <- function(target) {
    if (inherits(target, "jasp_decorator")) {
      return(structure(function(f) wrap(target(f)), class = c("jasp_decorator", "function")))
    }
    if (!is.function(target)) stop("jasp_step() target must be a function.", call. = FALSE)
    .make_step_wrapper(target, meta)
  }

  if (is.function(fn)) return(wrap(fn))
  structure(wrap, class = c("jasp_decorator", "function"))
}

.infer_input_mode <- function(fn, input_mode = "auto") {
  if (!identical(input_mode, "auto")) return(input_mode)
  fmls <- setdiff(names(formals(fn)), "...")
  if (length(fmls) == 1L) return("none")
  if (length(fmls) >= 2L && identical(fmls[1L], "datasets")) return("multi")
  "single"
}

#' Decorate a pure analysis entrypoint (`(opts)`, `(data, opts)`, or `(datasets, opts)`).
#' Works both with `%jasp%` (`jasp_analysis("Name", options = Opts) %jasp% function(data, opts) ...`)
#' and directly (`jasp_analysis("Name", options = Opts, fn = function(data, opts) ...)`).
#' @export
jasp_analysis <- function(name,
                          options = NULL,
                          input_mode = c("auto", "single", "multi", "none"),
                          fn = NULL) {
  input_mode <- match.arg(input_mode)
  if (!is.character(name) || length(name) != 1L || !nzchar(name)) {
    stop("jasp_analysis() requires a non-empty string `name`.", call. = FALSE)
  }

  wrap <- function(target) {
    if (inherits(target, "jasp_decorator")) {
      return(structure(function(f) wrap(target(f)), class = c("jasp_decorator", "function")))
    }
    if (!is.function(target)) stop("jasp_analysis() target must be a function.", call. = FALSE)
    spec <- list(
      name       = name,
      fn         = target,
      options    = options,
      input_mode = .infer_input_mode(target, input_mode)
    )
    attr(target, "jasp_analysis") <- spec
    class(target) <- unique(c("jasp_analysis_fn", class(target)))
    target
  }

  if (is.function(fn)) return(wrap(fn))
  structure(wrap, class = c("jasp_decorator", "function"))
}

# ── Top-level `jasp_run_analysis()` execution driver ──────────────────────────

.merge_token_maps <- function(datasets_list) {
  merged <- list()
  for (ds in datasets_list) {
    tmap <- ds$fingerprints$token_to_display
    for (tk in names(tmap)) {
      if (is.null(merged[[tk]])) merged[[tk]] <- tmap[[tk]]
    }
  }
  merged
}

.extract_limit_overrides <- function(raw_opts, extra_overrides = NULL) {
  out <- character(0)
  if (is.list(raw_opts)) {
    raw_list <- if (inherits(raw_opts, "jasp_options")) unclass(raw_opts) else raw_opts
    for (k in c("overrideLimits", "limitOverrides")) {
      v <- raw_list[[k]]
      if (!is.null(v)) out <- c(out, as.character(unlist(v, use.names = FALSE)))
    }
  }
  if (!is.null(extra_overrides)) {
    out <- c(out, as.character(unlist(extra_overrides, use.names = FALSE)))
  }
  unique(out[nzchar(out)])
}

.resolve_col_display_name <- function(target_ds, col) {
  disp <- target_ds$display_name(col)
  if (is.character(disp) && length(disp) == 1L && !is.na(disp) && startsWith(disp, .TOKEN_PREFIX)) {
    decoded <- decode_jasp_token(disp)
    if (!is.null(decoded) && nzchar(decoded)) return(decoded)
  }
  disp
}

.validate_column_constraints <- function(opt_schema, opts_obj, primary_dataset, slot_datasets) {
  if (!inherits(opt_schema, "jasp_options_schema") || length(opt_schema$fields) == 0L) {
    return(invisible(NULL))
  }

  checks <- list()
  needed_by_ds <- new.env(parent = emptyenv())
  ds_by_key <- new.env(parent = emptyenv())

  for (nm in names(opt_schema$fields)) {
    field <- opt_schema$fields[[nm]]
    cc <- field$col_constraints
    if (is.null(cc)) next

    slot <- cc$dataset_slot
    target_ds <- if (!is.null(slot) && !is.null(slot_datasets[[slot]])) {
      slot_datasets[[slot]]
    } else {
      primary_dataset
    }
    if (is.null(target_ds)) next

    raw_cols <- .subset2(opts_obj, nm)
    if (is.null(raw_cols) || length(raw_cols) == 0L) next
    cols <- as.character(unlist(raw_cols, use.names = FALSE))
    cols <- cols[!is.na(cols) & nzchar(cols)]
    cols <- unique(cols[cols %in% target_ds$columns])
    if (length(cols) == 0L) next

    opt_name <- if (is.character(field$alias) && length(field$alias) >= 1L &&
                    !is.na(field$alias[1L]) && nzchar(field$alias[1L])) {
      field$alias[1L]
    } else {
      .to_camel_case(nm)
    }

    ds_key <- jasp_sexp_addr(target_ds)
    ds_by_key[[ds_key]] <- target_ds
    phys_cols <- vapply(cols, target_ds$fingerprints$resolve_physical, character(1L), USE.NAMES = FALSE)
    prev_phys <- needed_by_ds[[ds_key]] %||% character(0)
    needed_by_ds[[ds_key]] <- unique(c(prev_phys, phys_cols))

    checks[[length(checks) + 1L]] <- list(
      opt_name  = opt_name,
      cc        = cc,
      ds_key    = ds_key,
      target_ds = target_ds,
      cols      = cols,
      phys_cols = phys_cols
    )
  }

  if (length(checks) == 0L) return(invisible(NULL))

  dfs_by_ds <- new.env(parent = emptyenv())
  for (ds_key in ls(needed_by_ds, all.names = TRUE)) {
    ds_obj <- ds_by_key[[ds_key]]
    phys_req <- needed_by_ds[[ds_key]]
    dfs_by_ds[[ds_key]] <- ds_obj$select(phys_req)$to_data_frame()
  }

  errs <- list()
  add_err <- function(opt_name, msg, display, code) {
    errs[[length(errs) + 1L]] <<- jasp_option_error(
      option   = opt_name,
      message  = msg,
      variable = display,
      code     = code
    )
  }

  for (chk in checks) {
    cc <- chk$cc
    df <- dfs_by_ds[[chk$ds_key]]
    target_ds <- chk$target_ds
    opt_name <- chk$opt_name

    for (i in seq_along(chk$cols)) {
      col <- chk$cols[i]
      phys <- chk$phys_cols[i]
      vec <- df[[phys]]
      display <- .resolve_col_display_name(target_ds, col)

      if (!is.null(cc$min_levels) || !is.null(cc$max_levels)) {
        actual <- if (is.factor(vec)) {
          length(jasp_factor_levels(vec, observed_only = TRUE))
        } else if (is.numeric(vec)) {
          length(unique(vec[is.finite(vec)]))
        } else {
          length(unique(vec[!is.na(vec)]))
        }
        if (!is.null(cc$min_levels) && actual < cc$min_levels) {
          add_err(
            opt_name,
            sprintf("Minimum number of levels is %d. Variable %s has only %d %s.",
                    cc$min_levels, display, actual, if (actual == 1L) "level" else "levels"),
            display,
            "min_levels"
          )
        }
        if (!is.null(cc$max_levels) && actual > cc$max_levels) {
          add_err(
            opt_name,
            sprintf("Maximum number of levels is %d. Variable %s has %d levels.",
                    cc$max_levels, display, actual),
            display,
            "max_levels"
          )
        }
      }

      if (!is.null(cc$min_numeric_levels) || !is.null(cc$max_numeric_levels)) {
        num <- if (is.numeric(vec)) {
          vec
        } else {
          suppressWarnings(as.numeric(as.character(vec)))
        }
        actual_num <- length(unique(num[is.finite(num)]))
        if (!is.null(cc$min_numeric_levels) && actual_num < cc$min_numeric_levels) {
          add_err(
            opt_name,
            sprintf("Minimum number of numeric values is %d. Variable %s has only %d different numeric values.",
                    cc$min_numeric_levels, display, actual_num),
            display,
            "min_numeric_levels"
          )
        }
        if (!is.null(cc$max_numeric_levels) && actual_num > cc$max_numeric_levels) {
          add_err(
            opt_name,
            sprintf("Maximum number of numeric values is %d. Variable %s has %d different numeric values.",
                    cc$max_numeric_levels, display, actual_num),
            display,
            "max_numeric_levels"
          )
        }
      }

      if (!is.null(cc$min_non_missing)) {
        n_valid <- if (is.numeric(vec)) {
          sum(is.finite(vec))
        } else {
          sum(!is.na(vec))
        }
        if (n_valid < cc$min_non_missing) {
          add_err(
            opt_name,
            sprintf("Minimum number of non-missing observations is %d. Variable %s has only %d non-missing %s.",
                    cc$min_non_missing, display, n_valid,
                    if (n_valid == 1L) "observation" else "observations"),
            display,
            "min_non_missing"
          )
        }
      }

      if (isTRUE(cc$non_negative) || isTRUE(cc$positive)) {
        num_sign <- if (is.numeric(vec)) {
          vec
        } else if (is.factor(vec) || is.character(vec)) {
          suppressWarnings(as.numeric(as.character(vec)))
        } else {
          numeric(0)
        }
        fin_sign <- num_sign[is.finite(num_sign)]
        if (length(fin_sign) > 0L) {
          min_val <- min(fin_sign)
          if (isTRUE(cc$non_negative) && min_val < 0) {
            add_err(
              opt_name,
              sprintf("Variable %s must contain only non-negative values (minimum value is %g).",
                      display, min_val),
              display,
              "non_negative"
            )
          }
          if (isTRUE(cc$positive) && min_val <= 0) {
            add_err(
              opt_name,
              sprintf("Variable %s must contain only strictly positive values (minimum value is %g).",
                      display, min_val),
              display,
              "positive"
            )
          }
        }
      }
    }
  }

  if (length(errs) > 0L) {
    jasp_validation_error(option_errors = errs)
  }
  invisible(NULL)
}

#' Execute a `jasp_analysis()` function inside a managed `RunContext`.
#' @export
jasp_run_analysis <- function(analysis_fn,
                              data = NULL,
                              options = list(),
                              cache = NULL,
                              cas_threshold_ms = 15.0,
                              poll_cancel = NULL,
                              on_progress = NULL,
                              on_partial_results = NULL,
                              partial_min_interval_s = 0.25,
                              limit_overrides = NULL,
                              output_dir = NULL,
                              dev_mode = FALSE) {
  spec <- attr(analysis_fn, "jasp_analysis")
  input_mode <- if (!is.null(spec)) spec$input_mode else .infer_input_mode(analysis_fn)
  opt_schema <- if (!is.null(spec)) spec$options else NULL

  overrides <- .extract_limit_overrides(options, limit_overrides)

  primary_dataset <- NULL
  slot_datasets <- list()
  if (identical(input_mode, "none")) {
    # 0-input generator
  } else if (identical(input_mode, "multi")) {
    if (!is.list(data) || inherits(data, "jasp_dataset")) {
      stop("Multi-dataset analysis requires a named list of jasp_dataset objects.", call. = FALSE)
    }
    for (sn in names(data)) {
      if (!inherits(data[[sn]], "jasp_dataset")) {
        stop(sprintf("Slot '%s' must be a jasp_dataset.", sn), call. = FALSE)
      }
      slot_datasets[[sn]] <- data[[sn]]
    }
    if (length(slot_datasets) > 0L) primary_dataset <- slot_datasets[[1L]]
  } else {
    if (is.null(data) || !inherits(data, "jasp_dataset")) {
      stop("Single-dataset analysis requires a jasp_dataset input.", call. = FALSE)
    }
    primary_dataset <- data
    slot_datasets[[data$dataset_id]] <- data
  }

  all_datasets <- unname(slot_datasets)
  resolved_options <- .resolve_view_casts_in_options(options, all_datasets)
  opts_obj <- validate_jasp_options(opt_schema, resolved_options)
  if (inherits(opt_schema, "jasp_options_schema") && length(all_datasets) > 0L) {
    .validate_column_constraints(opt_schema, opts_obj, primary_dataset, slot_datasets)
  }
  merged_tmap <- .merge_token_maps(all_datasets)
  merged_regex <- .compile_token_regex(merged_tmap)

  decoded_on_progress <- if (is.function(on_progress) && length(merged_tmap) > 0L) {
    function(ev) {
      ev$message <- .decode_text_with_map(ev$message, merged_tmap, merged_regex)
      on_progress(ev)
    }
  } else {
    on_progress
  }

  decoded_on_partial <- if (is.function(on_partial_results) && length(merged_tmap) > 0L) {
    function(doc) {
      on_partial_results(.decode_tree_with_map(doc, merged_tmap, pattern = merged_regex))
    }
  } else {
    on_partial_results
  }

  ctx <- new.env(parent = emptyenv())
  ctx$dataset <- primary_dataset
  ctx$datasets <- slot_datasets
  ctx$cache <- cache
  ctx$cas_threshold_ms <- as.numeric(cas_threshold_ms)
  ctx$used_keys <- character(0)
  ctx$value_keys <- new.env(parent = emptyenv())
  ctx$value_refs <- list()
  ctx$read_stack <- list()
  ctx$cancelled <- FALSE
  ctx$poll_cancel <- poll_cancel
  ctx$on_progress <- decoded_on_progress
  ctx$on_partial_results <- decoded_on_partial
  ctx$partial_min_interval_s <- as.numeric(partial_min_interval_s)
  ctx$last_partial_emit <- -Inf
  ctx$limit_overrides <- overrides
  ctx$active_step_id <- NULL
  ctx$active_step_title <- NULL
  ctx$output_dir <- if (!is.null(output_dir) && nzchar(output_dir)) {
    normalizePath(output_dir, winslash = "/", mustWork = FALSE)
  } else {
    NULL
  }
  ctx$dev_mode <- isTRUE(dev_mode)
  ctx$merged_token_map <- merged_tmap
  ctx$merged_token_regex <- merged_regex
  ctx$stats <- new.env(parent = emptyenv())
  ctx$stats$hits <- 0L
  ctx$stats$salsa_hits <- 0L
  ctx$stats$misses_persisted <- 0L
  ctx$stats$misses_skipped_fast <- 0L
  ctx$stats$misses_skipped_large <- 0L
  ctx$stats$misses_skipped_slow_encode <- 0L
  ctx$stats$misses_skipped_unserializable <- 0L
  ctx$stats$misses_never <- 0L
  ctx$stats$codecs_used <- list()

  prev_ctx <- .runtime_state$ctx
  .runtime_state$ctx <- ctx
  on.exit(.runtime_state$ctx <- prev_ctx, add = TRUE)

  report <- tryCatch(
    {
      if (identical(input_mode, "none")) {
        analysis_fn(opts_obj)
      } else if (identical(input_mode, "multi")) {
        analysis_fn(slot_datasets, opts_obj)
      } else {
        analysis_fn(primary_dataset, opts_obj)
      }
    },
    jasp_step_limit_exceeded = function(exc) {
      rep_lim <- jasp_report()
      rep_lim$callout(
        id = paste0("limit/", exc$step_id),
        content = exc$message,
        level = "warning",
        title = exc$title,
        limit_info = list(
          stepId = exc$step_id,
          metric = exc$metric,
          actual = exc$actual,
          limit  = exc$limit,
          overridable = isTRUE(exc$overridable)
        )
      )
      rep_lim
    }
  )

  if (!inherits(report, "jasp_report")) {
    stop("Analysis function must return a `jasp_report()` object.", call. = FALSE)
  }

  raw_doc <- report$to_document(status = "complete")
  doc <- if (length(merged_tmap) > 0L) {
    .decode_tree_with_map(raw_doc, merged_tmap, pattern = merged_regex)
  } else {
    raw_doc
  }

  list(
    document     = doc,
    used_keys    = ctx$used_keys,
    stats        = as.list(ctx$stats),
    data_outputs = report$data_outputs(),
    output_dir   = ctx$output_dir
  )
}
