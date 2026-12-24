# NEO JASP R NG Analysis Worker (`jaspNg::run_worker`).
# Speaks the exact NNG v1 wire protocol of `jasp-orchestrator`:
#   - Framing: `[u32 BE json_len][UTF-8 JSON][optional binary tail]`
#   - Control handshake: `Req0` -> `register` -> `register_ack { ok, runner_id, channel_url }`
#   - Data channel: `Pair1` (`poly`) -> `activity` <-> `work` / `abort` (recv_aio) / `result`

#' Serialize a wire envelope list into `[u32 BE json_len][UTF-8 JSON][optional binary]`.
#' @export
pack_frame <- function(payload, binary = raw(0)) {
  jb <- charToRaw(enc2utf8(jasp_to_json(payload)))
  c(writeBin(length(jb), raw(4L), size = 4L, endian = "big"), jb, binary)
}

#' Decode `[u32 BE json_len][UTF-8 JSON][optional binary]` into `list(msg, binary)`.
#' @export
unpack_frame <- function(raw_bytes) {
  if (!is.raw(raw_bytes) || length(raw_bytes) < 4L) {
    stop(sprintf("Frame too short (%d bytes)", length(raw_bytes)), call. = FALSE)
  }
  json_len <- readBin(raw_bytes[1:4], what = "integer", n = 1L, size = 4L, endian = "big")
  if (is.na(json_len) || json_len < 0L || length(raw_bytes) < (4L + json_len)) {
    stop("Frame truncated or invalid length header", call. = FALSE)
  }
  json_txt <- if (json_len > 0L) rawToChar(raw_bytes[5:(4L + json_len)]) else "{}"
  Encoding(json_txt) <- "UTF-8"
  msg <- jsonlite::fromJSON(json_txt, simplifyVector = FALSE)
  tail_bytes <- if (length(raw_bytes) > 4L + json_len) raw_bytes[(5L + json_len):length(raw_bytes)] else raw(0)
  list(msg = msg, binary = tail_bytes)
}

#' Normalize an NNG URL (`winpipe://` -> `ipc://`).
#' @export
normalize_nng_url <- function(url) {
  cleaned <- trimws(as.character(url)[1L])
  if (startsWith(cleaned, "winpipe://")) {
    return(paste0("ipc://", substring(cleaned, 11L)))
  }
  cleaned
}

#' Rewrite wildcard TCP data-channel hosts (`0.0.0.0` / `[::]`) to match `control_url`.
#' @export
resolve_channel_url <- function(channel_url, control_url) {
  ch <- trimws(as.character(channel_url)[1L])
  if (startsWith(ch, "tcp://0.0.0.0:") || startsWith(ch, "tcp://[::]:")) {
    ctrl <- trimws(as.character(control_url)[1L])
    m_ctrl <- regexec("^tcp://(\\[[^\\]]+\\]|[^:/]+):([0-9]+)$", ctrl, perl = TRUE)
    r_ctrl <- regmatches(ctrl, m_ctrl)[[1L]]
    m_ch <- regexec("^tcp://(\\[[^\\]]+\\]|[^:/]+):([0-9]+)$", ch, perl = TRUE)
    r_ch <- regmatches(ch, m_ch)[[1L]]
    if (length(r_ctrl) >= 3L && length(r_ch) >= 3L) {
      return(sprintf("tcp://%s:%s", r_ctrl[2L], r_ch[3L]))
    }
  }
  ch
}

.dir_to_file_uri <- function(path) {
  # Canonicalize parent directory ONLY without dereferencing the leaf entry itself:
  # both `pkgload::load_all()` dev symlinks (`.../jasp-dev-ui/<ModName> -> .../inst`)
  # and installed `.JASPModule` links (`module_libs/<Mod>/<Mod> -> binary_pkgs/<hash>`)
  # rely on Qt Desktop seeing `basename(uri) == <ModName>`.
  parent <- dirname(path)
  leaf <- basename(path)
  norm <- if (nzchar(parent) && !identical(parent, path)) {
    paste0(normalizePath(parent, winslash = "/", mustWork = FALSE), "/", leaf)
  } else {
    normalizePath(path, winslash = "/", mustWork = FALSE)
  }
  norm <- gsub("//+", "/", norm)
  if (.Platform$OS.type == "windows") {
    norm <- sub("^//\\?/", "", norm)
    if (grepl("^[A-Za-z]:/", norm)) {
      uri <- paste0("file:///", utils::URLencode(norm, reserved = FALSE))
    } else {
      uri <- paste0("file:", utils::URLencode(norm, reserved = FALSE))
    }
  } else {
    if (!startsWith(norm, "/")) norm <- paste0("/", norm)
    uri <- paste0("file://", utils::URLencode(norm, reserved = FALSE))
  }
  if (!endsWith(uri, "/")) uri <- paste0(uri, "/")
  uri
}

.default_orch_roots <- function(orch_root = NULL) {
  roots <- character(0)
  explicit <- if (!is.null(orch_root) && nzchar(trimws(orch_root))) {
    trimws(orch_root)
  } else {
    trimws(Sys.getenv("JASP_ORCH_DIR_ROOT", ""))
  }
  if (nzchar(explicit)) {
    return(explicit)
  }
  sysname <- Sys.info()[["sysname"]]
  if (.Platform$OS.type == "windows") {
    local_app <- trimws(Sys.getenv("LOCALAPPDATA", ""))
    if (nzchar(local_app)) roots <- c(roots, file.path(local_app, "JASP", "orchestrator"))
  } else if (identical(sysname, "Darwin")) {
    roots <- c(roots, file.path(path.expand("~"), "Library", "Application Support", "JASP", "orchestrator"))
  } else {
    xdg <- trimws(Sys.getenv("XDG_DATA_HOME", ""))
    base_data <- if (nzchar(xdg)) xdg else file.path(path.expand("~"), ".local", "share")
    roots <- c(roots, file.path(base_data, "JASP", "orchestrator"))
  }
  roots <- c(roots, file.path(tempdir(), "..", "jasp-orchestrator"), "/tmp/jasp-orchestrator")
  unique(roots)
}

#' Auto-discover the running `jasp-orchestrator` worker control URL across Linux, macOS, Windows.
#' @export
discover_worker_url <- function(orch_root = NULL) {
  for (env_k in c("JASP_ORCH_WORKER_URL", "JASP_ORCH_URL")) {
    v <- trimws(Sys.getenv(env_k, ""))
    if (nzchar(v)) return(v)
  }
  roots <- .default_orch_roots(orch_root)
  for (r in roots) {
    uf <- file.path(r, "worker-url")
    if (file.exists(uf)) {
      lines <- readLines(uf, warn = FALSE)
      url <- if (length(lines) > 0L) trimws(lines[1L]) else ""
      if (nzchar(url)) return(url)
    }
  }
  if (.Platform$OS.type == "windows") return("ipc://jasp-orch-worker")
  for (r in roots) {
    sp <- file.path(r, "s", "worker-ctrl.sock")
    if (file.exists(sp)) return(paste0("ipc://", sp))
  }
  stop(paste0(
    "Could not auto-discover a running JASP orchestrator worker endpoint.\nChecked:\n  ",
    paste(file.path(roots, "worker-url"), collapse = "\n  "),
    "\nStart JASP or pass url explicitly: jaspNg::attach_dev_session(url = \"ipc:///...\")"
  ), call. = FALSE)
}

.is_nng_err <- function(x) {
  if (exists("is_error_value", envir = asNamespace("nanonext"))) nanonext::is_error_value(x)
  else inherits(x, "errorValue")
}

.aio_pending <- function(ra) {
  tryCatch(isTRUE(nanonext::unresolved(ra$data)), error = function(e) TRUE)
}

.resolve_datasets_from_work <- function(work) {
  by_id <- list()
  by_slot <- list()
  by_path_key <- new.env(parent = emptyenv())

  open_ds <- function(ds_id, path_str) {
    key <- paste0(ds_id, "\x01", path_str)
    existing <- by_path_key[[key]]
    if (!is.null(existing)) return(existing)
    ds <- jasp_dataset(path_str, dataset_id = ds_id)
    by_path_key[[key]] <- ds
    ds
  }

  view_refs <- work$view_refs
  if (is.list(view_refs)) {
    for (ref in view_refs) {
      if (is.list(ref) && is.character(ref$path) && nzchar(ref$path)) {
        ds_id <- as.character(ref$dataset_id %||% "ds-1")
        ds <- open_ds(ds_id, ref$path)
        slot <- ref$slot
        if (is.character(slot) && length(slot) == 1L && nzchar(slot)) {
          by_slot[[slot]] <- ds
        }
        if (is.null(by_id[[ds_id]])) by_id[[ds_id]] <- ds
      }
    }
  }

  dataset_paths <- work$dataset_paths
  if (is.list(dataset_paths)) {
    for (raw_id in names(dataset_paths)) {
      p <- dataset_paths[[raw_id]]
      if (is.character(p) && nzchar(p) && is.null(by_id[[raw_id]])) {
        by_id[[raw_id]] <- open_ds(raw_id, p)
      }
    }
  }

  dataset_slots <- work$dataset_slots
  if (is.list(dataset_slots) && length(dataset_slots) > 0L) {
    slotted <- list()
    for (slot_name in names(dataset_slots)) {
      ds_id <- as.character(dataset_slots[[slot_name]])
      if (!is.null(by_slot[[slot_name]])) slotted[[slot_name]] <- by_slot[[slot_name]]
      else if (!is.null(by_id[[ds_id]])) slotted[[slot_name]] <- by_id[[ds_id]]
    }
    return(slotted)
  }

  by_id
}

.error_document <- function(title, message, severity = "error") {
  is_warn <- identical(severity, "warning")
  node <- list(
    type    = "callout",
    id      = "worker_error",
    title   = as.character(title)[1L],
    content = as.character(message)[1L],
    level   = severity,
    status  = if (is_warn) "complete" else "error"
  )
  if (!is_warn) {
    node$error <- list(code = "analysis_error", message = as.character(message)[1L])
  }
  list(
    schemaVersion = "neo-v2",
    status        = "error",
    nodes         = I(list(node)),
    error         = TRUE,
    errorMessage  = as.character(message)[1L],
    title         = as.character(title)[1L]
  )
}

.write_results_json_atomic <- function(output_dir, results) {
  if (is.null(output_dir) || !nzchar(output_dir)) return(invisible(NULL))
  tryCatch({
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    tmp <- file.path(output_dir, "results.json.tmp")
    dst <- file.path(output_dir, "results.json")
    writeLines(jasp_to_json(results), tmp, useBytes = TRUE)
    file.rename(tmp, dst)
  }, error = function(e) {
    cat(sprintf("[r-ng-worker] WARN: failed to write results.json in %s: %s\n",
                output_dir, conditionMessage(e)), file = stderr())
  })
  invisible(NULL)
}

#' Execute a single orchestrator `kind: "plot_render"` work envelope in-process.
#' @export
execute_plot_render_item <- function(work, modules) {
  payload <- work$payload %||% list()
  mod_name <- as.character(payload$module %||% "")
  req_ver <- as.character(payload$module_version %||% "")
  node_id <- as.character(payload$node_id %||% "")
  recipe_name <- as.character(payload$recipe %||% "")
  recipe_key <- as.character(payload$recipe_key %||% "")
  args_ref <- as.character(payload$args_ref %||% "")
  data_refs <- if (is.list(payload$data_refs)) payload$data_refs else NULL
  fmt <- tolower(trimws(as.character(payload$format %||% "svg")[1L]))
  width <- max(64L, as.integer(payload$width %||% 480L))
  height <- max(64L, as.integer(payload$height %||% 320L))
  dpi <- max(72L, as.integer(payload$dpi %||% 96L))
  theme <- if (is.list(payload$theme)) payload$theme else NULL
  params <- if (is.list(payload$params)) payload$params else NULL
  output_dir <- as.character(work$output_dir %||% "")

  mod <- modules[[mod_name]]
  if (is.null(mod)) {
    return(list(
      status         = "fatalError",
      payload        = list(node_id = node_id, error = sprintf("R NG module '%s' is not loaded in this worker.", mod_name)),
      module_version = req_ver
    ))
  }
  if (!nzchar(output_dir)) {
    return(list(
      status         = "fatalError",
      payload        = list(node_id = node_id, error = "plot_render work missing output_dir."),
      module_version = mod$version
    ))
  }

  tryCatch({
    rec_def <- jasp_module_get_plot_recipe(mod, recipe_name)
    out <- jasp_render_saved_plot_recipe(
      rec_def,
      output_dir = output_dir,
      recipe_key = recipe_key,
      args_ref   = args_ref,
      data_refs  = data_refs,
      format     = fmt,
      width      = width,
      height     = height,
      dpi        = dpi,
      theme      = theme,
      params     = params
    )
    list(
      status         = "complete",
      payload        = list(
        node_id = node_id,
        asset   = out$asset,
        format  = fmt,
        width   = width,
        height  = height,
        dpi     = dpi
      ),
      module_version = mod$version
    )
  }, error = function(e) {
    cat(sprintf("[r-ng-worker] plot_render error in %s::%s: %s\n",
                mod_name, recipe_name, conditionMessage(e)), file = stderr())
    list(
      status         = "fatalError",
      payload        = list(node_id = node_id, error = conditionMessage(e)),
      module_version = mod$version
    )
  })
}

.decode_option_errors <- function(opt_errs, decode_fn) {
  if (is.null(opt_errs) || length(opt_errs) == 0L) return(NULL)
  out <- list()
  for (item in opt_errs) {
    if (!is.list(item) || is.null(item$option)) next
    opt_s <- as.character(item$option)[1L]
    if (is.na(opt_s) || !nzchar(trimws(opt_s))) next
    entry <- list(
      option  = opt_s,
      message = decode_fn(item$message, fallback = "Invalid option value.")
    )
    if (!is.null(item$variable) && length(item$variable) > 0L) {
      var_raw <- as.character(item$variable)[1L]
      if (!is.na(var_raw) && nzchar(var_raw)) {
        entry$variable <- decode_fn(var_raw, fallback = var_raw)
      }
    }
    if (!is.null(item$code) && length(item$code) > 0L) {
      code_s <- as.character(item$code)[1L]
      if (!is.na(code_s) && nzchar(code_s)) entry$code <- code_s
    }
    out[[length(out) + 1L]] <- entry
  }
  if (length(out) == 0L) NULL else out
}

.build_analysis_result_payload <- function(out) {
  res_payload <- list(results = out$results)
  if (identical(out$status, "complete") && !is.null(out$data_outputs)) {
    res_payload$data_outputs <- out$data_outputs
  }
  if (identical(out$status, "validationError") &&
      !is.null(out$option_errors) && length(out$option_errors) > 0L) {
    res_payload$option_errors <- I(unname(out$option_errors))
  }
  res_payload
}

#' Execute a single orchestrator `work` envelope in-process (callable from tests or `run_worker()`).
#' @export
execute_work_item <- function(work, modules, poll_cancel = NULL,
                              on_progress = NULL, on_partial_results = NULL,
                              use_cache = TRUE, cas_root = NULL, dev_mode = FALSE) {
  payload <- work$payload %||% list()
  mod_name <- as.character(payload$module %||% "")
  analysis_name <- as.character(payload$analysis %||% "")
  options <- payload$options %||% list()
  req_ver <- as.character(payload$module_version %||% "")
  output_dir <- work$output_dir
  work_id <- as.character(work$work_id %||% "")

  mod <- modules[[mod_name]]
  if (is.null(mod)) {
    return(list(
      status         = "fatalError",
      results        = .error_document(if (nzchar(analysis_name)) analysis_name else "Error",
                                       sprintf("R NG module '%s' is not loaded in this worker.", mod_name)),
      module_version = req_ver,
      stats          = NULL,
      data_outputs   = NULL,
      option_errors  = NULL
    ))
  }

  analysis_fn <- tryCatch(jasp_module_get_analysis(mod, analysis_name), error = function(e) NULL)
  if (is.null(analysis_fn)) {
    return(list(
      status         = "fatalError",
      results        = .error_document(if (nzchar(analysis_name)) analysis_name else "Error",
                                       sprintf("Analysis '%s' not found in module '%s'.", analysis_name, mod_name)),
      module_version = mod$version,
      stats          = NULL,
      data_outputs   = NULL,
      option_errors  = NULL
    ))
  }

  cas <- NULL
  scratch_dir <- if (!is.null(output_dir) && nzchar(output_dir)) output_dir else tempdir()
  if (isTRUE(use_cache)) {
    if (!is.null(cas_root) && nzchar(cas_root)) {
      safe_wid <- .safe_file_token(work_id, fallback = "_default", max_len = 64L)
      cas <- jasp_local_disk_cas(file.path(cas_root, safe_wid))
    } else if (!is.null(output_dir) && nzchar(output_dir)) {
      cas <- jasp_local_disk_cas(file.path(dirname(output_dir), ".jasp_cas"))
    }
  }

  resolved_datasets <- list()
  decode_err <- function(msg, fallback = "Analysis error.") {
    out <- if (is.null(msg) || length(msg) == 0L) "" else paste(as.character(msg), collapse = " ")
    if (is.na(out) || !nzchar(trimws(out))) out <- fallback
    for (ds in resolved_datasets) out <- ds$decode_text(out)
    out
  }

  tryCatch(
    {
      resolved_datasets <- .resolve_datasets_from_work(work)
      spec <- attr(analysis_fn, "jasp_analysis")
      input_mode <- if (!is.null(spec)) spec$input_mode else .infer_input_mode(analysis_fn)
      run_data <- if (identical(input_mode, "none")) {
        NULL
      } else if (identical(input_mode, "multi")) {
        resolved_datasets
      } else {
        if (length(resolved_datasets) > 0L) {
          resolved_datasets[[1L]]
        } else {
          empty_path <- file.path(scratch_dir, "_empty.arrow")
          empty_ds <- jasp_dataset_from_df(data.frame(), empty_path, dataset_id = "empty")
          resolved_datasets <- list(empty = empty_ds)
          empty_ds
        }
      }

      raw_overrides <- payload$limitOverrides
      limit_overrides <- if (is.list(raw_overrides) || is.character(raw_overrides)) {
        as.character(unlist(raw_overrides, use.names = FALSE))
      } else {
        NULL
      }

      out <- jasp_run_analysis(
        analysis_fn,
        data               = run_data,
        options            = options,
        cache              = cas,
        poll_cancel        = poll_cancel,
        on_progress        = on_progress,
        on_partial_results = on_partial_results,
        limit_overrides    = limit_overrides,
        output_dir         = output_dir,
        dev_mode           = dev_mode
      )
      list(
        status         = "complete",
        results        = out$document,
        module_version = mod$version,
        stats          = out$stats,
        data_outputs   = out$data_outputs,
        option_errors  = NULL
      )
    },
    jasp_cancelled = function(cnd) {
      list(
        status         = "aborted",
        results        = list(title = "aborted", errorMessage = "The analysis was aborted."),
        module_version = mod$version,
        stats          = NULL,
        data_outputs   = NULL,
        option_errors  = NULL
      )
    },
    jasp_validation_error = function(e) {
      opt_errs <- .decode_option_errors(e$option_errors, decode_err)
      list(
        status         = "validationError",
        results        = .error_document(if (nzchar(analysis_name)) analysis_name else "Validation Error",
                                         decode_err(conditionMessage(e)), severity = "warning"),
        module_version = mod$version,
        stats          = NULL,
        data_outputs   = NULL,
        option_errors  = opt_errs
      )
    },
    error = function(e) {
      cat(sprintf("[r-ng-worker] analysis error in %s::%s: %s\n",
                  mod_name, analysis_name, conditionMessage(e)), file = stderr())
      list(
        status         = "fatalError",
        results        = .error_document(if (nzchar(analysis_name)) analysis_name else "Analysis Error",
                                         decode_err(conditionMessage(e)), severity = "error"),
        module_version = mod$version,
        stats          = NULL,
        data_outputs   = NULL,
        option_errors  = NULL
      )
    }
  )
}

.detect_r_ide <- function() {
  if (nzchar(Sys.getenv("POSITRON", "")) || nzchar(Sys.getenv("POSITRON_VERSION", ""))) return("positron")
  if (nzchar(Sys.getenv("RSTUDIO", ""))) return("rstudio")
  if (nzchar(Sys.getenv("VSCODE_PID", "")) || identical(Sys.getenv("TERM_PROGRAM", ""), "vscode")) return("vscode")
  NULL
}

#' Connect to `jasp-orchestrator`, register R NG modules, and serve work until shutdown.
#' @export
run_worker <- function(control_url = NULL,
                       dev = NULL,
                       module_filter = NULL,
                       modules = NULL,
                       lib_paths = .libPaths(),
                       idle_timeout_s = 3600,
                       priority = NULL,
                       no_ui = FALSE,
                       use_cache = TRUE,
                       fresh_cas = NULL,
                       auto_reload_paths = NULL,
                       on_registered = NULL) {
  if (is.null(control_url) || !nzchar(trimws(control_url))) {
    control_url <- discover_worker_url()
  }
  dial_control_url <- normalize_nng_url(control_url)

  is_provisioned <- identical(Sys.getenv("JASP_ORCH_PROVISIONED", ""), "1")
  is_dev <- if (is.null(dev)) (!is_provisioned || identical(Sys.getenv("JASP_RUNNER_DEV", ""), "1")) else isTRUE(dev)
  spawn_id <- trimws(Sys.getenv("JASP_ORCH_SPAWN_ID", ""))
  eff_priority <- if (!is.null(priority)) as.integer(priority) else if (is_dev) 10L else 0L
  eff_fresh_cas <- if (!is.null(fresh_cas)) isTRUE(fresh_cas) else is_dev
  log_prefix <- if (is_dev) "[dev-r-ng]" else "[r-ng-worker]"

  all_modules <- if (!is.null(modules)) {
    if (inherits(modules, "jasp_module")) stats::setNames(list(modules), modules$name)
    else modules
  } else {
    jasp_discover_modules(lib_paths = lib_paths, include_loaded = is_dev, modules = module_filter)
  }
  if (!is.null(module_filter) && nzchar(module_filter)) {
    all_modules <- all_modules[intersect(names(all_modules), module_filter)]
  }
  if (length(all_modules) == 0L) {
    stop("No R NG JASP modules discovered (expected jasp-module.json with runtime='r-ng').", call. = FALSE)
  }

  capabilities <- lapply(unname(all_modules), function(m) {
    cap <- list(
      kind    = "analysis_ng",
      name    = m$name,
      version = m$version
    )
    if (!isTRUE(no_ui) && !is.null(m$ui_dir) && dir.exists(m$ui_dir)) {
      cap$base_uri <- .dir_to_file_uri(m$ui_dir)
    }
    cap
  })

  sdk_ver <- tryCatch(as.character(utils::packageVersion("jaspNg")), error = function(e) "0.1.0")
  env_meta <- list(
    runtime         = "r-ng",
    runtime_version = as.character(getRversion()),
    r_version       = as.character(getRversion()),
    sdk_version     = sdk_ver,
    interactive     = interactive(),
    view_formats    = I(list("jasp-table-v3")),
    result_schemas  = I(list("neo-v2"))
  )
  ide <- .detect_r_ide()
  if (!is.null(ide)) env_meta$ide <- ide

  req_runner_id <- sprintf("%s-%d", if (is_dev) "dev-r-ng" else "r-ng-runner", Sys.getpid())
  reg_msg <- list(
    v            = 1L,
    id           = sprintf("rng-reg-%d-%s", Sys.getpid(), format(Sys.time(), "%s")),
    type         = "register",
    runner_id    = req_runner_id,
    capabilities = I(capabilities),
    priority     = eff_priority,
    dev          = is_dev,
    environment  = env_meta
  )
  if (nzchar(spawn_id)) reg_msg$spawn_id <- spawn_id

  cat(sprintf("%s dialling orchestrator at %s (modules=[%s], dev=%s, spawn_id=%s)\n",
              log_prefix, dial_control_url,
              paste(vapply(all_modules, function(m) paste0(m$name, "@", m$version), character(1L)), collapse = ", "),
              is_dev, if (nzchar(spawn_id)) spawn_id else "-"))

  req <- nanonext::socket("req", dial = dial_control_url)
  req_open <- TRUE
  on.exit(if (req_open) suppressWarnings(try(close(req), silent = TRUE)), add = TRUE)

  nanonext::send(req, pack_frame(reg_msg), mode = "raw", block = 5000L)
  cv_reg <- nanonext::cv()
  ra_reg <- nanonext::recv_aio(req, mode = "raw", cv = cv_reg)
  if (!nanonext::until(cv_reg, 10000L)) {
    stop(sprintf("%s register_ack timeout (is jasp-orchestrator running?)", log_prefix), call. = FALSE)
  }
  ack_raw <- nanonext::call_aio(ra_reg)$data
  if (.is_nng_err(ack_raw) || length(ack_raw) == 0L) {
    stop(sprintf("%s register_ack failed", log_prefix), call. = FALSE)
  }
  ack <- unpack_frame(ack_raw)$msg
  if (!isTRUE(ack$ok)) {
    stop(sprintf("%s registration rejected: %s", log_prefix, as.character(ack$reason %||% "?")), call. = FALSE)
  }
  runner_id <- as.character(ack$runner_id %||% req_runner_id)
  channel_url <- normalize_nng_url(resolve_channel_url(ack$channel_url, dial_control_url))
  req_open <- FALSE
  suppressWarnings(try(close(req), silent = TRUE))

  if (is.function(on_registered)) on_registered(runner_id, channel_url)
  cat(sprintf("%s attached as %s on %s\n", log_prefix, runner_id, channel_url))
  if (is_dev) {
    cat(sprintf("%s ready -- run analyses in JASP (press Stop / Esc / Ctrl+C to detach)\n", log_prefix))
  }

  cas_root <- NULL
  if (isTRUE(use_cache) && isTRUE(eff_fresh_cas)) {
    cas_root <- tempfile(sprintf("jasp-dev-cas-%d-", Sys.getpid()))
    dir.create(cas_root, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(cas_root, recursive = TRUE, force = TRUE), add = TRUE)
  }

  sock <- nanonext::socket("poly", dial = channel_url)
  cv <- nanonext::cv()
  nanonext::pipe_notify(sock, cv = cv, remove = TRUE, flag = TRUE)

  seq_counter <- 0L
  next_id <- function(prefix) {
    seq_counter <<- seq_counter + 1L
    sprintf("%s-%d-%d", prefix, Sys.getpid(), seq_counter)
  }

  detached <- FALSE
  cleanup_sock <- function() {
    if (!detached) {
      detached <<- TRUE
      try(nanonext::send(sock, pack_frame(list(
        v = 1L, id = next_id("rng-dereg"), type = "deregister", runner_id = runner_id
      )), mode = "raw", block = 250L), silent = TRUE)
      Sys.sleep(0.05)
      try(close(sock), silent = TRUE)
    }
  }
  on.exit(cleanup_sock(), add = TRUE)

  # Optional auto-reload mtime tracking for dev-attach (`pkgload::load_all()`)
  reload_mtimes <- list()
  if (!is.null(auto_reload_paths) && requireNamespace("pkgload", quietly = TRUE)) {
    for (rp in auto_reload_paths) {
      r_files <- list.files(file.path(rp, "R"), pattern = "\\.[Rr]$", full.names = TRUE)
      reload_mtimes[[rp]] <- if (length(r_files) > 0L) max(as.numeric(file.info(r_files)$mtime), na.rm = TRUE) else 0
    }
  }

  maybe_auto_reload <- function() {
    if (length(reload_mtimes) == 0L) return(invisible(NULL))
    for (rp in names(reload_mtimes)) {
      r_files <- list.files(file.path(rp, "R"), pattern = "\\.[Rr]$", full.names = TRUE)
      cur <- if (length(r_files) > 0L) max(as.numeric(file.info(r_files)$mtime), na.rm = TRUE) else 0
      if (cur > reload_mtimes[[rp]]) {
        reload_mtimes[[rp]] <<- cur
        cat(sprintf("%s source change detected in %s; reloading via pkgload::load_all()\n", log_prefix, rp))
        try(pkgload::load_all(rp, quiet = TRUE), silent = TRUE)
        all_modules <<- jasp_discover_modules(lib_paths = lib_paths, include_loaded = TRUE, modules = names(all_modules))
      }
    }
    invisible(NULL)
  }

  has_idle_limit <- !is.null(idle_timeout_s) && is.finite(idle_timeout_s)

  tryCatch({
    repeat {
      nanonext::send(sock, pack_frame(list(v = 1L, id = next_id("rng-act"), type = "activity")),
                     mode = "raw", block = 500L)

      ra <- nanonext::recv_aio(sock, mode = "raw", cv = cv)
      t_wait <- proc.time()[["elapsed"]]
      got_msg <- FALSE
      repeat {
        if (nanonext::until(cv, 250L)) {
          got_msg <- TRUE
          break
        }
        if (has_idle_limit && (proc.time()[["elapsed"]] - t_wait) >= idle_timeout_s) {
          try(nanonext::stop_aio(ra), silent = TRUE)
          break
        }
      }
      if (!got_msg) {
        cat(sprintf("%s idle timeout reached; detaching\n", log_prefix))
        break
      }
      if (.aio_pending(ra)) {
        try(nanonext::stop_aio(ra), silent = TRUE)
        cat(sprintf("%s orchestrator pipe closed; detaching\n", log_prefix))
        break
      }
      raw_in <- nanonext::call_aio(ra)$data
      if (.is_nng_err(raw_in) || length(raw_in) == 0L) {
        cat(sprintf("%s orchestrator disconnected; detaching\n", log_prefix))
        break
      }

      parsed <- tryCatch(unpack_frame(raw_in), error = function(e) NULL)
      if (is.null(parsed)) next
      work <- parsed$msg
      mtype <- as.character(work$type %||% "")
      if (!identical(mtype, "work")) {
        if (identical(mtype, "shutdown")) {
          cat(sprintf("%s received shutdown; detaching cleanly\n", log_prefix))
          break
        }
        if (identical(mtype, "abort")) {
          cat(sprintf("%s raced abort ignored at loop-top (work_id=%s)\n", log_prefix, work$work_id %||% "?"))
        }
        next
      }

      maybe_auto_reload()

      work_id <- as.character(work$work_id %||% "")
      revision <- as.integer(work$revision %||% 0L)
      session_id <- as.character(work$session_id %||% "")
      reply_to <- work$id
      work_kind <- as.character(work$kind %||% "analysis_ng")

      if (identical(work_kind, "plot_render")) {
        rname <- as.character((work$payload %||% list())$recipe %||% "?")
        t0 <- proc.time()[["elapsed"]]
        pr_out <- execute_plot_render_item(work, all_modules)
        term_pr <- list(
          v              = 1L,
          id             = next_id("rng-pr"),
          reply_to       = reply_to,
          session_id     = session_id,
          type           = "result",
          work_id        = work_id,
          revision       = revision,
          status         = pr_out$status,
          kind           = "plot_render",
          module_version = pr_out$module_version,
          payload        = pr_out$payload
        )
        if (!identical(pr_out$status, "complete") && !is.null(pr_out$payload$error)) {
          term_pr$message <- as.character(pr_out$payload$error)[1L]
        }
        nanonext::send(sock, pack_frame(term_pr), mode = "raw", block = 5000L)
        dt_ms <- (proc.time()[["elapsed"]] - t0) * 1000.0
        cat(sprintf("%s -> plot_render work_id=%s recipe=%s status=%s (%.1f ms)\n",
                    log_prefix, work_id, rname, pr_out$status, dt_ms))
        next
      }

      aname <- as.character((work$payload %||% list())$analysis %||% "?")
      cat(sprintf("%s <- work work_id=%s rev=%d analysis=%s\n", log_prefix, work_id, revision, aname))
      t0 <- proc.time()[["elapsed"]]

      # Arm non-blocking two-plane abort watcher (`nanonext::recv_aio`)!
      ab_state <- new.env(parent = emptyenv())
      ab_state$hit <- FALSE
      ab_state$pipe_closed <- FALSE
      ab_state$aio <- tryCatch(nanonext::recv_aio(sock, mode = "raw"), error = function(e) NULL)

      poll_abort <- function() {
        # Check whether the orchestrator pipe closed mid-analysis (`pipe_notify` incremented `cv`).
        if (!isTRUE(ab_state$pipe_closed) && nanonext::cv_value(cv) > 0L) {
          ab_state$pipe_closed <- TRUE
          ab_state$hit <- TRUE
          cat(sprintf("%s orchestrator pipe closed mid-work (work_id=%s); aborting\n", log_prefix, work_id))
          return(TRUE)
        }
        ra_ab <- ab_state$aio
        if (!is.null(ra_ab) && !.aio_pending(ra_ab)) {
          ab_state$aio <- NULL
          raw_ab <- ra_ab$data
          if (!.is_nng_err(raw_ab) && length(raw_ab) > 0L) {
            p_ab <- tryCatch(unpack_frame(raw_ab)$msg, error = function(e) NULL)
            if (is.list(p_ab) && identical(p_ab$type, "abort") && identical(as.character(p_ab$work_id %||% ""), work_id)) {
              ab_state$hit <- TRUE
              cat(sprintf("%s abort received for work_id=%s\n", log_prefix, work_id))
            } else {
              # Re-arm if it was a stale abort for another work
              ab_state$aio <- tryCatch(nanonext::recv_aio(sock, mode = "raw"), error = function(e) NULL)
            }
          } else {
            ab_state$pipe_closed <- TRUE
            ab_state$hit <- TRUE
          }
        }
        isTRUE(ab_state$hit)
      }

      on_progress <- function(ev) {
        if (isTRUE(ab_state$hit)) return(invisible(NULL))
        val <- if (!is.null(ev$fraction)) max(0L, min(100L, as.integer(round(ev$fraction * 100)))) else 0L
        partial <- list(
          v          = 1L,
          id         = next_id("rng-prog"),
          reply_to   = reply_to,
          session_id = session_id,
          type       = "result",
          work_id    = work_id,
          revision   = revision,
          status     = "running",
          kind       = "analysis_ng",
          progress   = list(value = val, label = as.character(ev$message %||% ""), phase = "compute"),
          payload    = list(results = NULL)
        )
        try(nanonext::send(sock, pack_frame(partial), mode = "raw", block = 500L), silent = TRUE)
        invisible(NULL)
      }

      on_partial <- function(doc) {
        if (isTRUE(ab_state$hit)) return(invisible(NULL))
        partial <- list(
          v          = 1L,
          id         = next_id("rng-part"),
          reply_to   = reply_to,
          session_id = session_id,
          type       = "result",
          work_id    = work_id,
          revision   = revision,
          status     = "running",
          kind       = "analysis_ng",
          payload    = list(results = doc)
        )
        try(nanonext::send(sock, pack_frame(partial), mode = "raw", block = 500L), silent = TRUE)
        invisible(NULL)
      }

      out <- execute_work_item(
        work,
        all_modules,
        poll_cancel        = poll_abort,
        on_progress        = on_progress,
        on_partial_results = on_partial,
        use_cache          = use_cache,
        cas_root           = cas_root,
        dev_mode           = is_dev
      )

      # Disarm abort aio cleanly
      poll_abort()
      if (!is.null(ab_state$aio)) {
        try(nanonext::stop_aio(ab_state$aio), silent = TRUE)
        ab_state$aio <- NULL
      }
      if (isTRUE(ab_state$pipe_closed) || nanonext::cv_value(cv) > 0L) {
        cat(sprintf("%s orchestrator disconnected during work_id=%s; detaching\n", log_prefix, work_id))
        break
      }
      if (isTRUE(ab_state$hit) && !identical(out$status, "aborted")) {
        out$status <- "aborted"
        out$results <- list(title = "aborted", errorMessage = "The analysis was aborted.")
        out$data_outputs <- NULL
        out$option_errors <- NULL
      }

      if (!identical(out$status, "aborted")) {
        .write_results_json_atomic(work$output_dir, out$results)
      }

      res_payload <- .build_analysis_result_payload(out)
      terminal <- list(
        v              = 1L,
        id             = next_id("rng-res"),
        reply_to       = reply_to,
        session_id     = session_id,
        type           = "result",
        work_id        = work_id,
        revision       = revision,
        status         = out$status,
        kind           = "analysis_ng",
        module_version = out$module_version,
        payload        = res_payload
      )
      nanonext::send(sock, pack_frame(terminal), mode = "raw", block = 5000L)

      dt_ms <- (proc.time()[["elapsed"]] - t0) * 1000.0
      cas_note <- if (is_dev && !is.null(out$stats) && isTRUE(use_cache)) {
        sprintf(", cas: %d hit(s) [%d salsa], %d persisted",
                out$stats$hits, out$stats$salsa_hits, out$stats$misses_persisted)
      } else {
        ""
      }
      cat(sprintf("%s -> result work_id=%s rev=%d status=%s (%.1f ms%s)\n",
                  log_prefix, work_id, revision, out$status, dt_ms, cas_note))
    }
  }, interrupt = function(e) {
    cat(sprintf("\n%s interrupted; detaching cleanly from JASP\n", log_prefix))
  })

  cleanup_sock()
  invisible(NULL)
}
