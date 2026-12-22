# Generalized, language-agnostic Custom Plot Recipe system for NEO JASP R NG SDK.
#
# Mirrors Python `jasp.custom_plots` 1:1 over the `neo-v2` + `plot_render` wire contract:
#   1. Zero closures / zero RDS: recipes are named top-level pure functions
#      `function(args, data, ctx)` returning raw bytes, SVG text, or an output file path.
#   2. Small structured inputs live in plain JSON (`recipes/<key>.json`); large tabular
#      plot data lives in Arrow IPC sidecars (`recipes/<key>_<name>.arrow`).
#   3. Format-typed (`"svg"`, `"png"`, or future extensible viewer kinds like `"gltf"`).
#   4. `resizable = TRUE` by default (critical for crisp PNG resize & 300-DPI export);
#      authors can opt out with `resizable = FALSE`.
#   5. Rendering library agnostic: works with base R, `grid`, `ragg`, `svglite`, `ggplot2`,
#      `qgraph`, `semPlot`, or raw SVG strings (see optional clearly-named helpers in
#      `jaspGraphsNg`: `jg_ggplot_render_helper()`, `jg_base_plot_render_helper()`).

.plot_recipe_registry <- new.env(parent = emptyenv())

.safe_plot_token <- function(raw, fallback = "item", max_len = 48L) {
  cleaned <- gsub("[^A-Za-z0-9_\\-]+", "_", as.character(raw %||% ""))
  cleaned <- gsub("^_+|_+$", "", cleaned)
  if (!nzchar(cleaned)) cleaned <- fallback
  substr(cleaned, 1L, max_len)
}

.atomic_write_raw <- function(path, raw_bytes) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- file.path(dirname(path), sprintf(".%s.%d.tmp", basename(path), Sys.getpid()))
  writeBin(raw_bytes, tmp)
  file.rename(tmp, path)
  invisible(path)
}

.resolve_safe_recipe_path <- function(base_dir, rel_path) {
  clean <- trimws(gsub("\\\\", "/", as.character(rel_path %||% "")))
  if (!nzchar(clean) || startsWith(clean, "/") || grepl("^[A-Za-z]:", clean)) {
    stop(sprintf("Unsafe relative recipe path: '%s'", clean), call. = FALSE)
  }
  parts <- strsplit(clean, "/", fixed = TRUE)[[1L]]
  if (any(parts == "..")) {
    stop(sprintf("Unsafe relative recipe path: '%s'", clean), call. = FALSE)
  }
  base_norm <- normalizePath(base_dir, winslash = "/", mustWork = TRUE)
  cand <- normalizePath(file.path(base_norm, clean), winslash = "/", mustWork = FALSE)
  prefix <- if (endsWith(base_norm, "/")) base_norm else paste0(base_norm, "/")
  if (!startsWith(cand, prefix)) {
    stop(sprintf("Recipe path escapes results directory: '%s'", clean), call. = FALSE)
  }
  cand
}

#' Declare a UI parameter control for a custom plot recipe.
#' @export
jasp_plot_param <- function(key,
                            label,
                            default = NULL,
                            type = NULL,
                            choices = NULL,
                            min = NULL,
                            max = NULL,
                            step = NULL,
                            color = FALSE,
                            description = NULL) {
  if (!is.character(key) || length(key) != 1L || !nzchar(trimws(key))) {
    stop("jasp_plot_param() requires a non-empty string `key`.", call. = FALSE)
  }
  norm_options <- NULL
  if (!is.null(choices)) {
    inferred_type <- "select"
    if (is.character(choices) && !is.null(names(choices))) {
      nms <- names(choices)
      norm_options <- lapply(seq_along(choices), function(i) {
        val <- if (nzchar(nms[i])) nms[i] else unname(choices[i])
        list(value = as.character(val), label = as.character(unname(choices[i])))
      })
      if (is.null(default) && length(norm_options) > 0L) {
        default <- norm_options[[1L]]$value
      }
    } else if (is.character(choices)) {
      norm_options <- as.list(as.character(choices))
      if (is.null(default) && length(choices) > 0L) default <- as.character(choices[1L])
    } else if (is.list(choices)) {
      norm_options <- choices
    } else {
      stop("jasp_plot_param() `choices` must be a character vector or list.", call. = FALSE)
    }
  } else if (!is.null(type)) {
    inferred_type <- match.arg(type, c("number", "boolean", "select", "string", "color"))
  } else if (isTRUE(color)) {
    inferred_type <- "color"
  } else if (is.logical(default) && length(default) == 1L) {
    inferred_type <- "boolean"
  } else if (is.numeric(default) && length(default) == 1L) {
    inferred_type <- "number"
  } else {
    inferred_type <- "string"
  }

  out <- list(
    key   = as.character(key)[1L],
    label = as.character(label)[1L],
    type  = inferred_type
  )
  if (!is.null(default)) out$default <- default
  if (!is.null(min)) out$min <- as.numeric(min)[1L]
  if (!is.null(max)) out$max <- as.numeric(max)[1L]
  if (!is.null(step)) out$step <- as.numeric(step)[1L]
  if (!is.null(norm_options)) out$options <- I(unname(norm_options))
  if (!is.null(description)) out$description <- as.character(description)[1L]
  out
}

#' Build a typed `PlotRenderContext` list passed to custom plot recipes.
#' @export
jasp_plot_render_context <- function(width = 480L,
                                     height = 320L,
                                     dpi = 96L,
                                     format = "svg",
                                     theme = list(mode = "light"),
                                     params = list()) {
  w <- max(64L, as.integer(width))
  h <- max(64L, as.integer(height))
  d <- max(72L, as.integer(dpi))
  th <- if (is.list(theme)) theme else list(mode = "light")
  is_dark <- identical(tolower(as.character(th$mode %||% "light")[1L]), "dark")
  bg <- if (is.character(th$background) && nzchar(th$background[1L])) {
    th$background[1L]
  } else if (is_dark) {
    "#111827"
  } else {
    "#ffffff"
  }
  fg <- if (is.character(th$foreground) && nzchar(th$foreground[1L])) {
    th$foreground[1L]
  } else if (is_dark) {
    "#f3f4f6"
  } else {
    "#111827"
  }
  list(
    width        = w,
    height       = h,
    dpi          = d,
    format       = tolower(trimws(as.character(format)[1L])),
    theme        = th,
    params       = if (is.list(params)) params else list(),
    width_in     = max(0.5, as.numeric(w) / 96.0),
    height_in    = max(0.5, as.numeric(h) / 96.0),
    pixel_width  = max(1L, as.integer(round(as.numeric(w) * as.numeric(d) / 96.0))),
    pixel_height = max(1L, as.integer(round(as.numeric(h) * as.numeric(d) / 96.0))),
    is_dark      = is_dark,
    background   = bg,
    foreground   = fg
  )
}

#' Register a top-level pure custom plot recipe `function(args, data, ctx)`.
#'
#' Works both directly (`jasp_plot_recipe("name", fn = function(args, data, ctx) ...)`)
#' and with the infix decorator (`jasp_plot_recipe("name", format = "png") %jasp% function(args, data, ctx) ...`).
#' @export
jasp_plot_recipe <- function(name,
                             format = "svg",
                             resizable = TRUE,
                             lock_aspect_ratio = FALSE,
                             params = list(),
                             fn = NULL) {
  clean_name <- trimws(as.character(name)[1L])
  if (!nzchar(clean_name)) {
    stop("jasp_plot_recipe() requires a non-empty string `name`.", call. = FALSE)
  }
  clean_fmt <- tolower(trimws(as.character(format)[1L]))
  if (!nzchar(clean_fmt)) {
    stop("jasp_plot_recipe() requires a non-empty `format` (e.g. 'svg' or 'png').", call. = FALSE)
  }

  wrap <- function(target) {
    if (!is.function(target)) {
      stop("jasp_plot_recipe() target must be a function(args, data, ctx).", call. = FALSE)
    }
    rec <- structure(
      list(
        name              = clean_name,
        fn                = target,
        format            = clean_fmt,
        resizable         = isTRUE(resizable),
        lock_aspect_ratio = isTRUE(lock_aspect_ratio),
        params            = if (is.list(params)) unname(params) else list()
      ),
      class = "jasp_plot_recipe"
    )
    .plot_recipe_registry[[clean_name]] <- rec
    rec
  }

  if (!is.null(fn)) return(wrap(fn))
  structure(wrap, class = c("jasp_decorator", "function"))
}

#' Look up a registered custom plot recipe by name.
#' @export
jasp_get_registered_plot_recipe <- function(name) {
  nm <- as.character(name)[1L]
  if (exists(nm, envir = .plot_recipe_registry, inherits = FALSE)) {
    return(.plot_recipe_registry[[nm]])
  }
  NULL
}

.default_recipe_params <- function(recipe_def) {
  out <- list()
  for (p in recipe_def$params) {
    if (is.list(p) && !is.null(p$key) && !is.null(p$default)) {
      out[[as.character(p$key)[1L]]] <- p$default
    }
  }
  out
}

.merge_recipe_params <- function(recipe_def, overrides = NULL) {
  merged <- .default_recipe_params(recipe_def)
  if (is.list(overrides) && length(overrides) > 0L) {
    for (k in names(overrides)) {
      if (!is.null(overrides[[k]])) merged[[k]] <- overrides[[k]]
    }
  }
  merged
}

.validate_plain_json_args <- function(x, path = "args") {
  if (is.null(x)) return(NULL)
  if (is.function(x)) {
    stop(sprintf(
      "Custom plot recipe '%s' contains a function/closure. Recipes must be closure-free: pass plain JSON in `args` and data.frames in `data`.",
      path
    ), call. = FALSE)
  }
  if (is.environment(x) || inherits(x, "externalptr")) {
    stop(sprintf(
      "Custom plot recipe '%s' contains an environment or external pointer. Recipes must be closure-free.",
      path
    ), call. = FALSE)
  }
  if (is.data.frame(x) || inherits(x, "ArrowTabular")) {
    stop(sprintf(
      "Custom plot recipe '%s' contains a data.frame/Arrow table. Pass tabular data via `data = list(name = df)` so it is stored as an Arrow IPC sidecar.",
      path
    ), call. = FALSE)
  }
  if (is.atomic(x)) {
    if (is.numeric(x)) {
      x[!is.finite(x)] <- NA_real_
    }
    return(x)
  }
  if (is.list(x)) {
    nms <- names(x)
    out <- vector("list", length(x))
    for (i in seq_along(x)) {
      child_path <- if (!is.null(nms) && nzchar(nms[i])) paste0(path, "$", nms[i]) else sprintf("%s[[%d]]", path, i)
      out[[i]] <- .validate_plain_json_args(x[[i]], path = child_path)
    }
    if (!is.null(nms)) names(out) <- nms
    return(out)
  }
  stop(sprintf(
    "Custom plot recipe '%s' contains unsupported class '%s'. Pass plain JSON values in `args` and data.frames in `data`.",
    path, paste(class(x), collapse = "/")
  ), call. = FALSE)
}

.coerce_recipe_raw_bytes <- function(res) {
  if (is.raw(res)) return(res)
  if (is.character(res) && length(res) == 1L && !is.na(res)) {
    # If it looks like inline text (SVG XML / multi-line), encode UTF-8; else if it's an existing file path, read it.
    if (!grepl("\n", res, fixed = TRUE) && !startsWith(trimws(res), "<") && file.exists(res)) {
      sz <- file.info(res)$size
      return(readBin(res, what = "raw", n = sz))
    }
    return(charToRaw(enc2utf8(res)))
  }
  stop(sprintf(
    "Custom plot recipe must return raw bytes, a character string (e.g. SVG XML), or a file path; got '%s'.",
    paste(class(res), collapse = "/")
  ), call. = FALSE)
}

.write_recipe_arrow_df <- function(df, path) {
  if (!is.data.frame(df) && !inherits(df, "ArrowTabular")) {
    stop(sprintf("Custom plot recipe `data` entries must be data.frame or Arrow Table; got '%s'.",
                 paste(class(df), collapse = "/")), call. = FALSE)
  }
  tbl <- if (inherits(df, "ArrowTabular")) df else arrow::as_arrow_table(df)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- file.path(dirname(path), sprintf(".%s.%d.tmp", basename(path), Sys.getpid()))
  arrow::write_feather(tbl, tmp, compression = "lz4")
  file.rename(tmp, path)
  sz <- file.info(path)$size
  readBin(path, what = "raw", n = sz)
}

.read_recipe_arrow_df <- function(path) {
  as.data.frame(arrow::read_feather(path, as_data_frame = TRUE))
}

.default_dpi_for_format <- function(fmt) {
  if (identical(tolower(trimws(as.character(fmt)[1L])), "png")) 192L else 96L
}

.persist_and_render_initial_recipe <- function(recipe_def,
                                               output_dir,
                                               args = NULL,
                                               data = NULL,
                                               format_override = NULL,
                                               width = 480L,
                                               height = 320L,
                                               dpi = NULL,
                                               resizable = NULL,
                                               lock_aspect_ratio = NULL,
                                               theme = NULL) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  plain_args <- if (is.null(args)) list() else .validate_plain_json_args(args, path = "args")
  if (!is.list(plain_args)) {
    stop("Custom plot recipe `args` must be a named list (JSON object).", call. = FALSE)
  }
  # Ensure empty list serializes as `{}` (not `[]`).
  args_json <- if (length(plain_args) == 0L) {
    "{}"
  } else {
    jsonlite::toJSON(plain_args, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  }
  args_raw <- charToRaw(enc2utf8(as.character(args_json)))

  hash_chunks <- list(charToRaw(enc2utf8(recipe_def$name)), as.raw(0L), args_raw)
  data_frames <- list()
  tmp_arrow_files <- list()
  if (!is.null(data) && length(data) > 0L) {
    if (!is.list(data) || is.null(names(data))) {
      stop("Custom plot recipe `data` must be a named list of data.frames.", call. = FALSE)
    }
    for (nm in sort(names(data))) {
      df_obj <- data[[nm]]
      data_frames[[nm]] <- if (inherits(df_obj, "ArrowTabular")) as.data.frame(df_obj) else df_obj
      tmp_p <- tempfile("jasp_rec_df_", fileext = ".arrow")
      raw_ipc <- .write_recipe_arrow_df(df_obj, tmp_p)
      tmp_arrow_files[[nm]] <- list(tmp = tmp_p, raw = raw_ipc)
      hash_chunks[[length(hash_chunks) + 1L]] <- as.raw(1L)
      hash_chunks[[length(hash_chunks) + 1L]] <- charToRaw(enc2utf8(nm))
      hash_chunks[[length(hash_chunks) + 1L]] <- as.raw(2L)
      hash_chunks[[length(hash_chunks) + 1L]] <- raw_ipc
    }
  }
  on.exit({
    for (entry in tmp_arrow_files) {
      if (file.exists(entry$tmp)) try(unlink(entry$tmp), silent = TRUE)
    }
  }, add = TRUE)

  recipe_key <- substr(jasp_blake3_chunks(hash_chunks), 1L, 16L)
  fmt <- tolower(trimws(as.character(format_override %||% recipe_def$format)[1L]))
  args_rel <- sprintf("recipes/%s.json", recipe_key)
  args_abs <- file.path(output_dir, args_rel)
  if (!file.exists(args_abs)) {
    .atomic_write_raw(args_abs, args_raw)
  }

  data_refs <- NULL
  if (length(tmp_arrow_files) > 0L) {
    data_refs <- list()
    for (nm in sort(names(tmp_arrow_files))) {
      safe_nm <- .safe_plot_token(nm, fallback = "table")
      rel <- sprintf("recipes/%s_%s.arrow", recipe_key, safe_nm)
      dst <- file.path(output_dir, rel)
      if (!file.exists(dst)) {
        .atomic_write_raw(dst, tmp_arrow_files[[nm]]$raw)
      }
      data_refs[[nm]] <- rel
    }
  }

  eff_dpi <- if (is.null(dpi)) .default_dpi_for_format(fmt) else max(72L, as.integer(dpi))
  ctx <- jasp_plot_render_context(
    width  = width,
    height = height,
    dpi    = eff_dpi,
    format = fmt,
    theme  = theme %||% list(mode = "light"),
    params = .default_recipe_params(recipe_def)
  )
  rendered_raw <- .coerce_recipe_raw_bytes(recipe_def$fn(plain_args, data_frames, ctx))
  asset_hash <- substr(jasp_blake3(rendered_raw), 1L, 12L)
  safe_rname <- .safe_plot_token(recipe_def$name, fallback = "plot", max_len = 32L)
  asset_rel <- sprintf("plots/%s_%s_%s.%s", safe_rname, recipe_key, asset_hash, fmt)
  asset_abs <- file.path(output_dir, asset_rel)
  if (!file.exists(asset_abs)) {
    .atomic_write_raw(asset_abs, rendered_raw)
  }

  eff_resizable <- if (is.null(resizable)) isTRUE(recipe_def$resizable) else isTRUE(resizable)
  eff_lock <- if (is.null(lock_aspect_ratio)) isTRUE(recipe_def$lock_aspect_ratio) else isTRUE(lock_aspect_ratio)

  spec <- list(
    name            = recipe_def$name,
    key             = recipe_key,
    argsRef         = args_rel,
    resizable       = eff_resizable,
    lockAspectRatio = eff_lock
  )
  if (!is.null(data_refs)) spec$dataRefs <- data_refs
  if (length(recipe_def$params) > 0L) spec$params <- I(unname(recipe_def$params))

  list(format = fmt, asset = asset_rel, dpi = eff_dpi, recipe = spec)
}

#' Re-render a saved custom plot recipe into `renders/<hash>.<fmt>` with BLAKE3 CAS caching.
#' @export
jasp_render_saved_plot_recipe <- function(recipe_def,
                                          output_dir,
                                          recipe_key,
                                          args_ref,
                                          data_refs = NULL,
                                          format = NULL,
                                          width = 480L,
                                          height = 320L,
                                          dpi = 96L,
                                          theme = NULL,
                                          params = NULL) {
  fmt <- tolower(trimws(as.character(format %||% recipe_def$format)[1L]))
  merged_params <- .merge_recipe_params(recipe_def, params)
  th <- if (is.list(theme)) theme else list(mode = "light")

  key_obj <- list(
    recipe = recipe_def$name,
    key    = as.character(recipe_key)[1L],
    format = fmt,
    width  = as.integer(width),
    height = as.integer(height),
    dpi    = as.integer(dpi),
    theme  = th,
    params = merged_params
  )
  key_json <- as.character(jsonlite::toJSON(key_obj, auto_unbox = TRUE, null = "null", digits = NA))
  render_hash <- substr(jasp_blake3(charToRaw(enc2utf8(key_json))), 1L, 16L)
  safe_rname <- .safe_plot_token(recipe_def$name, fallback = "plot", max_len = 32L)
  render_rel <- sprintf("renders/%s_%s.%s", safe_rname, render_hash, fmt)
  render_abs <- file.path(output_dir, render_rel)
  if (file.exists(render_abs) && isTRUE(file.info(render_abs)$size > 0)) {
    return(list(asset = render_rel, cache_hit = TRUE))
  }

  args_abs <- .resolve_safe_recipe_path(output_dir, args_ref)
  if (!file.exists(args_abs)) {
    stop(sprintf("Saved recipe args file not found: %s", args_ref), call. = FALSE)
  }
  args_obj <- jsonlite::fromJSON(args_abs, simplifyVector = FALSE)
  if (!is.list(args_obj)) args_obj <- list()

  data_frames <- list()
  if (is.list(data_refs) && length(data_refs) > 0L) {
    for (nm in names(data_refs)) {
      rel_arrow <- data_refs[[nm]]
      arrow_abs <- .resolve_safe_recipe_path(output_dir, rel_arrow)
      if (!file.exists(arrow_abs)) {
        stop(sprintf("Saved recipe Arrow sidecar not found: %s", rel_arrow), call. = FALSE)
      }
      data_frames[[nm]] <- .read_recipe_arrow_df(arrow_abs)
    }
  }

  ctx <- jasp_plot_render_context(
    width  = width,
    height = height,
    dpi    = dpi,
    format = fmt,
    theme  = th,
    params = merged_params
  )
  rendered_raw <- .coerce_recipe_raw_bytes(recipe_def$fn(args_obj, data_frames, ctx))
  .atomic_write_raw(render_abs, rendered_raw)
  list(asset = render_rel, cache_hit = FALSE)
}
