# Interactive RStudio / Positron / terminal developer session attacher (`jaspNg::attach_dev_session()`).

#' Attach this interactive R / RStudio / Positron session to a running JASP orchestrator
#' as a high-priority developer worker for R NG modules.
#'
#' Analyses execute on the main R console thread so `browser()`, RStudio/Positron gutter
#' breakpoints, `debugonce()`, and `options(error = recover)` work natively.
#'
#' @param url Optional orchestrator worker control URL (`ipc://...` or `tcp://...`).
#'   When `NULL`, auto-discovers `<orch_root>/worker-url`.
#' @param modules Optional module name(s) or `jasp_module` object(s). Defaults to all R NG
#'   modules discovered in `loadedNamespaces()` (`pkgload::load_all()`) and `lib_paths`.
#' @param path Optional local checkout path(s) to load via `pkgload::load_all()` before attaching.
#' @param lib_paths R library paths to scan (defaults to `.libPaths()`).
#' @param no_ui If `TRUE`, omit `base_uri` (keep host UI; ideal for Docker/WSL/remote attach).
#' @param use_cache If `TRUE` (default), use a fresh per-attach CAS directory (deleted on detach).
#' @param auto_reload If `TRUE` and `path` is given, automatically re-run `pkgload::load_all()`
#'   whenever `.R` files change between work units.
#' @param idle_timeout_s Idle detach timeout in seconds (default: `Inf` for interactive sessions).
#' @param priority Dev routing priority (default: `10L`, overriding bundled/installed workers).
#' @export
attach_dev_session <- function(url = NULL,
                               modules = NULL,
                               path = NULL,
                               lib_paths = .libPaths(),
                               no_ui = FALSE,
                               use_cache = TRUE,
                               auto_reload = FALSE,
                               idle_timeout_s = Inf,
                               priority = 10L) {
  reload_paths <- character(0)
  if (!is.null(path)) {
    if (!requireNamespace("pkgload", quietly = TRUE)) {
      stop("Package 'pkgload' is required when passing `path` to attach_dev_session().", call. = FALSE)
    }
    for (p in as.character(path)) {
      p_abs <- normalizePath(p, winslash = "/", mustWork = TRUE)
      pkgload::load_all(p_abs, quiet = TRUE)
      if (isTRUE(auto_reload)) reload_paths <- c(reload_paths, p_abs)
    }
  }

  resolved_mods <- NULL
  mod_filter <- NULL
  if (!is.null(modules)) {
    if (inherits(modules, "jasp_module")) {
      resolved_mods <- stats::setNames(list(modules), modules$name)
    } else if (is.list(modules) && all(vapply(modules, inherits, logical(1L), what = "jasp_module"))) {
      resolved_mods <- stats::setNames(modules, vapply(modules, function(m) m$name, character(1L)))
    } else if (is.character(modules)) {
      mod_filter <- modules
    } else {
      stop("`modules` must be a character vector of module names or jasp_module object(s).", call. = FALSE)
    }
  }

  run_worker(
    control_url       = url,
    dev               = TRUE,
    module_filter     = mod_filter,
    modules           = resolved_mods,
    lib_paths         = lib_paths,
    idle_timeout_s    = idle_timeout_s,
    priority          = priority,
    no_ui             = no_ui,
    use_cache         = use_cache,
    fresh_cas         = use_cache,
    auto_reload_paths = if (length(reload_paths) > 0L) reload_paths else NULL
  )
}
