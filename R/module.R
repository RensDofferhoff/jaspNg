# JASP R NG module descriptor, package UI directory resolution (installed & pkgload::load_all),
# automatic namespace step/analysis metadata binding, and module discovery.

.module_registry <- new.env(parent = emptyenv())

#' Resolve the UI directory (containing `Description.qml`, `jasp-module.json`, `qml/`, `icons/`)
#' for an installed or `pkgload::load_all()`-loaded R NG module package.
#'
#' When running from a source checkout where `Description.qml` lives under `<repo>/inst/`,
#' creates a lightweight symlink/junction `<tempdir>/jasp-dev-ui/<pkg_name> -> <repo>/inst`
#' so Qt Desktop sees `basename(ui_dir) == pkg_name` while still hot-reloading live QML edits!
#' @export
jasp_pkg_ui_dir <- function(pkg_name) {
  # 1. Check loaded namespace path (handles pkgload::load_all() and installed packages)
  pkg_dir <- tryCatch({
    if (isNamespaceLoaded(pkg_name)) getNamespaceInfo(pkg_name, "path") else ""
  }, error = function(e) "")
  if (!is.character(pkg_dir) || length(pkg_dir) != 1L || !nzchar(pkg_dir)) {
    pkg_dir <- system.file(package = pkg_name)
  }
  if (!nzchar(pkg_dir) || !dir.exists(pkg_dir)) return(NULL)

  # Installed package layout: <lib>/<pkg_name>/Description.qml
  if (file.exists(file.path(pkg_dir, "Description.qml"))) {
    return(normalizePath(pkg_dir, winslash = "/", mustWork = FALSE))
  }

  # Source checkout layout (`pkgload::load_all()`): <repo>/inst/Description.qml
  inst_dir <- file.path(pkg_dir, "inst")
  if (file.exists(file.path(inst_dir, "Description.qml"))) {
    inst_abs <- normalizePath(inst_dir, winslash = "/", mustWork = FALSE)
    # Create leaf-folder-named symlink so JASP Desktop's QML module loader sees `<pkg_name>`
    link_root <- file.path(tempdir(), "jasp-dev-ui")
    dir.create(link_root, recursive = TRUE, showWarnings = FALSE)
    link_path <- file.path(link_root, pkg_name)
    if (.Platform$OS.type == "windows") {
      win_link <- paste0(normalizePath(link_root, winslash = "\\", mustWork = TRUE), "\\", pkg_name)
      win_target <- normalizePath(inst_abs, winslash = "\\", mustWork = TRUE)
      if (dir.exists(link_path) || file.exists(link_path) || nzchar(Sys.readlink(link_path))) {
        # `cmd /c rmdir` (without /S) removes an NTFS junction reparse point WITHOUT touching target contents.
        suppressWarnings(system2("cmd", c("/c", "rmdir", shQuote(win_link, type = "cmd")), stdout = FALSE, stderr = FALSE))
        if (dir.exists(link_path) || file.exists(link_path)) {
          unlink(link_path, recursive = TRUE, force = TRUE)
        }
      }
      rc <- suppressWarnings(system2(
        "cmd",
        c("/c", "mklink", "/J", shQuote(win_link, type = "cmd"), shQuote(win_target, type = "cmd")),
        stdout = FALSE,
        stderr = FALSE
      ))
      ok <- identical(rc, 0L)
      if (!ok) {
        ok <- tryCatch(suppressWarnings(file.symlink(inst_abs, link_path)), error = function(e) FALSE)
      }
    } else {
      if (file.exists(link_path) || nzchar(Sys.readlink(link_path))) {
        unlink(link_path, recursive = TRUE, force = TRUE)
      }
      ok <- tryCatch(file.symlink(inst_abs, link_path), error = function(e) FALSE)
    }
    if (isTRUE(ok) && file.exists(file.path(link_path, "Description.qml"))) {
      return(link_path)
    }
    return(inst_abs)
  }
  NULL
}

#' Walk an environment/namespace and stamp `module`, `name`, `limit_id`, and `title`
#' onto every `jasp_step_fn` binding so authors never repeat step function names.
#' @export
jasp_bind_package_metadata <- function(env, pkg_name) {
  if (is.null(env) || !is.environment(env)) return(invisible(NULL))
  for (sym in ls(env, all.names = TRUE)) {
    obj <- tryCatch(get(sym, envir = env, inherits = FALSE), error = function(e) NULL)
    if (inherits(obj, "jasp_step_fn")) {
      meta <- environment(obj)$.__jasp_meta__
      if (is.environment(meta)) {
        meta$module <- pkg_name
        meta$name   <- sym
        if (is.null(meta$limit_id)) meta$limit_id <- sym
        if (is.null(meta$title))    meta$title    <- tools::toTitleCase(gsub("_", " ", sym, fixed = TRUE))
      }
    } else if (inherits(obj, "jasp_plot_recipe")) {
      .plot_recipe_registry[[obj$name]] <- obj
    }
  }
  invisible(NULL)
}

.normalize_r_plot_recipes <- function(raw) {
  out <- list()
  if (is.null(raw) || length(raw) == 0L) return(out)
  nms <- names(raw)
  for (i in seq_along(raw)) {
    obj <- raw[[i]]
    nm <- if (!is.null(nms) && nzchar(nms[i])) nms[i] else NULL
    if (inherits(obj, "jasp_plot_recipe")) {
      key <- nm %||% obj$name
      out[[key]] <- obj
      .plot_recipe_registry[[key]] <- obj
    } else if (is.function(obj) && !is.null(nm)) {
      rec <- jasp_plot_recipe(nm, fn = obj)
      out[[nm]] <- rec
    } else {
      stop("jasp_module() `plot_recipes` entries must be jasp_plot_recipe() objects.", call. = FALSE)
    }
  }
  out
}

#' Declare a JASP R NG module descriptor.
#' `ui_dir` defaults to `"auto"` (lazily resolved via `jasp_pkg_ui_dir(name)` at runtime so
#' installed packages and `.JASPModule` bundles never bake build-time paths into `.rdb`!).
#' @export
jasp_module <- function(name, version, analyses = list(), plot_recipes = list(), ui_dir = "auto", namespace = NULL) {
  if (!is.character(name) || length(name) != 1L || !nzchar(trimws(name))) {
    stop("jasp_module() requires a non-empty string `name`.", call. = FALSE)
  }
  if (!is.list(analyses) || length(analyses) == 0L || is.null(names(analyses))) {
    stop("jasp_module() requires a non-empty named list of `analyses`.", call. = FALSE)
  }
  ns <- namespace
  if (is.null(ns)) {
    # Infer namespace from first analysis closure environment
    first_env <- environment(analyses[[1L]])
    if (is.environment(first_env)) ns <- first_env
  }
  if (is.environment(ns)) {
    jasp_bind_package_metadata(ns, name)
  }

  mod <- structure(
    list(
      name          = name,
      version       = as.character(version)[1L],
      analyses      = analyses,
      plot_recipes  = .normalize_r_plot_recipes(plot_recipes),
      .ui_dir_spec  = ui_dir %||% "auto"
    ),
    class = "jasp_module"
  )
  .module_registry[[name]] <- mod
  mod
}

#' @export
`$.jasp_module` <- function(x, name) {
  if (identical(name, "ui_dir")) {
    spec <- .subset2(x, ".ui_dir_spec")
    if (is.function(spec)) return(spec())
    if (is.character(spec) && length(spec) == 1L && nzchar(spec) && !identical(spec, "auto")) {
      return(spec)
    }
    return(jasp_pkg_ui_dir(.subset2(x, "name")))
  }
  .subset2(x, name)
}

#' Look up an analysis function inside a `jasp_module`.
#' @export
jasp_module_get_analysis <- function(mod, analysis_name) {
  fn <- mod$analyses[[analysis_name]]
  if (is.null(fn)) {
    stop(sprintf("Analysis '%s' not found in module '%s' (available: %s)",
                 analysis_name, mod$name, paste(names(mod$analyses), collapse = ", ")),
         call. = FALSE)
  }
  fn
}

#' Look up a custom plot recipe inside a `jasp_module` (falling back to package registry).
#' @export
jasp_module_get_plot_recipe <- function(mod, recipe_name) {
  if (!is.null(mod$plot_recipes) && !is.null(mod$plot_recipes[[recipe_name]])) {
    return(mod$plot_recipes[[recipe_name]])
  }
  rec <- jasp_get_registered_plot_recipe(recipe_name)
  if (!is.null(rec)) return(rec)
  stop(sprintf("Plot recipe '%s' not found in module '%s'.", recipe_name, mod$name), call. = FALSE)
}

.load_r_ng_module_pkg <- function(pkg_name) {
  if (!requireNamespace(pkg_name, quietly = TRUE)) return(NULL)
  ns <- asNamespace(pkg_name)
  jasp_bind_package_metadata(ns, pkg_name)
  if (exists("MODULE", envir = ns, inherits = FALSE)) {
    m <- get("MODULE", envir = ns, inherits = FALSE)
    if (inherits(m, "jasp_module")) {
      # Refresh ui_dir in case loaded via pkgload::load_all()
      if (is.null(m$ui_dir) || !dir.exists(m$ui_dir)) {
        m$ui_dir <- jasp_pkg_ui_dir(pkg_name)
      }
      return(m)
    }
  }
  if (exists(pkg_name, envir = .module_registry, inherits = FALSE)) {
    return(.module_registry[[pkg_name]])
  }
  NULL
}

.is_r_ng_package_dir <- function(pkg_dir) {
  for (cand in c(file.path(pkg_dir, "jasp-module.json"),
                 file.path(pkg_dir, "inst", "jasp-module.json"))) {
    if (file.exists(cand)) {
      val <- tryCatch(jsonlite::fromJSON(cand, simplifyVector = FALSE), error = function(e) NULL)
      if (is.list(val) && identical(val$runtime, "r-ng")) return(TRUE)
    }
  }
  FALSE
}

#' Discover R NG modules across loaded namespaces (`pkgload::load_all()`) and `.libPaths()`.
#' @export
jasp_discover_modules <- function(lib_paths = .libPaths(), include_loaded = TRUE, modules = NULL) {
  found <- list()

  if (isTRUE(include_loaded)) {
    for (pkg in loadedNamespaces()) {
      pkg_dir <- tryCatch(getNamespaceInfo(pkg, "path"), error = function(e) "")
      if (is.character(pkg_dir) && length(pkg_dir) == 1L && nzchar(pkg_dir) &&
          .is_r_ng_package_dir(pkg_dir)) {
        m <- .load_r_ng_module_pkg(pkg)
        if (!is.null(m)) found[[m$name]] <- m
      }
    }
  }

  for (lib in unique(lib_paths)) {
    if (!is.character(lib) || !nzchar(lib) || !dir.exists(lib)) next
    pkgs <- list.dirs(lib, full.names = FALSE, recursive = FALSE)
    for (pkg in pkgs) {
      if (pkg %in% names(found)) next
      pkg_dir <- file.path(lib, pkg)
      if (.is_r_ng_package_dir(pkg_dir)) {
        m <- .load_r_ng_module_pkg(pkg)
        if (!is.null(m)) found[[m$name]] <- m
      }
    }
  }

  if (!is.null(modules) && length(modules) > 0L) {
    keep <- intersect(as.character(modules), names(found))
    found <- found[keep]
  }
  found
}
