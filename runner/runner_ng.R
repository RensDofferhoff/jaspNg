#!/usr/bin/env Rscript
# Thin CLI shim for the NEO JASP R Next-Generation analysis worker (RNgRunner).
#
# Resolves `jaspNg` (and module library paths) cleanly in three modes:
#   - Packaged builds: sibling `RNgRunner/library/` prepended to `.libPaths()`.
#   - Provisioned workers: `JASP_RUNNER_LIBDIR` prepended to `.libPaths()` so the requested module loads.
#   - Standalone / dev runs: `Rscript RNgRunner/runner_ng.R [control_url]`.

.jasp_ng_script_dir <- function() {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) >= 1L) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1L]), mustWork = FALSE)))
  }
  ""
}

local({
  sd <- .jasp_ng_script_dir()
  candidates <- c(
    Sys.getenv("JASP_RUNNER_LIBDIR", ""),
    Sys.getenv("JASP_NG_RUNNER_LIB", ""),
    if (nzchar(sd)) file.path(sd, "library") else ""
  )
  extra <- character(0)
  for (cand in candidates) {
    if (nzchar(cand) && dir.exists(cand)) {
      extra <- c(extra, normalizePath(cand, winslash = "/", mustWork = FALSE))
    }
  }
  if (length(extra) > 0L) {
    .libPaths(unique(c(extra, .libPaths())))
  }
})

if (!requireNamespace("jaspNg", quietly = TRUE)) {
  stop("Package 'jaspNg' not found in .libPaths(); stage RNgRunner/library or install r/packages/jaspNg.",
       call. = FALSE)
}

if (!interactive() && sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  url <- if (length(args) >= 1L && !is.na(args[1L]) && nzchar(args[1L])) args[1L] else NULL
  mod_lib <- trimws(Sys.getenv("JASP_RUNNER_LIBDIR", ""))
  scan_libs <- if (nzchar(mod_lib) && dir.exists(mod_lib)) mod_lib else .libPaths()
  jaspNg::run_worker(control_url = url, lib_paths = scan_libs)
}
