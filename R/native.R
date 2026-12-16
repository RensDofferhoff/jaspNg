# Core native C bindings, BLAKE3 helpers, SEXP pointer utilities, and determinism helpers.

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Compute a 64-character lowercase BLAKE3 hex digest from a raw/character/atomic vector.
#' @export
jasp_blake3 <- function(x) {
  .Call(C_jasp_blake3_raw, x)
}

#' Compute a 64-character lowercase BLAKE3 hex digest across a list of raw/character/atomic chunks.
#' @export
jasp_blake3_chunks <- function(chunks) {
  .Call(C_jasp_blake3_chunks, chunks)
}

#' Return the non-moving SEXP pointer address of `x` (O(1), zero copy, zero mutation).
#' @export
jasp_sexp_addr <- function(x) {
  .Call(C_jasp_sexp_addr, x)
}

#' Cycle-safe recursive check for unserializable external pointers, weak refs, or connections.
#' @export
jasp_has_externalptr <- function(x) {
  .Call(C_jasp_has_externalptr, x)
}

#' Evaluate `expr` with a deterministic RNG seed while restoring `.Random.seed` on exit.
#' @export
jasp_with_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(as.integer(seed))
  force(expr)
}

#' Recursively strip `srcref`/`srcfile`/`wholeSrcref` from R expressions/functions so comments
#' and whitespace edits do not invalidate code fingerprints or bloat serialized models.
#' @export
jasp_strip_srcref <- function(x) {
  if (missing(x)) return(quote(expr = ))
  if (is.call(x) || is.expression(x) || is.pairlist(x)) {
    attr(x, "srcref") <- NULL
    attr(x, "srcfile") <- NULL
    attr(x, "wholeSrcref") <- NULL
    for (i in seq_along(x)) {
      # Skip empty symbols (`quote(expr = )`) in formals with no default or indexing calls like `df[, 1]`!
      if (identical(x[[i]], quote(expr = ))) next
      if (!is.null(x[[i]])) {
        x[[i]] <- jasp_strip_srcref(x[[i]])
      }
    }
  } else if (is.function(x)) {
    attr(x, "srcref") <- NULL
    attr(x, "srcfile") <- NULL
    attr(x, "wholeSrcref") <- NULL
    b <- body(x)
    if (!is.null(b)) body(x) <- jasp_strip_srcref(b)
    f <- formals(x)
    if (!is.null(f)) formals(x) <- jasp_strip_srcref(f)
  }
  x
}

#' Strip enclosing local evaluation frame from `lm`/`glm`/formula-bearing models before caching.
#' @export
jasp_strip_model_env <- function(fit) {
  if (is.list(fit)) {
    if (!is.null(fit$terms) && inherits(fit$terms, "terms")) {
      attr(fit$terms, ".Environment") <- baseenv()
    }
    if (!is.null(fit$formula) && inherits(fit$formula, "formula")) {
      environment(fit$formula) <- baseenv()
    }
    if (!is.null(fit$model)) {
      mt <- attr(fit$model, "terms")
      if (!is.null(mt)) {
        attr(mt, ".Environment") <- baseenv()
        attr(fit$model, "terms") <- mt
      }
    }
  }
  fit
}
