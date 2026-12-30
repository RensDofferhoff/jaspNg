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

#' Recursively strip enclosing local evaluation frames from `lm`/`glm`/formula-bearing models
#' before caching, while preserving S3 classes, attributes, and function/family closures.
#' @export
jasp_strip_model_env <- function(fit, max_depth = 8L) {
  if (missing(fit)) return(quote(expr = ))
  if (identical(fit, quote(expr = ))) return(quote(expr = ))
  max_depth <- suppressWarnings(as.integer(max_depth)[1L])
  if (is.na(max_depth) || max_depth < 0L) max_depth <- 0L

  active <- new.env(hash = TRUE, parent = emptyenv())
  skip_attrs <- c(
    "names", "class", "row.names", "dim", "dimnames",
    "levels", ".Environment", "srcref", "srcfile", "wholeSrcref", "tzone", "units"
  )

  walk <- function(x, depth) {
    if (missing(x) || identical(x, quote(expr = ))) return(quote(expr = ))
    if (is.null(x) || is.environment(x) || is.function(x) || is.symbol(x) || isS4(x)) {
      return(x)
    }

    if (inherits(x, "formula") || inherits(x, "terms")) {
      env_attr <- attr(x, ".Environment", exact = TRUE)
      if (!identical(env_attr, baseenv())) {
        attr(x, ".Environment") <- baseenv()
      }
    }

    if (depth >= max_depth) {
      return(x)
    }

    has_children <- is.list(x) || is.call(x) || is.expression(x)
    attrs <- attributes(x)
    has_walkable_attrs <- !is.null(attrs) && any(!(names(attrs) %in% skip_attrs))
    if (!has_children && !has_walkable_attrs) {
      return(x)
    }

    addr <- jasp_sexp_addr(x)
    if (exists(addr, envir = active, inherits = FALSE)) {
      return(x)
    }
    assign(addr, TRUE, envir = active)
    on.exit({
      if (exists(addr, envir = active, inherits = FALSE)) {
        rm(list = addr, envir = active)
      }
    }, add = TRUE)

    next_depth <- depth + 1L

    if (is.list(x)) {
      n <- length(x)
      if (n > 0L) {
        saved_attrs <- attributes(x)
        raw_x <- NULL
        for (i in seq_len(n)) {
          if (identical(.subset2(x, i), quote(expr = ))) next
          el <- .subset2(x, i)
          if (is.null(el) || is.environment(el) || is.function(el) || is.symbol(el) || isS4(el)) next
          if (is.atomic(el) && is.null(attributes(el))) next
          new_el <- walk(el, next_depth)
          if (!identical(jasp_sexp_addr(new_el), jasp_sexp_addr(el))) {
            if (is.null(raw_x)) raw_x <- unclass(x)
            raw_x[[i]] <- new_el
          }
        }
        if (!is.null(raw_x)) {
          attributes(raw_x) <- saved_attrs
          x <- raw_x
        }
      }
    } else if (is.call(x) || is.expression(x)) {
      n <- length(x)
      if (n > 0L) {
        for (i in seq_len(n)) {
          if (identical(x[[i]], quote(expr = ))) next
          el <- x[[i]]
          if (is.null(el) || is.environment(el) || is.function(el) || is.symbol(el) || isS4(el)) next
          if (is.atomic(el) && is.null(attributes(el))) next
          new_el <- walk(el, next_depth)
          if (!identical(jasp_sexp_addr(new_el), jasp_sexp_addr(el))) {
            x[[i]] <- new_el
          }
        }
      }
    }

    if (has_walkable_attrs) {
      anames <- names(attrs)
      for (anm in anames) {
        if (!nzchar(anm) || (anm %in% skip_attrs)) next
        if (identical(attr(x, anm, exact = TRUE), quote(expr = ))) next
        aval <- attr(x, anm, exact = TRUE)
        if (is.null(aval) || is.environment(aval) || is.function(aval) || is.symbol(aval) || isS4(aval)) next
        if (is.atomic(aval) && is.null(attributes(aval))) next
        new_aval <- walk(aval, next_depth)
        if (!identical(jasp_sexp_addr(new_aval), jasp_sexp_addr(aval))) {
          attr(x, anm) <- new_aval
        }
      }
    }

    x
  }

  walk(fit, 0L)
}
