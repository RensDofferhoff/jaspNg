# Pure non-statistical R-to-CRAN infrastructure helpers:
# backtick quoting, deterministic D11-safe column aliasing, boundary-safe alias decoding,
# closure-free formula construction, clean vector coercion, and optional RNG seeding.

#' Safely wrap column or variable names in backticks for R formula syntax.
#'
#' Strips any embedded backticks before wrapping. Vectorized over character inputs:
#' `NA` stays `NA_character_`, empty strings `""` stay `""`, and empty/`NULL` inputs
#' return `character(0)`.
#' @export
jasp_backtick <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0))
  s <- as.character(x)
  out <- s
  ok <- !is.na(s) & nzchar(s)
  if (any(ok)) {
    cleaned <- gsub("`", "", s[ok], fixed = TRUE)
    has_content <- nzchar(cleaned)
    res <- rep("", length(cleaned))
    res[has_content] <- paste0("`", cleaned[has_content], "`")
    out[ok] <- res
  }
  out
}

#' Build a deterministic bidirectional column alias map for CRAN formula engines.
#'
#' Aliases unique non-empty column tokens (including D11 `jasp_enc_hex_*_end` tokens
#' and non-syntactic names) to safe ASCII R identifiers `paste0(prefix, seq_along(u))`
#' so external formula engines (`lme4`, `lavaan`, `survival`, `car`, `emmeans`, `BAS`,
#' `BayesFactor`) never see encoded tokens or special punctuation.
#'
#' @param cols Character vector (or list) of column names/tokens.
#' @param prefix Valid ASCII R identifier prefix (starting with an ASCII letter, or
#'   `"."` followed by an ASCII letter or underscore). Defaults to `"v"`.
#' @return A list with named character vectors `to_safe` and `to_orig`, plus
#'   deduplicated `cols`.
#' @export
jasp_alias_map <- function(cols, prefix = "v") {
  if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) || !nzchar(prefix)) {
    stop("`prefix` must be a non-empty character scalar.", call. = FALSE)
  }
  if (!grepl("^([A-Za-z][A-Za-z0-9._]*|\\.[A-Za-z_][A-Za-z0-9._]*)$", prefix, perl = TRUE)) {
    stop(sprintf(
      "`prefix` ('%s') must be a valid ASCII R identifier prefix (starting with a letter, or '.' followed by a letter/underscore).",
      prefix
    ), call. = FALSE)
  }

  if (is.null(cols) || length(cols) == 0L) {
    u <- character(0)
  } else {
    if (is.list(cols)) cols <- unlist(cols, use.names = FALSE)
    raw <- as.character(cols)
    u <- unique(raw[!is.na(raw) & nzchar(raw)])
  }

  if (length(u) == 0L) {
    return(list(
      to_safe = stats::setNames(character(0), character(0)),
      to_orig = stats::setNames(character(0), character(0)),
      cols    = character(0)
    ))
  }

  safe <- paste0(prefix, seq_along(u))
  list(
    to_safe = stats::setNames(safe, u),
    to_orig = stats::setNames(u, safe),
    cols    = u
  )
}

#' Rename matching columns of a `data.frame` to safe aliases using `alias_map$to_safe`.
#'
#' Unmapped columns (e.g., `"__row_id"`) and all data.frame attributes/classes are left
#' untouched.
#' @export
jasp_rename_to_safe <- function(df, alias_map) {
  if (!is.data.frame(df)) {
    stop("`df` must be a data.frame.", call. = FALSE)
  }
  if (is.null(alias_map) || ncol(df) == 0L) return(df)
  to_safe <- if (is.list(alias_map)) alias_map[["to_safe"]] else alias_map
  if (!is.character(to_safe) || length(to_safe) == 0L || is.null(names(to_safe))) {
    return(df)
  }
  nms <- names(df)
  idx <- match(nms, names(to_safe))
  hit <- !is.na(idx)
  if (any(hit)) {
    new_nms <- nms
    new_nms[hit] <- unname(as.character(to_safe[idx[hit]]))
    names(df) <- new_nms
  }
  df
}

#' Replace aliased column identifiers back to original tokens or display names.
#'
#' Uses single-pass longest-match boundary-safe regex splicing so shorter aliases
#' (e.g., `v1`) never corrupt longer aliases (`v10`, `v11`) or words (`v100`, `av1`),
#' replacements are never re-scanned, and special characters in display names
#' (`\1`, `$`, `\\`, `%`) are copied literally without `gsub` backreference interpretation.
#'
#' @param text Character vector, `NA`, or `NULL`.
#' @param alias_map Result of `jasp_alias_map()` (or a named `to_orig` character vector).
#' @param data Optional `jasp_dataset`, `jasp_dataset_view`, lookup function, or named
#'   vector/list used to resolve original tokens to display names. When `NULL`, aliases
#'   are decoded back to original tokens in `alias_map$to_orig`.
#' @export
jasp_decode_aliases <- function(text, alias_map, data = NULL) {
  if (is.null(text)) return(NULL)
  if (is.logical(text) && all(is.na(text))) return(as.character(text))
  if (!is.character(text)) text <- as.character(text)
  if (length(text) == 0L || is.null(alias_map)) return(text)

  to_orig <- if (is.list(alias_map)) alias_map[["to_orig"]] else alias_map
  if (!is.character(to_orig) || length(to_orig) == 0L || is.null(names(to_orig))) {
    return(text)
  }

  raw_keys <- names(to_orig)
  valid <- !is.na(raw_keys) & nzchar(raw_keys)
  if (!any(valid)) return(text)
  keys <- raw_keys[valid]
  origs <- unname(as.character(to_orig[valid]))

  # Deduplicate keys keeping first occurrence, then sort longest-first for alternation.
  dup <- duplicated(keys)
  if (any(dup)) {
    keys <- keys[!dup]
    origs <- origs[!dup]
  }
  ord <- order(nchar(keys), decreasing = TRUE)
  keys <- keys[ord]
  origs <- origs[ord]

  resolve_target <- function(orig) {
    if (is.na(orig) || !nzchar(orig)) return("")
    if (is.null(data)) return(orig)
    d <- if ((is.environment(data) || is.list(data)) && is.function(data[["display_name"]])) {
      tryCatch(data$display_name(orig), error = function(e) orig)
    } else if (is.function(data)) {
      tryCatch(data(orig), error = function(e) orig)
    } else if (is.character(data) || is.list(data)) {
      jasp_safe_lookup(data, orig, default = orig)
    } else {
      orig
    }
    if (is.null(d) || length(d) == 0L || is.na(d[1L])) orig else as.character(d)[1L]
  }

  targets <- vapply(origs, resolve_target, character(1L), USE.NAMES = FALSE)
  repl_env <- list2env(
    stats::setNames(as.list(targets), keys),
    hash = TRUE,
    parent = emptyenv()
  )

  parts <- vapply(keys, function(k) {
    esc <- .escape_regex(k)
    if (startsWith(k, ".")) {
      paste0("(?<![A-Za-z0-9_.])", esc, "(?![A-Za-z0-9_])")
    } else {
      paste0("(?<![A-Za-z0-9_])", esc, "(?![A-Za-z0-9_])")
    }
  }, character(1L), USE.NAMES = FALSE)
  pat <- paste0("(?:", paste(parts, collapse = "|"), ")")

  decode_one <- function(s) {
    if (is.na(s) || !nzchar(s)) return(s)
    exact <- get0(s, envir = repl_env, inherits = FALSE, ifnotfound = NULL)
    if (!is.null(exact)) return(exact)

    m <- gregexpr(pat, s, perl = TRUE)[[1L]]
    if (length(m) == 1L && m[1L] == -1L) return(s)
    lens <- attr(m, "match.length")
    matches <- regmatches(s, list(m))[[1L]]

    out <- character(2L * length(m) + 1L)
    pos <- 1L
    k <- 1L
    for (i in seq_along(m)) {
      start_i <- m[i]
      if (start_i > pos) {
        out[k] <- substr(s, pos, start_i - 1L)
        k <- k + 1L
      }
      tok <- matches[i]
      out[k] <- get0(tok, envir = repl_env, inherits = FALSE, ifnotfound = tok)
      k <- k + 1L
      pos <- start_i + lens[i]
    }
    if (pos <= nchar(s)) {
      out[k] <- substr(s, pos, nchar(s))
    }
    paste0(out, collapse = "")
  }

  out <- text
  non_na <- !is.na(text) & nzchar(text)
  if (any(non_na)) {
    out[non_na] <- vapply(text[non_na], decode_one, character(1L), USE.NAMES = FALSE)
  }
  out
}

#' Decode CRAN model term and coefficient names back to clean human-readable labels.
#'
#' Extends `jasp_decode_aliases()` to handle interaction terms (`v1:v2`), formula
#' wrappers (`strata(v1)`, `I(v1^2)`, `poly(v1, 2)`), backtick-quoted aliases, and
#' CRAN factor-level coefficient names (`v1LevelA` -> `"<display name> (LevelA)"`)
#' without corrupting longer aliases (`v10Level`) or leaking D11 `jasp_enc_hex_*_end`
#' tokens.
#'
#' @param term Character vector (or scalar), `NA`, or `NULL`.
#' @param alias_map Optional result of `jasp_alias_map()` (or a named `to_orig` vector).
#' @param data Optional `jasp_dataset`, `jasp_dataset_view`, lookup function, or named
#'   vector/list used to resolve column tokens to display names.
#' @param sep Separator used to rejoin interaction components (default `":"`).
#' @export
jasp_decode_model_term <- function(term, alias_map = NULL, data = NULL, sep = ":") {
  if (is.null(term)) return(NULL)
  if (is.logical(term) && all(is.na(term))) return(as.character(term))
  if (!is.character(term)) term <- as.character(term)
  if (length(term) == 0L) return(term)

  sep_str <- if (is.null(sep) || length(sep) == 0L || is.na(sep[1L])) ":" else as.character(sep)[1L]

  d11_pat <- "jasp_enc_hex_(?:[0-9a-f]{2})+_end(?:_(?:scale|nominal|ordinal|unstructured))?"

  resolve_display <- function(orig) {
    if (is.na(orig) || !nzchar(orig)) return("")
    d <- if (!is.null(data)) {
      if ((is.environment(data) || is.list(data)) && is.function(data[["display_name"]])) {
        tryCatch(data$display_name(orig), error = function(e) orig)
      } else if (is.function(data)) {
        tryCatch(data(orig), error = function(e) orig)
      } else if (is.character(data) || is.list(data)) {
        jasp_safe_lookup(data, orig, default = orig)
      } else {
        orig
      }
    } else {
      jasp_decode(orig)
    }
    res <- if (is.null(d) || length(d) == 0L || is.na(d[1L])) orig else as.character(d)[1L]
    if (startsWith(res, .TOKEN_PREFIX)) {
      dec <- decode_jasp_token(res)
      if (!is.null(dec) && nzchar(dec)) res <- dec
    }
    res
  }

  decode_d11_in_text <- function(s) {
    if (is.na(s) || !nzchar(s) || !grepl(.TOKEN_PREFIX, s, fixed = TRUE)) return(s)
    bt_d11_pat <- paste0("(?:`", d11_pat, "`|", d11_pat, ")")
    m <- gregexpr(bt_d11_pat, s, perl = TRUE)[[1L]]
    if (length(m) == 1L && m[1L] == -1L) return(s)
    lens <- attr(m, "match.length")
    matches <- regmatches(s, list(m))[[1L]]
    out <- character(2L * length(m) + 1L)
    pos <- 1L
    k <- 1L
    for (i in seq_along(m)) {
      start_i <- m[i]
      if (start_i > pos) {
        out[k] <- substr(s, pos, start_i - 1L)
        k <- k + 1L
      }
      tok <- matches[i]
      if (nchar(tok) >= 2L && startsWith(tok, "`") && endsWith(tok, "`")) {
        tok <- substr(tok, 2L, nchar(tok) - 1L)
      }
      out[k] <- resolve_display(tok)
      k <- k + 1L
      pos <- start_i + lens[i]
    }
    if (pos <= nchar(s)) out[k] <- substr(s, pos, nchar(s))
    paste0(out, collapse = "")
  }

  get_known_levels <- function(orig) {
    if (is.null(data)) return(NULL)
    fp <- if (inherits(data, "jasp_dataset")) {
      data$fingerprints
    } else if (inherits(data, "jasp_dataset_view")) {
      data$.fingerprints
    } else {
      NULL
    }
    if (is.null(fp) || !is.function(fp$column_levels)) return(NULL)
    tryCatch(fp$column_levels(orig), error = function(e) NULL)
  }

  to_orig <- if (is.list(alias_map)) alias_map[["to_orig"]] else alias_map
  has_map <- is.character(to_orig) && length(to_orig) > 0L && !is.null(names(to_orig))

  keys <- character(0)
  origs <- character(0)
  targets <- character(0)
  repl_env <- new.env(hash = TRUE, parent = emptyenv())
  orig_env <- new.env(hash = TRUE, parent = emptyenv())
  boundary_pat <- NULL

  if (has_map) {
    raw_keys <- names(to_orig)
    valid <- !is.na(raw_keys) & nzchar(raw_keys)
    if (any(valid)) {
      keys <- raw_keys[valid]
      origs <- unname(as.character(to_orig[valid]))
      dup <- duplicated(keys)
      if (any(dup)) {
        keys <- keys[!dup]
        origs <- origs[!dup]
      }
      ord <- order(nchar(keys), decreasing = TRUE)
      keys <- keys[ord]
      origs <- origs[ord]
      targets <- vapply(origs, resolve_display, character(1L), USE.NAMES = FALSE)
      for (i in seq_along(keys)) {
        assign(keys[i], targets[i], envir = repl_env)
        assign(keys[i], origs[i], envir = orig_env)
      }
      parts <- vapply(keys, function(k) {
        esc <- .escape_regex(k)
        bt_or_plain <- paste0("(?:`", esc, "`|", esc, ")")
        if (startsWith(k, ".")) {
          paste0("(?<![A-Za-z0-9_.])", bt_or_plain, "(?![A-Za-z0-9_])")
        } else {
          paste0("(?<![A-Za-z0-9_])", bt_or_plain, "(?![A-Za-z0-9_])")
        }
      }, character(1L), USE.NAMES = FALSE)
      boundary_pat <- paste0("(?:", paste(parts, collapse = "|"), ")")
    }
  }

  decode_boundary <- function(s) {
    if (is.na(s) || !nzchar(s)) return(s)
    res <- s
    if (!is.null(boundary_pat)) {
      m <- gregexpr(boundary_pat, res, perl = TRUE)[[1L]]
      if (!(length(m) == 1L && m[1L] == -1L)) {
        lens <- attr(m, "match.length")
        matches <- regmatches(res, list(m))[[1L]]
        out <- character(2L * length(m) + 1L)
        pos <- 1L
        k <- 1L
        for (i in seq_along(m)) {
          start_i <- m[i]
          if (start_i > pos) {
            out[k] <- substr(res, pos, start_i - 1L)
            k <- k + 1L
          }
          tok <- matches[i]
          clean_tok <- if (nchar(tok) >= 2L && startsWith(tok, "`") && endsWith(tok, "`")) {
            substr(tok, 2L, nchar(tok) - 1L)
          } else {
            tok
          }
          out[k] <- get0(clean_tok, envir = repl_env, inherits = FALSE, ifnotfound = tok)
          k <- k + 1L
          pos <- start_i + lens[i]
        }
        if (pos <= nchar(res)) out[k] <- substr(res, pos, nchar(res))
        res <- paste0(out, collapse = "")
      }
    }
    decode_d11_in_text(res)
  }

  split_top_level_colon <- function(s) {
    if (!grepl(":", s, fixed = TRUE)) return(s)
    chars <- strsplit(s, "", fixed = TRUE)[[1L]]
    n <- length(chars)
    depth <- 0L
    in_bt <- FALSE
    parts <- character(0)
    start <- 1L
    for (i in seq_len(n)) {
      ch <- chars[i]
      if (ch == "`") {
        in_bt <- !in_bt
      } else if (!in_bt) {
        if (ch == "(" || ch == "[" || ch == "{") {
          depth <- depth + 1L
        } else if (ch == ")" || ch == "]" || ch == "}") {
          if (depth > 0L) depth <- depth - 1L
        } else if (ch == ":" && depth == 0L) {
          parts <- c(parts, substr(s, start, i - 1L))
          start <- i + 1L
        }
      }
    }
    c(parts, substr(s, start, n))
  }

  is_level_suffix_allowed <- function(key, rest, backticked = FALSE) {
    if (!nzchar(rest)) return(FALSE)
    if (isTRUE(backticked)) {
      # Backtick explicitly delimits the alias; reject only leading whitespace or formula operators.
      return(!grepl("^[\\s+~*/|=<>,:()^]", rest, perl = TRUE))
    }
    if (grepl("^[A-Za-z<>\\[]", rest, perl = TRUE) ||
        grepl("^[^\\x00-\\x7F]", rest, perl = TRUE) ||
        grepl("^\\([^)]*\\]$", rest, perl = TRUE)) {
      return(TRUE)
    }
    if (grepl("^[0-9]", rest, perl = TRUE)) {
      if (!grepl("[0-9]$", key, perl = TRUE)) {
        return(TRUE)
      }
      orig <- get0(key, envir = orig_env, inherits = FALSE, ifnotfound = NULL)
      if (!is.null(orig)) {
        lvls <- get_known_levels(orig)
        if (!is.null(lvls) && (rest %in% lvls)) return(TRUE)
      }
      return(FALSE)
    }
    FALSE
  }

  decode_component <- function(comp) {
    if (is.na(comp) || !nzchar(comp)) return(comp)

    # 1. Exact alias match (plain or backtick-wrapped)
    if (length(keys) > 0L) {
      exact <- get0(comp, envir = repl_env, inherits = FALSE, ifnotfound = NULL)
      if (!is.null(exact)) return(exact)

      if (startsWith(comp, "`")) {
        bt_m <- regexec("^`([^`]+)`(.*)$", comp, perl = TRUE)
        bt_reg <- regmatches(comp, bt_m)[[1L]]
        if (length(bt_reg) == 3L) {
          inner_key <- bt_reg[2L]
          rest <- bt_reg[3L]
          hit <- get0(inner_key, envir = repl_env, inherits = FALSE, ifnotfound = NULL)
          if (!is.null(hit)) {
            if (!nzchar(rest)) return(hit)
            if (is_level_suffix_allowed(inner_key, rest, backticked = TRUE)) {
              return(paste0(hit, " (", decode_d11_in_text(rest), ")"))
            }
          } else if (!nzchar(rest)) {
            # Whole component wrapped in backticks (e.g. `` `v1High Risk` ``)
            for (k in keys) {
              if (startsWith(inner_key, k)) {
                sub_rest <- substring(inner_key, nchar(k) + 1L)
                if (is_level_suffix_allowed(k, sub_rest, backticked = FALSE)) {
                  disp <- get0(k, envir = repl_env, inherits = FALSE, ifnotfound = k)
                  return(paste0(disp, " (", decode_d11_in_text(sub_rest), ")"))
                }
                break
              }
            }
          }
        }
      }

      # 2. CRAN factor-level coefficient prefix match (longest key first)
      for (k in keys) {
        if (startsWith(comp, k)) {
          rest <- substring(comp, nchar(k) + 1L)
          if (is_level_suffix_allowed(k, rest, backticked = FALSE)) {
            disp <- get0(k, envir = repl_env, inherits = FALSE, ifnotfound = k)
            return(paste0(disp, " (", decode_d11_in_text(rest), ")"))
          }
          break
        }
      }
    }

    # 3. Direct D11 token or D11 factor-level coefficient (when unaliased)
    if (grepl(.TOKEN_PREFIX, comp, fixed = TRUE)) {
      d11_m <- regexec(paste0("^`?(", d11_pat, ")`?(.*)$"), comp, perl = TRUE)
      d11_reg <- regmatches(comp, d11_m)[[1L]]
      if (length(d11_reg) == 3L) {
        tok <- d11_reg[2L]
        rest <- d11_reg[3L]
        disp <- resolve_display(tok)
        if (!nzchar(rest)) return(disp)
        if (grepl("^[A-Za-z0-9<>\\[]", rest, perl = TRUE) ||
            grepl("^[^\\x00-\\x7F]", rest, perl = TRUE) ||
            grepl("^\\([^)]*\\]$", rest, perl = TRUE)) {
          return(paste0(disp, " (", decode_d11_in_text(rest), ")"))
        }
      }
    }

    # 4. Formula wrappers, ordered contrasts (.L/.Q/.C/^4), equations, and general text
    decode_boundary(comp)
  }

  decode_one_term <- function(s) {
    if (is.na(s) || !nzchar(s)) return(s)
    parts <- split_top_level_colon(s)
    decoded_parts <- vapply(parts, decode_component, character(1L), USE.NAMES = FALSE)
    paste(decoded_parts, collapse = sep_str)
  }

  out <- term
  non_na <- !is.na(term) & nzchar(term)
  if (any(non_na)) {
    out[non_na] <- vapply(term[non_na], decode_one_term, character(1L), USE.NAMES = FALSE)
  }
  out
}

#' Build an R `formula` cleanly bound to `env` using safe aliases and backticks.
#'
#' Accepts `rhs_terms` as a character vector (e.g., `c("A", "B:C")`), a list of term
#' component vectors (e.g., `list(c("A", "B"), "C")`), or a list of `opt_terms()`
#' records (`list(list(components = c("A", "B"), is_nuisance = FALSE))`).
#'
#' @param lhs Optional response variable name (character scalar or vector for `cbind(...)`),
#'   or `NULL`/empty for a one-sided formula.
#' @param rhs_terms Right-hand-side terms (character vector, list, or `NULL`/empty).
#' @param alias_map Optional result of `jasp_alias_map()` (or named `to_safe` vector).
#' @param intercept Logical; whether to include an intercept (`~ 1` / `+ ...` vs `~ 0` / `0 + ...`).
#' @param env Environment to attach to the returned formula (defaults to `baseenv()`).
#' @export
jasp_safe_formula <- function(lhs = NULL,
                              rhs_terms = character(0),
                              alias_map = NULL,
                              intercept = TRUE,
                              env = baseenv()) {
  to_safe <- if (is.list(alias_map)) alias_map[["to_safe"]] else alias_map
  if (!is.character(to_safe) || is.null(names(to_safe))) {
    to_safe <- NULL
  }
  known_cols <- if (!is.null(to_safe)) names(to_safe) else character(0)

  map_var <- function(v) {
    v <- as.character(v)[1L]
    if (is.na(v) || !nzchar(v)) return("")
    if (!is.null(to_safe) && length(to_safe) > 0L) {
      mapped <- jasp_safe_lookup(to_safe, v, default = NA_character_)
      if (!is.na(mapped) && nzchar(mapped)) {
        return(jasp_backtick(mapped))
      }
    }
    jasp_backtick(v)
  }

  format_term_components <- function(comps) {
    comps <- as.character(comps)
    comps <- comps[!is.na(comps) & nzchar(comps)]
    if (length(comps) == 0L) return("")
    mapped <- vapply(comps, map_var, character(1L), USE.NAMES = FALSE)
    mapped <- mapped[nzchar(mapped)]
    if (length(mapped) == 0L) return("")
    paste(mapped, collapse = ":")
  }

  parse_char_term <- function(s) {
    s <- as.character(s)[1L]
    if (is.na(s) || !nzchar(s)) return("")
    if (s %in% known_cols) {
      return(map_var(s))
    }
    if (grepl(":", s, fixed = TRUE)) {
      parts <- strsplit(s, ":", fixed = TRUE)[[1L]]
      parts <- vapply(parts, function(p) {
        if (p %in% known_cols) p else trimws(p)
      }, character(1L), USE.NAMES = FALSE)
      return(format_term_components(parts))
    }
    map_var(s)
  }

  term_strs <- character(0)
  if (!is.null(rhs_terms) && length(rhs_terms) > 0L) {
    if (is.character(rhs_terms)) {
      term_strs <- vapply(rhs_terms, parse_char_term, character(1L), USE.NAMES = FALSE)
    } else if (is.list(rhs_terms)) {
      items <- if (!is.null(names(rhs_terms)) && ("components" %in% names(rhs_terms))) {
        list(rhs_terms)
      } else {
        rhs_terms
      }
      term_strs <- vapply(items, function(item) {
        if (is.null(item) || length(item) == 0L) return("")
        is_record <- is.list(item) && !is.null(names(item)) && ("components" %in% names(item))
        if (is_record) {
          item <- item[["components"]]
        }
        if (is.list(item)) {
          item <- unlist(item, recursive = TRUE, use.names = FALSE)
        }
        if (is.null(item) || length(item) == 0L) return("")
        if (!is_record && is.character(item) && length(item) == 1L) {
          return(parse_char_term(item))
        }
        format_term_components(item)
      }, character(1L), USE.NAMES = FALSE)
    } else {
      stop("`rhs_terms` must be a character vector, list of terms, or NULL.", call. = FALSE)
    }
  }
  term_strs <- unique(term_strs[!is.na(term_strs) & nzchar(term_strs)])

  if (length(term_strs) == 0L) {
    rhs_str <- if (isTRUE(intercept)) "1" else "0"
  } else if (isTRUE(intercept)) {
    rhs_str <- paste(term_strs, collapse = " + ")
  } else {
    rhs_str <- paste(c("0", term_strs), collapse = " + ")
  }

  lhs_str <- ""
  if (!is.null(lhs) && length(lhs) > 0L) {
    lhs_clean <- as.character(unlist(lhs, use.names = FALSE))
    lhs_clean <- lhs_clean[!is.na(lhs_clean) & nzchar(lhs_clean)]
    if (length(lhs_clean) == 1L) {
      lhs_str <- map_var(lhs_clean[1L])
    } else if (length(lhs_clean) > 1L) {
      lhs_mapped <- vapply(lhs_clean, map_var, character(1L), USE.NAMES = FALSE)
      lhs_str <- paste0("cbind(", paste(lhs_mapped, collapse = ", "), ")")
    }
  }

  f_str <- if (nzchar(lhs_str)) {
    paste(lhs_str, "~", rhs_str)
  } else {
    paste("~", rhs_str)
  }
  stats::as.formula(f_str, env = env)
}

#' Cleanly coerce a vector to numeric (`double`) without factor-code surprises.
#'
#' Preserves numeric values of numeric-labeled factors via `as.character()` (never
#' returning internal integer factor codes; non-numeric labels become `NA_real_`),
#' matching Python `jasp.series_to_numeric`. Supports numeric, integer, `integer64`,
#' logical, factor/ordered, character, `difftime`/`hms`, `Date`, and `POSIXct`/`POSIXlt`.
#' @export
jasp_to_numeric <- function(x) {
  if (is.null(x) || length(x) == 0L) return(numeric(0))
  if (inherits(x, "integer64")) {
    # Ensure bit64 S3 dispatch is registered so raw 64-bit integer bits are converted accurately.
    requireNamespace("bit64", quietly = TRUE)
    return(suppressWarnings(as.numeric(x)))
  }
  if (is.factor(x)) {
    return(suppressWarnings(as.numeric(trimws(as.character(x)))))
  }
  if (is.character(x)) {
    return(suppressWarnings(as.numeric(trimws(x))))
  }
  if (inherits(x, "POSIXt")) {
    return(as.numeric(as.POSIXct(x)))
  }
  if (inherits(x, "Date") || inherits(x, "difftime")) {
    return(as.numeric(x))
  }
  if (is.logical(x) || is.integer(x)) {
    return(as.numeric(x))
  }
  if (is.double(x)) {
    if (is.null(attributes(x))) return(x)
    return(as.numeric(x))
  }
  suppressWarnings(as.numeric(x))
}

#' Strictly coerce a vector to numeric with structured validation and missing/infinite controls.
#'
#' Built on `jasp_to_numeric()` so numeric, integer, `integer64`, logical, factor/ordered,
#' character, `Date`, `POSIXt`, and `difftime` inputs are handled consistently.
#' Distinguishes true missing entries (`NA`, `""`, `"NA"`, `"NaN"` after `trimws()`) from
#' invalid non-numeric text (e.g. `"abc"`).
#'
#' @param x Input vector to coerce.
#' @param label Human-readable variable label included in error messages.
#' @param allow_ordinal_labels Logical; if `FALSE`, rejects `factor`/`ordered` and
#'   `character` inputs.
#' @param allow_na Logical; if `FALSE`, rejects missing (`NA`/`NaN`) values.
#' @param allow_inf Logical; if `FALSE`, rejects infinite (`Inf`/`-Inf`) values.
#' @param error_mode `"validation_error"` (raises `jasp_validation_error()` on failure,
#'   returns numeric vector on success) or `"list"` (returns
#'   `list(ok, value, error, has_missing)`).
#' @param option Optional option name forwarded to `jasp_validation_error(..., option = option)`.
#' @export
jasp_coerce_numeric <- function(x,
                                label = "Variable",
                                allow_ordinal_labels = TRUE,
                                allow_na = TRUE,
                                allow_inf = FALSE,
                                error_mode = c("validation_error", "list"),
                                option = NULL) {
  error_mode <- match.arg(error_mode)
  lbl <- if (is.null(label) || length(label) == 0L || is.na(label[1L]) ||
             !nzchar(trimws(as.character(label)[1L]))) {
    "Variable"
  } else {
    jasp_decode(as.character(label)[1L])
  }

  fail <- function(msg, has_missing = FALSE) {
    if (identical(error_mode, "validation_error")) {
      jasp_validation_error(msg, option = option)
    }
    list(ok = FALSE, value = NULL, error = msg, has_missing = isTRUE(has_missing))
  }

  succeed <- function(val, has_missing = FALSE) {
    if (identical(error_mode, "validation_error")) {
      return(val)
    }
    list(ok = TRUE, value = val, error = NULL, has_missing = isTRUE(has_missing))
  }

  if (is.null(x)) {
    return(succeed(numeric(0), has_missing = FALSE))
  }

  if (is.list(x) && !inherits(x, "POSIXlt")) {
    return(fail(sprintf("Variable '%s' must be a vector coercible to numeric.", lbl)))
  }

  is_text_like <- is.factor(x) || is.character(x)
  if (!isTRUE(allow_ordinal_labels) && is_text_like) {
    return(fail(sprintf(
      "Variable '%s' must be numeric (categorical/text values are not allowed).",
      lbl
    )))
  }

  if (length(x) == 0L) {
    return(succeed(numeric(0), has_missing = FALSE))
  }

  v <- tryCatch(
    jasp_to_numeric(x),
    error = function(e) NULL
  )
  if (is.null(v) || !is.numeric(v) || length(v) != length(x)) {
    return(fail(sprintf("Variable '%s' could not be coerced to numeric.", lbl)))
  }

  if (is_text_like) {
    raw_chr <- if (is.factor(x)) as.character(x) else x
    trimmed <- trimws(raw_chr)
    is_true_missing <- is.na(raw_chr) | !nzchar(trimmed) | (trimmed %in% c("NA", "NaN"))
    invalid_mask <- !is_true_missing & is.na(v)
    if (any(invalid_mask)) {
      bad_examples <- unique(trimmed[invalid_mask])
      shown <- paste(sprintf("'%s'", utils::head(bad_examples, 3L)), collapse = ", ")
      return(fail(
        sprintf("Variable '%s' contains non-numeric value(s) (%s).", lbl, shown),
        has_missing = any(is_true_missing)
      ))
    }
  }

  has_missing <- any(is.na(v))
  has_inf <- any(!is.finite(v) & !is.na(v))

  if (!isTRUE(allow_na) && has_missing) {
    return(fail(
      sprintf("Variable '%s' contains missing values.", lbl),
      has_missing = TRUE
    ))
  }

  if (!isTRUE(allow_inf) && has_inf) {
    return(fail(
      sprintf("Variable '%s' contains infinite values (Inf/-Inf).", lbl),
      has_missing = has_missing
    ))
  }

  succeed(as.double(v), has_missing = has_missing)
}

#' Coerce a vector to a `factor` while preserving canonical `jasp_factor_levels(x)` order.
#'
#' Never sorts factor levels alphabetically when `x` already carries explicit factor
#' level ordering or when `levels` is supplied. Returns a fresh factor with clean
#' default (`NULL`) contrasts attribute.
#'
#' @param x Input vector or factor.
#' @param levels Optional explicit character vector of factor levels. When `NULL`,
#'   uses `jasp_factor_levels(x)`.
#' @param ordered Logical; whether to return an `ordered` factor (default `FALSE`).
#' @export
jasp_to_factor <- function(x, levels = NULL, ordered = FALSE) {
  ord_flag <- isTRUE(ordered)
  if (is.null(x) || length(x) == 0L) {
    lvls <- if (is.null(levels)) {
      if (is.factor(x)) base::levels(x) else character(0)
    } else {
      l <- as.character(levels)
      unique(l[!is.na(l)])
    }
    return(factor(character(0), levels = lvls, ordered = ord_flag))
  }

  if (inherits(x, "integer64")) {
    requireNamespace("bit64", quietly = TRUE)
  }

  if (is.null(levels)) {
    lvls <- jasp_factor_levels(x)
  } else {
    l <- as.character(levels)
    lvls <- unique(l[!is.na(l)])
  }

  factor(as.character(x), levels = lvls, ordered = ord_flag)
}

#' Evaluate `expr` with a deterministic seed when `set_seed` is `TRUE`, or directly otherwise.
#'
#' Delegates to `jasp_with_seed()` when `isTRUE(set_seed)` and `seed` is a finite
#' integer-convertible scalar, restoring `.Random.seed` on exit. Preserves caller-frame
#' lexical scoping via R promise forwarding.
#' @export
jasp_with_optional_seed <- function(set_seed, seed, expr) {
  use_seed <- FALSE
  seed_int <- NA_integer_
  if (isTRUE(set_seed) && !is.null(seed) && length(seed) >= 1L && !is.logical(seed)) {
    seed_num <- suppressWarnings(as.numeric(seed[1L]))
    if (length(seed_num) == 1L && is.finite(seed_num)) {
      cand <- suppressWarnings(as.integer(seed_num))
      if (!is.na(cand)) {
        use_seed <- TRUE
        seed_int <- cand
      }
    }
  }
  if (use_seed) {
    jasp_with_seed(seed_int, expr)
  } else {
    force(expr)
  }
}
