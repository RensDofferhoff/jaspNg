# Declarative typed options (`jasp_options()`) with camelCase <-> snake_case aliasing,
# strict JSON vector coercion, structured validation errors, and Salsa read-tracking hooks.

.to_camel_case <- function(s) {
  parts <- strsplit(s, "_", fixed = TRUE)[[1L]]
  if (length(parts) <= 1L) return(s)
  paste0(
    parts[1L],
    paste(vapply(parts[-1L], function(p) {
      if (!nzchar(p)) return("")
      paste0(toupper(substr(p, 1L, 1L)), substring(p, 2L))
    }, character(1L)), collapse = "")
  )
}

#' Construct a structured option validation error entry for wire `option_errors`.
#' @export
jasp_option_error <- function(option, message, variable = NULL, code = NULL) {
  opt <- if (is.null(option) || length(option) == 0L) "" else as.character(option)[1L]
  if (is.na(opt) || !nzchar(trimws(opt))) {
    stop("jasp_option_error() requires a non-empty string `option`.", call. = FALSE)
  }
  msg <- if (is.null(message) || length(message) == 0L) "" else paste(as.character(message), collapse = " ")
  if (is.na(msg) || !nzchar(trimws(msg))) msg <- "Invalid option value."
  err <- list(
    option  = opt,
    message = msg
  )
  if (!is.null(variable) && length(variable) > 0L) {
    var_s <- as.character(variable)[1L]
    if (!is.na(var_s) && nzchar(var_s)) err$variable <- var_s
  }
  if (!is.null(code) && length(code) > 0L) {
    code_s <- as.character(code)[1L]
    if (!is.na(code_s) && nzchar(code_s)) err$code <- code_s
  }
  err
}

#' Raise a structured validation error mapped to terminal `status = "validationError"`.
#' @export
jasp_validation_error <- function(message = NULL,
                                  option = NULL,
                                  variable = NULL,
                                  code = NULL,
                                  option_errors = NULL) {
  opt_errs <- list()
  if (!is.null(option_errors)) {
    if (is.list(option_errors) && !is.null(names(option_errors)) &&
        all(c("option", "message") %in% names(option_errors))) {
      raw_errs <- list(option_errors)
    } else if (is.list(option_errors)) {
      raw_errs <- option_errors
    } else {
      stop("option_errors must be a list of jasp_option_error() objects.", call. = FALSE)
    }
    for (item in raw_errs) {
      if (is.list(item) && !is.null(item$option)) {
        opt_errs[[length(opt_errs) + 1L]] <- jasp_option_error(
          option   = item$option,
          message  = item$message,
          variable = item$variable,
          code     = item$code
        )
      }
    }
  }

  has_msg <- !is.null(message) && length(message) > 0L
  msg <- if (has_msg) paste(as.character(message), collapse = " ") else ""
  if (is.na(msg)) msg <- ""

  if (!is.null(option) && length(option) > 0L) {
    opt_s <- as.character(option)[1L]
    if (!is.na(opt_s) && nzchar(trimws(opt_s))) {
      opt_msg <- if (nzchar(trimws(msg))) msg else "Invalid option value."
      opt_errs[[length(opt_errs) + 1L]] <- jasp_option_error(
        option   = opt_s,
        message  = opt_msg,
        variable = variable,
        code     = code
      )
    }
  }

  if (!nzchar(trimws(msg))) {
    if (length(opt_errs) > 0L) {
      msgs <- vapply(opt_errs, function(e) e$message, character(1L))
      msg <- paste(msgs, collapse = "\n")
    } else {
      msg <- "Invalid option value."
    }
  }

  cnd_fields <- list(message = msg)
  if (length(opt_errs) > 0L) {
    cnd_fields$option_errors <- opt_errs
  }
  stop(structure(
    cnd_fields,
    class = c("jasp_validation_error", "error", "condition")
  ))
}

.norm_opt_constraint_int <- function(val, arg_name) {
  if (is.null(val)) return(NULL)
  v <- suppressWarnings(as.numeric(val))
  if (length(v) != 1L || is.na(v) || !is.finite(v) || v != trunc(v) || v < 0) {
    stop(sprintf("%s must be a non-negative integer or NULL", arg_name), call. = FALSE)
  }
  as.integer(v)
}

.make_col_constraints <- function(min_levels = NULL,
                                  max_levels = NULL,
                                  min_numeric_levels = NULL,
                                  max_numeric_levels = NULL,
                                  min_non_missing = NULL,
                                  non_negative = FALSE,
                                  positive = FALSE,
                                  dataset_slot = NULL) {
  min_lv <- .norm_opt_constraint_int(min_levels, "min_levels")
  max_lv <- .norm_opt_constraint_int(max_levels, "max_levels")
  if (!is.null(min_lv) && !is.null(max_lv) && min_lv > max_lv) {
    stop("min_levels cannot exceed max_levels", call. = FALSE)
  }
  min_nl <- .norm_opt_constraint_int(min_numeric_levels, "min_numeric_levels")
  max_nl <- .norm_opt_constraint_int(max_numeric_levels, "max_numeric_levels")
  if (!is.null(min_nl) && !is.null(max_nl) && min_nl > max_nl) {
    stop("min_numeric_levels cannot exceed max_numeric_levels", call. = FALSE)
  }
  min_nm <- .norm_opt_constraint_int(min_non_missing, "min_non_missing")
  non_neg <- isTRUE(non_negative)
  pos <- isTRUE(positive)
  slot <- if (!is.null(dataset_slot) && length(dataset_slot) > 0L) {
    s <- as.character(dataset_slot)[1L]
    if (!is.na(s) && nzchar(s)) s else NULL
  } else {
    NULL
  }
  has_any <- !is.null(min_lv) || !is.null(max_lv) ||
    !is.null(min_nl) || !is.null(max_nl) ||
    !is.null(min_nm) || non_neg || pos
  if (!has_any) return(NULL)
  list(
    min_levels         = min_lv,
    max_levels         = max_lv,
    min_numeric_levels = min_nl,
    max_numeric_levels = max_nl,
    min_non_missing    = min_nm,
    non_negative       = non_neg,
    positive           = pos,
    dataset_slot       = slot
  )
}

.make_opt_field <- function(kind, default = NULL, required = FALSE, alias = NULL,
                            min = NULL, max = NULL, choices = NULL, item_schema = NULL,
                            allow_inf = FALSE, col_constraints = NULL,
                            drop_empty = TRUE, include_nuisance = FALSE) {
  structure(
    list(
      kind             = kind,
      default          = default,
      required         = isTRUE(required),
      alias            = alias,
      min              = min,
      max              = max,
      choices          = choices,
      item_schema      = item_schema,
      allow_inf        = isTRUE(allow_inf),
      col_constraints  = col_constraints,
      drop_empty       = isTRUE(drop_empty),
      include_nuisance = isTRUE(include_nuisance)
    ),
    class = "jasp_opt_field"
  )
}

#' @export
opt_string <- function(default = "", required = FALSE, alias = NULL) {
  .make_opt_field("string", default = default, required = required, alias = alias)
}

#' @export
opt_number <- function(default = 0.0, required = FALSE, alias = NULL, min = NULL, max = NULL) {
  .make_opt_field("number", default = default, required = required, alias = alias, min = min, max = max)
}

#' @export
opt_formula <- function(default = 0.0, required = FALSE, alias = NULL,
                        min = NULL, max = NULL, allow_inf = FALSE) {
  default_num <- if (is.null(default)) {
    NULL
  } else {
    jasp_parse_formula_num(default, default = NA_real_, name = "default", allow_inf = isTRUE(allow_inf))
  }
  .make_opt_field("formula", default = default_num, required = required, alias = alias,
                  min = min, max = max, allow_inf = isTRUE(allow_inf))
}

#' @export
opt_int <- function(default = 0L, required = FALSE, alias = NULL, min = NULL, max = NULL) {
  .make_opt_field("int", default = default, required = required, alias = alias, min = min, max = max)
}

#' @export
opt_bool <- function(default = FALSE, required = FALSE, alias = NULL) {
  .make_opt_field("bool", default = default, required = required, alias = alias)
}

#' @export
opt_enum <- function(choices, default = choices[1L], required = FALSE, alias = NULL) {
  choices <- as.character(choices)
  if (length(choices) == 0L) stop("opt_enum() requires at least one choice", call. = FALSE)
  .make_opt_field("enum", default = default, required = required, alias = alias, choices = choices)
}

#' @export
opt_var <- function(default = NULL, required = FALSE, alias = NULL,
                    min_levels = NULL, max_levels = NULL,
                    min_numeric_levels = NULL, max_numeric_levels = NULL,
                    min_non_missing = NULL, non_negative = FALSE,
                    positive = FALSE, dataset_slot = NULL) {
  cc <- .make_col_constraints(
    min_levels         = min_levels,
    max_levels         = max_levels,
    min_numeric_levels = min_numeric_levels,
    max_numeric_levels = max_numeric_levels,
    min_non_missing    = min_non_missing,
    non_negative       = non_negative,
    positive           = positive,
    dataset_slot       = dataset_slot
  )
  .make_opt_field("var", default = default, required = required, alias = alias,
                  col_constraints = cc)
}

#' @export
opt_vars <- function(default = character(0), required = FALSE, alias = NULL,
                     min_levels = NULL, max_levels = NULL,
                     min_numeric_levels = NULL, max_numeric_levels = NULL,
                     min_non_missing = NULL, non_negative = FALSE,
                     positive = FALSE, dataset_slot = NULL) {
  cc <- .make_col_constraints(
    min_levels         = min_levels,
    max_levels         = max_levels,
    min_numeric_levels = min_numeric_levels,
    max_numeric_levels = max_numeric_levels,
    min_non_missing    = min_non_missing,
    non_negative       = non_negative,
    positive           = positive,
    dataset_slot       = dataset_slot
  )
  .make_opt_field("vars", default = as.character(default), required = required, alias = alias,
                  col_constraints = cc)
}

#' @export
opt_list <- function(default = list(), required = FALSE, alias = NULL, item_schema = NULL) {
  .make_opt_field("list", default = default, required = required, alias = alias, item_schema = item_schema)
}

#' Declare a QML `CIField` option normalized strictly into `(0, 1)`.
#' Accepts `0.95`, `95`, `"95%"`, `list(value = 95)`, or `list("95%")`.
#' Cleared/blank widgets fall back to `default` (including `NULL` for optional fields).
#' @export
opt_ci <- function(default = 0.95, required = FALSE, alias = NULL) {
  def_val <- if (is.null(default)) {
    NULL
  } else {
    d <- suppressWarnings(as.numeric(default)[1L])
    if (is.na(d) || !is.finite(d)) {
      stop("opt_ci() default must be numeric in (0, 1) or (1, 100), or NULL", call. = FALSE)
    }
    if (d > 1.0 && d < 100.0) d <- d / 100.0
    if (!(d > 0.0 && d < 1.0)) {
      stop("opt_ci() default must lie strictly in (0, 1)", call. = FALSE)
    }
    as.double(d)
  }
  .make_opt_field("ci", default = def_val, required = required, alias = alias)
}

#' Declare a QML `PercentField` / opacity / proportion option normalized into `[0, 1]`.
#' Accepts `0.5`, `50`, `"50%"`, `0`, `100`, `list(value = 50)`, or `list("50%")`.
#' Cleared/blank widgets fall back to `default` (including `NULL` for optional fields).
#' @export
opt_proportion <- function(default = 0.5, required = FALSE, alias = NULL) {
  def_val <- if (is.null(default)) {
    NULL
  } else {
    d <- suppressWarnings(as.numeric(default)[1L])
    if (is.na(d) || !is.finite(d) || d < 0.0) {
      stop("opt_proportion() default must be numeric in [0, 1] or [0, 100], or NULL", call. = FALSE)
    }
    if (d > 1.0 && d <= 100.0) d <- d / 100.0
    if (d > 1.0) {
      stop("opt_proportion() default must lie in [0, 1] (or [0, 100])", call. = FALSE)
    }
    as.double(d)
  }
  .make_opt_field("proportion", default = def_val, required = required, alias = alias)
}

#' Declare a QML `PairsList` / paired `AssignedVariablesList` option normalized to `list(c("a", "b"), ...)`.
#' Supports all declarative column constraints (enforced on every unique assigned variable).
#' @export
opt_pairs <- function(default = list(), required = FALSE, alias = NULL, drop_empty = TRUE,
                      min_levels = NULL, max_levels = NULL,
                      min_numeric_levels = NULL, max_numeric_levels = NULL,
                      min_non_missing = NULL, non_negative = FALSE,
                      positive = FALSE, dataset_slot = NULL) {
  cc <- .make_col_constraints(
    min_levels         = min_levels,
    max_levels         = max_levels,
    min_numeric_levels = min_numeric_levels,
    max_numeric_levels = max_numeric_levels,
    min_non_missing    = min_non_missing,
    non_negative       = non_negative,
    positive           = positive,
    dataset_slot       = dataset_slot
  )
  .make_opt_field("pairs", default = default, required = required, alias = alias,
                  drop_empty = isTRUE(drop_empty), col_constraints = cc)
}

#' Declare a QML `ModelTermsList` / `postHocTerms` / `marginalMeanTerms` option.
#' When `include_nuisance = TRUE`, returns `list(list(components = chr, is_nuisance = lgl), ...)`.
#' When `include_nuisance = FALSE` (default), returns `list(c("A"), c("A", "B"), ...)`.
#' @export
opt_terms <- function(default = list(), required = FALSE, alias = NULL,
                      include_nuisance = FALSE) {
  .make_opt_field("terms", default = default, required = required, alias = alias,
                  include_nuisance = isTRUE(include_nuisance))
}

#' @export
opt_any <- function(default = NULL, required = FALSE, alias = NULL) {
  .make_opt_field("any", default = default, required = required, alias = alias)
}

#' Declare a typed JASP options schema (accepting both snake_case and QML camelCase).
#' @export
jasp_options <- function(...) {
  fields <- list(...)
  if (length(fields) == 0L) {
    return(structure(list(fields = list()), class = "jasp_options_schema"))
  }
  nms <- names(fields)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop("jasp_options(): every field must be named", call. = FALSE)
  }
  for (i in seq_along(fields)) {
    f <- fields[[i]]
    if (!inherits(f, "jasp_opt_field")) {
      # Allow plain default literals as shorthand!
      if (is.logical(f) && length(f) == 1L) fields[[i]] <- opt_bool(default = f)
      else if (is.integer(f) && length(f) == 1L) fields[[i]] <- opt_int(default = f)
      else if (is.numeric(f) && length(f) == 1L) fields[[i]] <- opt_number(default = f)
      else if (is.character(f) && length(f) == 1L) fields[[i]] <- opt_string(default = f)
      else if (is.character(f)) fields[[i]] <- opt_vars(default = f)
      else fields[[i]] <- opt_any(default = f)
    }
  }
  structure(list(fields = fields), class = "jasp_options_schema")
}

# ── Low-level QML wire helpers (`$jaspFloat`, QML envelopes, scalar wrappers) ─

.JASP_FLOAT_KEY           <- "$jaspFloat"
.QML_ENVELOPE_ALLOWED_KEYS <- c("value", "types", "optionKey", "isList", "raw", "model")
.QML_ENVELOPE_TRIGGER_KEYS <- c("types", "optionKey", "isList")
.QML_TRUE_STRINGS          <- c("true", "t", "1", "yes", "y", "on")
.QML_FALSE_STRINGS         <- c("false", "f", "0", "no", "n", "off")

.parse_jasp_float_tag <- function(tag_raw) {
  if (is.null(tag_raw) || length(tag_raw) == 0L) return(NaN)
  if (is.numeric(tag_raw)) return(as.double(tag_raw)[1L])
  tag <- tolower(trimws(as.character(tag_raw)[1L]))
  if (is.na(tag) || !nzchar(tag)) return(NaN)
  if (tag %in% c("inf", "+inf", "infinity", "+infinity", "\u221e", "+\u221e")) return(Inf)
  if (tag %in% c("-inf", "-infinity", "-\u221e")) return(-Inf)
  if (tag %in% c("nan", "na", "null")) return(NaN)
  v <- suppressWarnings(as.numeric(tag_raw[1L]))
  if (is.na(v)) NaN else as.double(v)
}

#' Return `TRUE` if `val` is a `list("$jaspFloat" = ...)` non-finite float sentinel.
#' @export
jasp_is_float_sentinel <- function(val) {
  is.list(val) && !is.data.frame(val) && length(val) == 1L &&
    identical(names(val), .JASP_FLOAT_KEY)
}

#' Recursively decode `list("$jaspFloat" = "Inf" | "-Inf" | "NaN" | ...)` sentinels
#' into native R `Inf`, `-Inf`, and `NaN` values across lists and scalars.
#' @export
jasp_unwrap_float_sentinels <- function(val) {
  if (jasp_is_float_sentinel(val)) {
    return(.parse_jasp_float_tag(val[[.JASP_FLOAT_KEY]]))
  }
  if (!is.list(val) || is.data.frame(val)) return(val)
  nms <- names(val)
  out <- lapply(val, jasp_unwrap_float_sentinels)
  if (!is.null(nms)) names(out) <- nms
  out
}

#' Return `TRUE` when `val` is a QML wire envelope (`{value, types|optionKey|isList|raw|model}`
#' or single-key `{value}`).
#'
#' Deliberately returns `FALSE` for:
#' - SEM multi-key nodes (`"optionKey" %in% names(val) && length(val) > 3L`),
#' - User row dicts that merely happen to contain `"value"` alongside other keys
#'   (e.g. `list(name = "Mean", value = 1.5)`),
#' - `data.frame` objects.
#' @export
jasp_is_qml_envelope <- function(val) {
  if (!is.list(val) || is.data.frame(val)) return(FALSE)
  nms <- names(val)
  if (is.null(nms) || length(nms) == 0L || any(!nzchar(nms))) return(FALSE)
  if (!("value" %in% nms)) return(FALSE)
  n <- length(val)
  if (("optionKey" %in% nms) && n > 3L) return(FALSE)
  if (n == 1L) return(TRUE)
  if (!all(nms %in% .QML_ENVELOPE_ALLOWED_KEYS)) return(FALSE)
  if (any(nms %in% .QML_ENVELOPE_TRIGGER_KEYS)) return(TRUE)
  if (n == 2L && (all(c("value", "raw") %in% nms) || all(c("value", "model") %in% nms))) {
    return(TRUE)
  }
  FALSE
}

#' Unwrap up to 8 layers of `$jaspFloat` sentinels and QML wire envelopes (`{value, types}`, etc.).
#' @export
jasp_unwrap_qml <- function(val) {
  cur <- val
  for (i in seq_len(8L)) {
    if (jasp_is_float_sentinel(cur)) {
      return(.parse_jasp_float_tag(cur[[.JASP_FLOAT_KEY]]))
    }
    if (jasp_is_qml_envelope(cur)) {
      cur <- cur[["value"]]
      next
    }
    break
  }
  cur
}

#' Recursively unwrap `$jaspFloat` sentinels and QML wire envelopes through nested lists.
#' @export
jasp_unwrap_qml_recursive <- function(val) {
  cur <- jasp_unwrap_qml(val)
  if (!is.list(cur) || is.data.frame(cur)) return(cur)
  nms <- names(cur)
  out <- lapply(cur, jasp_unwrap_qml_recursive)
  if (!is.null(nms)) names(out) <- nms
  out
}

#' Unwrap QML envelopes, `$jaspFloat` sentinels, AND `ComponentsList` 1-element scalar
#' list wrappers (`list("0.5")` -> `"0.5"`, `list(2)` -> `2`, `list()` -> `NULL`).
#' @export
jasp_unwrap_scalar <- function(val) {
  v <- jasp_unwrap_qml(val)
  for (i in seq_len(8L)) {
    if (is.list(v) && !is.data.frame(v)) {
      nms <- names(v)
      is_named_obj <- !is.null(nms) && length(v) > 0L && any(nzchar(nms))
      if (!is_named_obj) {
        if (length(v) == 0L) return(NULL)
        if (length(v) == 1L) {
          v <- jasp_unwrap_qml(v[[1L]])
          next
        }
      }
    }
    break
  }
  v
}

.is_qml_wrapper <- jasp_is_qml_envelope
.unwrap_qml <- jasp_unwrap_qml
.unwrap_qml_deep <- jasp_unwrap_qml_recursive

.extract_view_cast <- function(type_entry, comp_idx = 1L) {
  if (is.null(type_entry)) return("")
  if (is.character(type_entry)) {
    if (length(type_entry) == 1L) {
      t <- type_entry[1L]
    } else if (comp_idx >= 1L && comp_idx <= length(type_entry)) {
      t <- type_entry[comp_idx]
    } else {
      return("")
    }
    return(if (!is.na(t) && t %in% .VALID_VIEW_CASTS) t else "")
  }
  if (is.list(type_entry) && comp_idx >= 1L && comp_idx <= length(type_entry)) {
    item <- type_entry[[comp_idx]]
    if (is.character(item) && length(item) == 1L && !is.na(item) && item %in% .VALID_VIEW_CASTS) {
      return(item)
    }
  }
  ""
}

.resolve_view_casts_in_options <- function(raw_options, datasets) {
  if (!is.list(raw_options) || inherits(raw_options, "jasp_options") || length(datasets) == 0L) {
    return(raw_options)
  }
  has_casts <- any(vapply(datasets, function(ds) {
    length(ds$fingerprints$cast_aliases) > 0L
  }, logical(1L)))
  if (!has_casts) return(raw_options)

  resolve_name <- function(name, type_entry, comp_idx = 1L) {
    if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) return(name)
    cast <- .extract_view_cast(type_entry, comp_idx)
    if (!nzchar(cast)) return(name)
    for (ds in datasets) {
      res <- ds$resolve_cast(name, cast)
      if (!identical(res, name)) return(res)
    }
    name
  }

  rewrite_elem <- function(elem, type_entry) {
    if (is.character(elem) && length(elem) == 1L) {
      return(resolve_name(elem, type_entry, 1L))
    }
    if (is.character(elem) && length(elem) > 1L) {
      return(vapply(seq_along(elem), function(j) resolve_name(elem[j], type_entry, j), character(1L)))
    }
    if (is.list(elem) && length(elem) > 0L && is.null(names(elem)) &&
        all(vapply(elem, function(x) is.character(x) && length(x) == 1L, logical(1L)))) {
      return(lapply(seq_along(elem), function(j) resolve_name(elem[[j]], type_entry, j)))
    }
    walk(elem)
  }

  type_for_idx <- function(types, idx) {
    if (is.null(types)) return(NULL)
    if (is.character(types)) {
      if (length(types) == 1L) return(types)
      if (idx <= length(types)) return(types[idx])
      return(NULL)
    }
    if (is.list(types)) {
      if (idx <= length(types)) return(types[[idx]])
      return(NULL)
    }
    NULL
  }

  rewrite_var_node <- function(node) {
    out <- node
    opt_key <- node[["optionKey"]]
    opt_key <- if (is.character(opt_key) && length(opt_key) == 1L && nzchar(opt_key)) opt_key else ""
    keep_original <- nzchar(opt_key) && length(node) > 3L

    values <- node[["value"]]
    types  <- node[["types"]]

    if (is.character(values) && length(values) == 1L) {
      t_entry <- if (is.list(types) && length(types) >= 1L) types[[1L]]
                 else if (is.character(types) && length(types) >= 1L) types[1L]
                 else types
      out[["value"]] <- resolve_name(values, t_entry, 1L)
    } else if (is.character(values) && length(values) > 1L) {
      out[["value"]] <- vapply(seq_along(values), function(i) {
        resolve_name(values[i], type_for_idx(types, i), 1L)
      }, character(1L))
    } else if (is.list(values)) {
      new_vals <- vector("list", length(values))
      for (i in seq_along(values)) {
        elem <- values[[i]]
        t_entry <- type_for_idx(types, i)
        if (nzchar(opt_key) && !keep_original && is.list(elem) && !is.null(names(elem)) && (opt_key %in% names(elem))) {
          new_elem <- elem
          for (kn in names(elem)) {
            if (identical(kn, opt_key)) {
              new_elem[[kn]] <- rewrite_elem(elem[[kn]], t_entry)
            } else {
              new_elem[[kn]] <- walk(elem[[kn]])
            }
          }
          new_vals[[i]] <- new_elem
        } else {
          new_vals[[i]] <- rewrite_elem(elem, t_entry)
        }
      }
      if (!is.null(names(values))) names(new_vals) <- names(values)
      out[["value"]] <- new_vals
    }

    if (keep_original && !is.null(out[["columns"]])) {
      cols_val <- out[["columns"]]
      if (is.character(cols_val)) {
        out[["columns"]] <- vapply(seq_along(cols_val), function(k) {
          resolve_name(cols_val[k], type_for_idx(types, k), 1L)
        }, character(1L))
      } else if (is.list(cols_val)) {
        out[["columns"]] <- lapply(seq_along(cols_val), function(k) {
          cn <- cols_val[[k]]
          if (is.character(cn) && length(cn) == 1L) resolve_name(cn, type_for_idx(types, k), 1L) else cn
        })
      }
    }
    out
  }

  walk <- function(obj) {
    if (!is.list(obj) || is.data.frame(obj)) return(obj)
    nms <- names(obj)
    if (!is.null(nms) && ("value" %in% nms) && ("types" %in% nms)) {
      return(rewrite_var_node(obj))
    }
    res <- lapply(obj, walk)
    if (!is.null(nms)) names(res) <- nms
    res
  }

  walk(raw_options)
}

.df_rows_to_list <- function(df) {
  n <- nrow(df)
  if (n == 0L) return(list())
  cols <- names(df)
  rows <- vector("list", n)
  for (i in seq_len(n)) {
    row_obj <- vector("list", length(cols))
    names(row_obj) <- cols
    for (j in seq_along(cols)) {
      col <- df[[j]]
      val <- if (is.data.frame(col)) {
        sub <- .df_rows_to_list(col[i, , drop = FALSE])[[1L]]
        all_na_null <- length(sub) > 0L && all(vapply(sub, function(el) {
          is.null(el) || (is.atomic(el) && length(el) == 1L && is.na(el) && !is.nan(el))
        }, logical(1L)))
        if (all_na_null) NULL else sub
      } else if (is.matrix(col)) {
        col[i, , drop = TRUE]
      } else if (is.list(col)) {
        col[[i]]
      } else {
        col[i]
      }
      if (is.null(val)) row_obj[j] <- list(NULL) else row_obj[[j]] <- val
    }
    rows[[i]] <- row_obj
  }
  rows
}

.normalize_qml_types_vec <- function(raw_types) {
  if (is.null(raw_types) || length(raw_types) == 0L) return(character(0))
  if (is.character(raw_types)) {
    if (length(raw_types) == 1L) {
      s <- trimws(raw_types)
      return(if (is.na(s) || !nzchar(s)) character(0) else s)
    }
    out <- trimws(raw_types)
    out[is.na(out)] <- ""
    return(out)
  }
  if (is.list(raw_types)) {
    out <- character(0)
    for (item in raw_types) {
      if (is.null(item)) next
      if (is.character(item)) {
        s <- trimws(item)
        s[is.na(s)] <- ""
        out <- c(out, s)
      } else if (is.list(item)) {
        out <- c(out, .normalize_qml_types_vec(item))
      } else {
        s <- trimws(as.character(item))
        s <- s[!is.na(s)]
        if (length(s) > 0L) out <- c(out, s)
      }
    }
    return(out)
  }
  s <- trimws(as.character(raw_types))
  s[!is.na(s) & nzchar(s)]
}

.is_blank_scalar <- function(v) {
  if (is.null(v)) return(TRUE)
  if (is.list(v) && !is.data.frame(v) && length(v) == 0L) return(TRUE)
  if (is.atomic(v) && length(v) == 0L) return(TRUE)
  if (is.atomic(v) && length(v) == 1L && is.na(v) && !is.nan(v)) return(TRUE)
  if (is.character(v) && length(v) == 1L && !nzchar(trimws(v))) return(TRUE)
  FALSE
}

.blank_fallback <- function(name, field) {
  if (isTRUE(field$required) && is.null(field$default)) {
    jasp_validation_error(sprintf("Required option '%s' is missing.", name))
  }
  field$default
}

.coerce_bool_scalar <- function(v, default = FALSE) {
  v <- jasp_unwrap_scalar(v)
  if (.is_blank_scalar(v)) return(default)
  if (is.list(v)) {
    v <- unlist(v, use.names = FALSE)
    if (length(v) == 0L) return(default)
  }
  v1 <- v[1L]
  if (is.logical(v1)) return(if (is.na(v1)) default else isTRUE(v1))
  if (is.numeric(v1)) return(if (is.na(v1) || is.nan(v1)) default else v1 != 0)
  if (is.character(v1)) {
    s <- tolower(trimws(v1))
    if (s %in% .QML_TRUE_STRINGS) return(TRUE)
    if (s %in% .QML_FALSE_STRINGS) return(FALSE)
  }
  default
}

#' Normalize JASP `ModelTermsList` (`modelTerms`, `withinModelTerms`, `postHocTerms`,
#' `marginalMeanTerms`) from QML envelopes, `data.frame`s from `jsonlite`, lists of
#' `list(components = ..., isNuisance = ...)`, matrices, or plain character vectors.
#'
#' When `include_nuisance = TRUE` (default), returns a list of
#' `list(components = character(...), is_nuisance = logical(1L))` entries.
#' When `include_nuisance = FALSE`, returns a list of character vectors `list(c("A"), c("A", "B"))`.
#' When `raw` yields no terms and `default_factors`/`default_covs` are supplied, generates the
#' default factorial expansion (all interactions if `include_interactions = TRUE`, else main effects)
#' plus additive covariates.
#' @export
jasp_parse_model_terms <- function(raw,
                                   default_factors = character(0),
                                   default_covs = character(0),
                                   include_interactions = TRUE,
                                   include_nuisance = TRUE) {
  val <- jasp_unwrap_qml(raw)
  out <- list()

  extract_comps <- function(x) {
    u <- jasp_unwrap_qml_recursive(x)
    if (is.null(u) || length(u) == 0L) return(character(0))
    v <- as.character(unlist(u, use.names = FALSE))
    v[!is.na(v) & nzchar(v)]
  }

  push_term <- function(comps, is_nuis = FALSE) {
    if (length(comps) == 0L) return(invisible(NULL))
    if (isTRUE(include_nuisance)) {
      out[[length(out) + 1L]] <<- list(
        components  = comps,
        is_nuisance = isTRUE(is_nuis)
      )
    } else {
      out[[length(out) + 1L]] <<- comps
    }
    invisible(NULL)
  }

  if (is.data.frame(val)) {
    val <- .df_rows_to_list(val)
  } else if (is.matrix(val)) {
    rows_m <- vector("list", nrow(val))
    for (i in seq_len(nrow(val))) rows_m[[i]] <- as.character(val[i, , drop = TRUE])
    val <- rows_m
  }

  if (is.character(val) && length(val) > 0L) {
    for (nm in val[!is.na(val) & nzchar(val)]) {
      push_term(nm, FALSE)
    }
  } else if (is.list(val) && length(val) > 0L) {
    nms_top <- names(val)
    if (!is.null(nms_top) && ("components" %in% nms_top)) {
      val <- list(val)
    }
    for (item in val) {
      if (is.null(item)) next
      if (is.list(item) && !is.data.frame(item) && !is.null(names(item)) && ("components" %in% names(item))) {
        comps <- extract_comps(item[["components"]])
        raw_nuis <- if ("isNuisance" %in% names(item)) item[["isNuisance"]] else item[["is_nuisance"]]
        push_term(comps, .coerce_bool_scalar(raw_nuis, default = FALSE))
      } else {
        comps <- extract_comps(item)
        push_term(comps, FALSE)
      }
    }
  }

  if (length(out) > 0L) return(out)

  facs <- as.character(default_factors)
  facs <- facs[!is.na(facs) & nzchar(facs)]
  covs <- as.character(default_covs)
  covs <- covs[!is.na(covs) & nzchar(covs)]

  if (length(facs) > 0L) {
    max_ord <- if (isTRUE(include_interactions)) length(facs) else 1L
    for (k in seq_len(max_ord)) {
      cm <- utils::combn(facs, k, simplify = FALSE)
      for (cvec in cm) {
        push_term(as.character(cvec), FALSE)
      }
    }
  }
  for (cv in covs) {
    push_term(cv, FALSE)
  }
  out
}

.coerce_opt_value <- function(name, field, raw) {
  kind <- field$kind

  if (kind == "list") {
    v <- jasp_unwrap_qml(raw)
    if (is.null(v)) return(.blank_fallback(name, field))

    if (!is.null(field$item_schema) && inherits(field$item_schema, "jasp_options_schema")) {
      if (is.data.frame(v)) {
        items <- .df_rows_to_list(v)
      } else if (is.list(v)) {
        if (length(v) == 0L) {
          items <- list()
        } else {
          nms <- names(v)
          has_names <- !is.null(nms) && any(nzchar(nms))
          if (!has_names) {
            items <- v
          } else {
            acc_child <- options_accepted_names(field$item_schema)
            if (any(nms %in% acc_child)) {
              items <- list(v)
            } else {
              items <- v
            }
          }
        }
      } else {
        items <- as.list(v)
      }
      out_lst <- lapply(items, function(el) validate_jasp_options(field$item_schema, el))
      return(out_lst)
    }

    if (is.data.frame(v)) {
      return(jasp_unwrap_qml_recursive(.df_rows_to_list(v)))
    }
    lst <- if (is.list(v)) jasp_unwrap_qml_recursive(v) else jasp_unwrap_qml_recursive(as.list(v))
    return(lst)
  }

  if (kind == "terms") {
    v <- jasp_unwrap_qml(raw)
    if (is.null(v)) return(.blank_fallback(name, field))
    if (is.list(v) && !is.data.frame(v) && length(v) == 0L) return(.blank_fallback(name, field))
    if (is.data.frame(v) && nrow(v) == 0L) return(.blank_fallback(name, field))
    if (is.atomic(v) && length(v) == 0L) return(.blank_fallback(name, field))
    parsed <- jasp_parse_model_terms(v, include_nuisance = isTRUE(field$include_nuisance))
    if (length(parsed) == 0L) return(.blank_fallback(name, field))
    return(parsed)
  }

  if (kind == "pairs") {
    v <- jasp_unwrap_qml(raw)
    if (is.null(v)) return(.blank_fallback(name, field))
    drop_empty <- isTRUE(field$drop_empty)
    pairs <- list()

    extract_pair_elem <- function(x) {
      u <- jasp_unwrap_scalar(x)
      if (is.null(u) || length(u) == 0L) return("")
      if (is.character(u)) {
        s <- u[1L]
        return(if (is.na(s)) "" else s)
      }
      if (is.list(u)) {
        u <- unlist(u, use.names = FALSE)
        if (length(u) == 0L) return("")
        s <- as.character(u[1L])
        return(if (is.na(s)) "" else s)
      }
      s <- as.character(u[1L])
      if (is.na(s)) "" else s
    }

    if (is.matrix(v)) {
      if (nrow(v) == 0L) return(pairs)
      if (ncol(v) < 2L) {
        jasp_validation_error(sprintf("Option '%s' must contain pairs of variable names.", name))
      }
      for (i in seq_len(nrow(v))) {
        a <- extract_pair_elem(v[i, 1L])
        b <- extract_pair_elem(v[i, 2L])
        if (!drop_empty || (nzchar(a) && nzchar(b))) {
          pairs[[length(pairs) + 1L]] <- c(a, b)
        }
      }
      return(pairs)
    }

    if (is.data.frame(v)) {
      if (nrow(v) == 0L) return(pairs)
      if (ncol(v) < 2L) {
        jasp_validation_error(sprintf("Option '%s' must contain pairs of variable names.", name))
      }
      for (i in seq_len(nrow(v))) {
        a <- extract_pair_elem(if (is.list(v[[1L]])) v[[1L]][[i]] else v[[1L]][i])
        b <- extract_pair_elem(if (is.list(v[[2L]])) v[[2L]][[i]] else v[[2L]][i])
        if (!drop_empty || (nzchar(a) && nzchar(b))) {
          pairs[[length(pairs) + 1L]] <- c(a, b)
        }
      }
      return(pairs)
    }

    if (is.list(v)) {
      for (item in v) {
        u <- jasp_unwrap_qml(item)
        if (is.character(u) && length(u) >= 2L) {
          a <- if (is.na(u[1L])) "" else u[1L]
          b <- if (is.na(u[2L])) "" else u[2L]
          if (!drop_empty || (nzchar(a) && nzchar(b))) {
            pairs[[length(pairs) + 1L]] <- c(a, b)
          }
        } else if (is.list(u) && !is.data.frame(u) && length(u) >= 2L) {
          a <- extract_pair_elem(u[[1L]])
          b <- extract_pair_elem(u[[2L]])
          if (!drop_empty || (nzchar(a) && nzchar(b))) {
            pairs[[length(pairs) + 1L]] <- c(a, b)
          }
        }
      }
      return(pairs)
    }

    if (is.atomic(v) && length(v) == 0L) return(pairs)
    jasp_validation_error(sprintf("Option '%s' must be a list of variable pairs.", name))
  }

  if (kind == "vars") {
    v <- jasp_unwrap_qml(raw)
    if (is.null(v)) return(.blank_fallback(name, field))
    if (is.character(v)) {
      return(v[!is.na(v) & nzchar(v)])
    }
    if (is.list(v) && !is.data.frame(v)) {
      if (length(v) == 0L) return(character(0))
      nms <- names(v)
      if (!is.null(nms) && any(nzchar(nms))) {
        jasp_validation_error(sprintf("Option '%s' must be a list of variable names.", name))
      }
      out_vars <- character(0)
      for (el in v) {
        u <- jasp_unwrap_qml(el)
        if (is.null(u) || (is.list(u) && !is.data.frame(u) && length(u) == 0L)) next
        if (is.character(u)) {
          u_clean <- u[!is.na(u) & nzchar(u)]
          if (length(u_clean) > 0L) out_vars <- c(out_vars, u_clean)
        } else {
          jasp_validation_error(sprintf(
            "Option '%s' must contain variable names (character strings).", name
          ))
        }
      }
      return(out_vars)
    }
    jasp_validation_error(sprintf(
      "Option '%s' must be a variable name or character vector of variable names.", name
    ))
  }

  if (kind == "var") {
    v <- jasp_unwrap_scalar(raw)
    if (is.null(v) || (is.atomic(v) && length(v) == 0L) ||
        (is.atomic(v) && length(v) == 1L && is.na(v) && !is.nan(v))) {
      return(.blank_fallback(name, field))
    }
    if (is.character(v)) {
      vals <- v[!is.na(v) & nzchar(v)]
      if (length(vals) == 0L) return(.blank_fallback(name, field))
      return(vals[1L])
    }
    if (is.list(v) && !is.data.frame(v)) {
      nms <- names(v)
      if (!is.null(nms) && any(nzchar(nms))) {
        jasp_validation_error(sprintf("Option '%s' must be a variable name (character string).", name))
      }
      for (el in v) {
        u <- jasp_unwrap_qml(el)
        if (is.null(u) || (is.list(u) && length(u) == 0L)) next
        if (is.character(u)) {
          u_clean <- u[!is.na(u) & nzchar(u)]
          if (length(u_clean) > 0L) return(u_clean[1L])
        } else {
          jasp_validation_error(sprintf("Option '%s' must be a variable name (character string).", name))
        }
      }
      return(.blank_fallback(name, field))
    }
    jasp_validation_error(sprintf("Option '%s' must be a variable name (character string).", name))
  }

  if (kind == "string") {
    v <- jasp_unwrap_scalar(raw)
    if (is.null(v) || (is.atomic(v) && length(v) == 0L) ||
        (is.atomic(v) && length(v) == 1L && is.na(v) && !is.nan(v))) {
      return(.blank_fallback(name, field))
    }
    if (is.list(v)) v <- unlist(v, use.names = FALSE)
    if (length(v) == 0L) return(.blank_fallback(name, field))
    val <- as.character(v)[1L]
    if (is.na(val)) val <- ""
    return(val)
  }

  if (kind == "bool") {
    v <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v)) return(.blank_fallback(name, field))
    if (is.list(v)) {
      v <- unlist(v, use.names = FALSE)
      if (length(v) == 0L) return(.blank_fallback(name, field))
    }
    v1 <- v[1L]
    if (is.logical(v1)) {
      if (is.na(v1)) return(.blank_fallback(name, field))
      return(isTRUE(v1))
    }
    if (is.numeric(v1)) {
      if (is.na(v1) || is.nan(v1)) return(.blank_fallback(name, field))
      return(v1 != 0)
    }
    if (is.character(v1)) {
      s <- tolower(trimws(v1))
      if (!nzchar(s)) return(.blank_fallback(name, field))
      if (s %in% .QML_TRUE_STRINGS) return(TRUE)
      if (s %in% .QML_FALSE_STRINGS) return(FALSE)
      jasp_validation_error(sprintf("Option '%s' must be a boolean (got '%s').", name, v1))
    }
    jasp_validation_error(sprintf("Option '%s' must be a boolean.", name))
  }

  if (kind == "number") {
    v <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v)) return(.blank_fallback(name, field))
    if (is.logical(v)) {
      jasp_validation_error(sprintf("Option '%s' must be numeric.", name))
    }
    if (is.list(v)) {
      v <- unlist(v, use.names = FALSE)
      if (length(v) == 0L) return(.blank_fallback(name, field))
    }
    v1 <- v[1L]
    if (is.character(v1)) {
      s <- trimws(v1)
      if (is.na(s) || !nzchar(s)) return(.blank_fallback(name, field))
      low <- tolower(s)
      num <- if (low %in% c("inf", "+inf", "infinity", "+infinity", "\u221e", "+\u221e")) {
        Inf
      } else if (low %in% c("-inf", "-infinity", "-\u221e")) {
        -Inf
      } else {
        suppressWarnings(as.numeric(s))
      }
    } else if (is.numeric(v1)) {
      num <- as.double(v1)
    } else {
      jasp_validation_error(sprintf("Option '%s' must be numeric.", name))
    }
    if (is.na(num)) jasp_validation_error(sprintf("Option '%s' must be numeric.", name))
    if (!is.null(field$min) && num < field$min) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be >= %g.", name, num, field$min))
    }
    if (!is.null(field$max) && num > field$max) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be <= %g.", name, num, field$max))
    }
    return(as.double(num))
  }

  if (kind == "ci") {
    v <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v)) return(.blank_fallback(name, field))
    if (is.logical(v)) {
      jasp_validation_error(sprintf("Option '%s' must be a confidence interval level in (0, 1).", name))
    }
    if (is.list(v)) {
      v <- unlist(v, use.names = FALSE)
      if (length(v) == 0L) return(.blank_fallback(name, field))
    }
    v1 <- v[1L]
    has_pct <- FALSE
    if (is.character(v1)) {
      s <- trimws(v1)
      if (is.na(s) || !nzchar(s)) return(.blank_fallback(name, field))
      if (grepl("%+$", s)) {
        has_pct <- TRUE
        s <- trimws(sub("%+$", "", s))
      }
      if (!nzchar(s)) return(.blank_fallback(name, field))
      num <- suppressWarnings(as.numeric(s))
    } else if (is.numeric(v1)) {
      num <- as.double(v1)
    } else {
      jasp_validation_error(sprintf("Option '%s' must be a numeric confidence level.", name))
    }
    if (is.na(num) || !is.finite(num)) {
      jasp_validation_error(sprintf("Option '%s' must be a finite confidence level in (0, 1).", name))
    }
    if (has_pct && num > 0.0 && num < 100.0) {
      num <- num / 100.0
    } else if (!has_pct && num > 1.0 && num < 100.0) {
      num <- num / 100.0
    }
    if (!(num > 0.0 && num < 1.0)) {
      jasp_validation_error(sprintf(
        "Option '%s' (%g) must be strictly between 0 and 1 (or between 1%% and 100%%).", name, num
      ))
    }
    return(as.double(num))
  }

  if (kind == "proportion") {
    v <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v)) return(.blank_fallback(name, field))
    if (is.logical(v)) {
      jasp_validation_error(sprintf("Option '%s' must be a proportion in [0, 1] or [0, 100].", name))
    }
    if (is.list(v)) {
      v <- unlist(v, use.names = FALSE)
      if (length(v) == 0L) return(.blank_fallback(name, field))
    }
    v1 <- v[1L]
    has_pct <- FALSE
    if (is.character(v1)) {
      s <- trimws(v1)
      if (is.na(s) || !nzchar(s)) return(.blank_fallback(name, field))
      if (grepl("%+$", s)) {
        has_pct <- TRUE
        s <- trimws(sub("%+$", "", s))
      }
      if (!nzchar(s)) return(.blank_fallback(name, field))
      num <- suppressWarnings(as.numeric(s))
    } else if (is.numeric(v1)) {
      num <- as.double(v1)
    } else {
      jasp_validation_error(sprintf("Option '%s' must be a numeric proportion.", name))
    }
    if (is.na(num) || !is.finite(num) || num < 0.0 || num > 100.0) {
      jasp_validation_error(sprintf("Option '%s' must be between 0 and 1 (or 0%% and 100%%).", name))
    }
    if (has_pct) {
      num <- num / 100.0
    } else if (num > 1.0) {
      num <- num / 100.0
    }
    if (num < 0.0 || num > 1.0) {
      jasp_validation_error(sprintf("Option '%s' (%g) must lie in [0, 1].", name, num))
    }
    return(as.double(num))
  }

  if (kind == "formula") {
    v_raw <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v_raw)) return(.blank_fallback(name, field))
    v <- jasp_parse_formula_num(v_raw, default = field$default, name = name, allow_inf = isTRUE(field$allow_inf))
    if (is.null(v)) return(.blank_fallback(name, field))
    if (is.na(v)) jasp_validation_error(sprintf("Option '%s' must evaluate to a number.", name))
    if (!is.null(field$min) && v < field$min) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be >= %g.", name, v, field$min))
    }
    if (!is.null(field$max) && v > field$max) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be <= %g.", name, v, field$max))
    }
    return(as.double(v))
  }

  if (kind == "int") {
    v <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v)) return(.blank_fallback(name, field))
    if (is.logical(v)) {
      jasp_validation_error(sprintf("Option '%s' must be an integer.", name))
    }
    if (is.list(v)) {
      v <- unlist(v, use.names = FALSE)
      if (length(v) == 0L) return(.blank_fallback(name, field))
    }
    v1 <- v[1L]
    if (is.character(v1)) {
      s <- trimws(v1)
      if (is.na(s) || !nzchar(s)) return(.blank_fallback(name, field))
      num <- suppressWarnings(as.numeric(s))
    } else if (is.numeric(v1)) {
      num <- as.numeric(v1)
    } else {
      jasp_validation_error(sprintf("Option '%s' must be an integer.", name))
    }
    if (is.na(num) || !is.finite(num) || num != trunc(num)) {
      jasp_validation_error(sprintf("Option '%s' must be an integer.", name))
    }
    iv <- as.integer(num)
    if (!is.null(field$min) && iv < field$min) {
      jasp_validation_error(sprintf("Option '%s' (%d) must be >= %d.", name, iv, field$min))
    }
    if (!is.null(field$max) && iv > field$max) {
      jasp_validation_error(sprintf("Option '%s' (%d) must be <= %d.", name, iv, field$max))
    }
    return(iv)
  }

  if (kind == "enum") {
    v <- jasp_unwrap_scalar(raw)
    if (.is_blank_scalar(v)) return(.blank_fallback(name, field))
    if (is.list(v)) {
      v <- unlist(v, use.names = FALSE)
      if (length(v) == 0L) return(.blank_fallback(name, field))
    }
    s <- as.character(v)[1L]
    if (is.na(s) || !nzchar(trimws(s))) return(.blank_fallback(name, field))
    if (!(s %in% field$choices)) {
      jasp_validation_error(sprintf(
        "Option '%s' has invalid value '%s' (expected one of: %s).",
        name, s, paste(field$choices, collapse = ", ")
      ))
    }
    return(s)
  }

  jasp_unwrap_qml_recursive(raw)
}

#' Validate and normalize a raw options list against a `jasp_options_schema`.
#' Returns a `jasp_options` S3 object that captures QML `types` metadata on
#' `attr(out, "qml_types")` and supports Salsa read-tracking inside `jasp_step()`.
#' @export
validate_jasp_options <- function(schema, raw_options) {
  if (inherits(raw_options, "jasp_options")) return(raw_options)
  raw <- if (is.null(raw_options)) list() else as.list(raw_options)

  if (is.null(schema)) {
    return(structure(raw, class = "jasp_options"))
  }
  if (!inherits(schema, "jasp_options_schema")) {
    stop("Expected a jasp_options_schema object", call. = FALSE)
  }

  raw_names <- names(raw)
  out <- list()
  qml_types <- list()
  found_flags <- list()

  for (fname in names(schema$fields)) {
    f <- schema$fields[[fname]]
    camel <- .to_camel_case(fname)
    cand_keys <- unique(c(fname, f$alias, camel))
    cand_keys <- cand_keys[!is.null(cand_keys) & nzchar(cand_keys)]

    # 1. Capture sibling "<field>.types" / "<camel>.types" / "<alias>.types" first
    captured_t <- character(0)
    if (!is.null(raw_names)) {
      for (ck in cand_keys) {
        dotted <- paste0(ck, ".types")
        if (dotted %in% raw_names && !is.null(raw[[dotted]])) {
          t_vec <- .normalize_qml_types_vec(raw[[dotted]])
          if (length(t_vec) > 0L) {
            captured_t <- t_vec
            break
          }
        }
      }
    }

    found <- FALSE
    raw_val <- NULL
    if (!is.null(raw_names)) {
      for (ck in cand_keys) {
        if (ck %in% raw_names) {
          raw_val <- raw[[ck]]
          found <- TRUE
          break
        }
      }
    }
    found_flags[[fname]] <- found

    # 2. Inline envelope `types` overrides sibling `.types` if present
    if (found && is.list(raw_val) && !is.data.frame(raw_val) &&
        !is.null(names(raw_val)) && ("types" %in% names(raw_val)) &&
        !is.null(raw_val[["types"]])) {
      t_inline <- .normalize_qml_types_vec(raw_val[["types"]])
      if (length(t_inline) > 0L) {
        captured_t <- t_inline
      }
    }

    if (length(captured_t) > 0L) {
      qml_types[[fname]] <- captured_t
    }

    if (!found && isTRUE(f$required) && is.null(f$default)) {
      jasp_validation_error(sprintf("Required option '%s' is missing.", fname))
    }
    val <- if (found) .coerce_opt_value(fname, f, raw_val) else f$default
    out[fname] <- list(val)
  }

  # 3. Auto-populate explicit `<field>_types` sibling schema fields if declared & not passed directly
  if (length(qml_types) > 0L) {
    for (fname in names(schema$fields)) {
      if (isTRUE(found_flags[[fname]])) next
      if (endsWith(fname, "_types") && nchar(fname) > 6L) {
        base_nm <- substr(fname, 1L, nchar(fname) - 6L)
        if (!is.null(qml_types[[base_nm]])) {
          f <- schema$fields[[fname]]
          out[fname] <- list(.coerce_opt_value(fname, f, qml_types[[base_nm]]))
        }
      }
    }
  }

  # Preserve limit override channels if passed in raw options.
  for (ov_key in c("overrideLimits", "limitOverrides")) {
    if (!is.null(raw_names) && ov_key %in% raw_names && !(ov_key %in% names(out))) {
      out[ov_key] <- list(raw[[ov_key]])
    }
  }

  res <- structure(out, class = "jasp_options")
  if (length(qml_types) > 0L) {
    attr(res, "qml_types") <- qml_types
  }
  res
}

.resolve_opt_field_name <- function(opts, field) {
  f <- as.character(field)[1L]
  if (is.na(f) || !nzchar(f)) return("")
  raw_names <- base::names(unclass(opts))
  if (!is.null(raw_names)) {
    if (f %in% raw_names) return(f)
    for (nm in raw_names) {
      if (identical(.to_camel_case(nm), f)) return(nm)
    }
  }
  qt <- attr(opts, "qml_types")
  if (!is.null(qt) && !is.null(names(qt))) {
    if (f %in% names(qt)) return(f)
    for (nm in names(qt)) {
      if (identical(.to_camel_case(nm), f)) return(nm)
    }
  }
  f
}

#' Return declared QML measurement types (e.g. `c("scale", "ordinal")`) captured for `field`.
#' Records a Salsa Mode B read on `field` when `opts` is a `jasp_options` object.
#' @export
jasp_qml_types <- function(opts, field) {
  if (is.null(opts) || is.null(field) || length(field) == 0L) return(character(0))
  canon <- .resolve_opt_field_name(opts, field)
  if (!nzchar(canon)) return(character(0))
  if (inherits(opts, "jasp_options")) {
    .record_option_read(canon)
  }
  qt <- attr(opts, "qml_types")
  if (!is.null(qt)) {
    hit <- qt[[canon]]
    if (is.null(hit)) hit <- qt[[as.character(field)[1L]]]
    if (!is.null(hit)) return(as.character(hit))
  }
  # Fallback for plain raw lists
  if (!inherits(opts, "jasp_options") && is.list(opts)) {
    f_str <- as.character(field)[1L]
    for (cand in unique(c(canon, f_str, .to_camel_case(canon)))) {
      dotted <- paste0(cand, ".types")
      if (!is.null(opts[[dotted]])) return(.normalize_qml_types_vec(opts[[dotted]]))
      node <- opts[[cand]]
      if (is.list(node) && !is.null(node[["types"]])) {
        return(.normalize_qml_types_vec(node[["types"]]))
      }
    }
  }
  character(0)
}

#' Return the first declared QML measurement type captured for `field`, or `NULL` (or `default`).
#' Records a Salsa Mode B read on `field` when `opts` is a `jasp_options` object.
#' @export
jasp_qml_type <- function(opts, field, default = NULL) {
  types <- jasp_qml_types(opts, field)
  if (length(types) >= 1L && !is.na(types[1L]) && nzchar(types[1L])) {
    return(types[1L])
  }
  default
}

#' Return a named character vector mapping variable tokens in `opts[[field]]` to their
#' declared QML measurement types (e.g. `c(A = "nominal", B = "scale")`).
#' Records a Salsa Mode B read on `field` when `opts` is a `jasp_options` object.
#' @export
jasp_qml_type_map <- function(opts, field) {
  types <- jasp_qml_types(opts, field)
  if (length(types) == 0L) return(stats::setNames(character(0), character(0)))
  canon <- .resolve_opt_field_name(opts, field)
  raw_opts <- unclass(opts)
  val <- .subset2(raw_opts, canon)
  if (is.null(val) && !identical(canon, as.character(field)[1L])) {
    val <- .subset2(raw_opts, as.character(field)[1L])
  }
  if (is.null(val)) return(stats::setNames(character(0), character(0)))
  val <- jasp_unwrap_qml(val)
  vars <- if (is.character(val)) {
    val[!is.na(val) & nzchar(val)]
  } else if (is.list(val)) {
    vv <- as.character(unlist(val, use.names = FALSE))
    vv[!is.na(vv) & nzchar(vv)]
  } else {
    character(0)
  }
  n <- min(length(vars), length(types))
  if (n == 0L) return(stats::setNames(character(0), character(0)))
  v_sub <- vars[seq_len(n)]
  t_sub <- types[seq_len(n)]
  keep <- !is.na(v_sub) & nzchar(v_sub) & !is.na(t_sub) & nzchar(t_sub)
  if (!any(keep)) return(stats::setNames(character(0), character(0)))
  stats::setNames(t_sub[keep], v_sub[keep])
}

#' Return all accepted QML/R field names and aliases for a `jasp_options_schema` (used by `jasp_check`),
#' recursively descending into nested `opt_list(item_schema = ...)` schemas.
#' @export
options_accepted_names <- function(schema) {
  if (is.null(schema) || !inherits(schema, "jasp_options_schema")) return(character(0))
  acc <- character(0)
  for (fname in names(schema$fields)) {
    f <- schema$fields[[fname]]
    acc <- c(acc, fname, .to_camel_case(fname))
    if (!is.null(f$alias)) acc <- c(acc, as.character(f$alias))
    if (!is.null(f$item_schema) && inherits(f$item_schema, "jasp_options_schema")) {
      acc <- c(acc, options_accepted_names(f$item_schema))
    }
  }
  unique(acc[nzchar(acc)])
}

# ── Salsa-style dynamic read-tracking S3 hooks on `jasp_options` ──────────────

#' @export
`$.jasp_options` <- function(x, name) {
  .record_option_read(name)
  .subset2(x, name)
}

#' @export
`[[.jasp_options` <- function(x, i, ...) {
  if (is.character(i) && length(i) == 1L) {
    .record_option_read(i)
  } else {
    .record_option_read_all()
  }
  .subset2(x, i)
}

#' @export
`[.jasp_options` <- function(x, i, ...) {
  if (is.character(i)) {
    for (nm in i) .record_option_read(nm)
  } else {
    .record_option_read_all()
  }
  NextMethod("[")
}

#' @export
as.list.jasp_options <- function(x, ...) {
  .record_option_read_all()
  res <- unclass(x)
  attr(res, "qml_types") <- NULL
  res
}

#' @export
names.jasp_options <- function(x) {
  .record_option_read_all()
  base::names(unclass(x))
}
