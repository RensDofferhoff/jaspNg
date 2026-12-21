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

#' Raise a structured validation error mapped to terminal `status = "validationError"`.
#' @export
jasp_validation_error <- function(message) {
  msg <- if (is.null(message) || length(message) == 0L) "" else paste(as.character(message), collapse = " ")
  if (is.na(msg) || !nzchar(trimws(msg))) msg <- "Invalid option value."
  stop(structure(
    list(message = msg),
    class = c("jasp_validation_error", "error", "condition")
  ))
}

.make_opt_field <- function(kind, default = NULL, required = FALSE, alias = NULL,
                            min = NULL, max = NULL, choices = NULL, item_schema = NULL,
                            allow_inf = FALSE) {
  structure(
    list(
      kind        = kind,
      default     = default,
      required    = isTRUE(required),
      alias       = alias,
      min         = min,
      max         = max,
      choices     = choices,
      item_schema = item_schema,
      allow_inf   = isTRUE(allow_inf)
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
opt_var <- function(default = NULL, required = FALSE, alias = NULL) {
  .make_opt_field("var", default = default, required = required, alias = alias)
}

#' @export
opt_vars <- function(default = character(0), required = FALSE, alias = NULL) {
  .make_opt_field("vars", default = as.character(default), required = required, alias = alias)
}

#' @export
opt_list <- function(default = list(), required = FALSE, alias = NULL, item_schema = NULL) {
  .make_opt_field("list", default = default, required = required, alias = alias, item_schema = item_schema)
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

.is_qml_wrapper <- function(val) {
  if (!is.list(val) || is.data.frame(val)) return(FALSE)
  nms <- names(val)
  if (is.null(nms) || length(nms) == 0L) return(FALSE)
  ("value" %in% nms) &&
    any(c("types", "optionKey") %in% nms) &&
    all(nms %in% c("value", "types", "optionKey"))
}

.unwrap_qml <- function(val) {
  if (.is_qml_wrapper(val)) return(val$value)
  val
}

.unwrap_qml_deep <- function(val) {
  val <- .unwrap_qml(val)
  if (!is.list(val) || is.data.frame(val)) return(val)
  nms <- names(val)
  out <- lapply(val, .unwrap_qml_deep)
  if (!is.null(nms)) names(out) <- nms
  out
}

.coerce_opt_value <- function(name, field, raw) {
  raw <- .unwrap_qml(raw)
  if (is.null(raw)) {
    if (isTRUE(field$required) && is.null(field$default)) {
      jasp_validation_error(sprintf("Required option '%s' is missing.", name))
    }
    return(field$default)
  }

  kind <- field$kind
  if (kind == "vars") {
    if (is.list(raw)) {
      if (length(raw) == 0L) return(character(0))
      vals <- unlist(lapply(raw, function(el) {
        u <- .unwrap_qml(el)
        if (is.character(u)) u
        else if (is.list(u) && !is.null(u$value)) as.character(u$value)
        else if (is.null(u)) character(0)
        else as.character(u)
      }), use.names = FALSE)
      vals <- as.character(vals)
      return(vals[!is.na(vals) & nzchar(vals)])
    }
    vals <- as.character(raw)
    return(vals[!is.na(vals) & nzchar(vals)])
  }

  if (kind == "var") {
    if (is.list(raw)) {
      if (length(raw) == 0L) return(field$default)
      el <- .unwrap_qml(raw[[1L]])
      if (is.list(el) && !is.null(el$value)) raw <- el$value
      else raw <- unlist(el, use.names = FALSE)
    }
    if (length(raw) == 0L) return(field$default)
    val <- as.character(raw)[1L]
    if (is.na(val) || !nzchar(val)) return(field$default)
    return(val)
  }

  if (kind == "string") {
    if (is.list(raw)) raw <- unlist(raw, use.names = FALSE)
    if (length(raw) == 0L) return("")
    val <- as.character(raw)[1L]
    if (is.na(val)) val <- ""
    return(val)
  }

  if (kind == "bool") {
    if (is.list(raw)) raw <- unlist(raw, use.names = FALSE)
    if (length(raw) == 0L) return(isTRUE(field$default))
    v <- raw[1L]
    if (is.logical(v) && !is.na(v)) return(isTRUE(v))
    if (is.numeric(v) && !is.na(v)) return(v != 0)
    if (is.character(v)) return(tolower(trimws(v)) %in% c("true", "1", "yes"))
    jasp_validation_error(sprintf("Option '%s' must be a boolean.", name))
  }

  if (kind == "number") {
    if (is.list(raw)) raw <- unlist(raw, use.names = FALSE)
    if (length(raw) == 0L) return(field$default)
    v <- suppressWarnings(as.numeric(raw[1L]))
    if (is.na(v)) jasp_validation_error(sprintf("Option '%s' must be numeric.", name))
    if (!is.null(field$min) && v < field$min) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be >= %g.", name, v, field$min))
    }
    if (!is.null(field$max) && v > field$max) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be <= %g.", name, v, field$max))
    }
    return(v)
  }

  if (kind == "formula") {
    v <- jasp_parse_formula_num(raw, default = field$default, name = name, allow_inf = isTRUE(field$allow_inf))
    if (is.na(v)) jasp_validation_error(sprintf("Option '%s' must evaluate to a number.", name))
    if (!is.null(field$min) && v < field$min) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be >= %g.", name, v, field$min))
    }
    if (!is.null(field$max) && v > field$max) {
      jasp_validation_error(sprintf("Option '%s' (%g) must be <= %g.", name, v, field$max))
    }
    return(v)
  }

  if (kind == "int") {
    if (is.list(raw)) raw <- unlist(raw, use.names = FALSE)
    if (length(raw) == 0L) return(field$default)
    v <- suppressWarnings(as.numeric(raw[1L]))
    if (is.na(v) || !is.finite(v) || v != trunc(v)) {
      jasp_validation_error(sprintf("Option '%s' must be an integer.", name))
    }
    iv <- as.integer(v)
    if (!is.null(field$min) && iv < field$min) {
      jasp_validation_error(sprintf("Option '%s' (%d) must be >= %d.", name, iv, field$min))
    }
    if (!is.null(field$max) && iv > field$max) {
      jasp_validation_error(sprintf("Option '%s' (%d) must be <= %d.", name, iv, field$max))
    }
    return(iv)
  }

  if (kind == "enum") {
    if (is.list(raw)) raw <- unlist(raw, use.names = FALSE)
    if (length(raw) == 0L) return(field$default)
    v <- as.character(raw)[1L]
    if (!(v %in% field$choices)) {
      jasp_validation_error(sprintf(
        "Option '%s' has invalid value '%s' (expected one of: %s).",
        name, v, paste(field$choices, collapse = ", ")
      ))
    }
    return(v)
  }

  if (kind == "list") {
    lst <- if (is.list(raw)) .unwrap_qml_deep(raw) else as.list(raw)
    if (!is.null(field$item_schema) && inherits(field$item_schema, "jasp_options_schema")) {
      lst <- lapply(lst, function(el) validate_jasp_options(field$item_schema, el))
    }
    return(lst)
  }

  .unwrap_qml_deep(raw)
}

#' Validate and normalize a raw options list against a `jasp_options_schema`.
#' Returns a `jasp_options` S3 object that supports Salsa read-tracking inside `jasp_step()`.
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

  out <- list()
  for (fname in names(schema$fields)) {
    f <- schema$fields[[fname]]
    camel <- .to_camel_case(fname)
    cand_keys <- unique(c(fname, f$alias, camel))
    cand_keys <- cand_keys[!is.null(cand_keys) & nzchar(cand_keys)]
    found <- FALSE
    raw_val <- NULL
    for (ck in cand_keys) {
      if (ck %in% names(raw)) {
        raw_val <- raw[[ck]]
        found <- TRUE
        break
      }
    }
    if (!found && isTRUE(f$required) && is.null(f$default)) {
      jasp_validation_error(sprintf("Required option '%s' is missing.", fname))
    }
    val <- if (found) .coerce_opt_value(fname, f, raw_val) else f$default
    out[fname] <- list(val)
  }
  # Preserve limit override channels if passed in raw options.
  for (ov_key in c("overrideLimits", "limitOverrides")) {
    if (ov_key %in% names(raw) && !(ov_key %in% names(out))) {
      out[ov_key] <- list(raw[[ov_key]])
    }
  }
  structure(out, class = "jasp_options")
}

#' Return all accepted QML/R field names and aliases for a `jasp_options_schema` (used by `jasp_check`).
#' @export
options_accepted_names <- function(schema) {
  if (is.null(schema) || !inherits(schema, "jasp_options_schema")) return(character(0))
  acc <- character(0)
  for (fname in names(schema$fields)) {
    f <- schema$fields[[fname]]
    acc <- c(acc, fname, .to_camel_case(fname))
    if (!is.null(f$alias)) acc <- c(acc, as.character(f$alias))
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
  unclass(x)
}

#' @export
names.jasp_options <- function(x) {
  .record_option_read_all()
  base::names(unclass(x))
}
