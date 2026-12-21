# ============================================================================
# MIRRORED FORMULA MATH EVALUATOR — KEEP ALL 3 IMPLEMENTATIONS IN SYNC!
# ----------------------------------------------------------------------------
# NOTE TO DEVELOPERS AND AI AGENTS:
# This safe numeric formula evaluator is intentionally mirrored across THREE
# stacks so QML FormulaField validation, Python NG modules, and R NG modules
# accept the exact same grammar, precedence, constants, functions, and limits:
#
#   1. C++ (Desktop QML): QMLComponents/utilities/mathexprevaluator.cpp
#   2. Python (jasp-sdk): python/packages/jasp-sdk/src/jasp/formula.py
#   3. R      (jaspNg):   r/packages/jaspNg/R/formula.R
#
# Any change to supported operators, constants, functions, arity, c(...)
# handling, NaN/Inf rules, or DoS limits (max length 512, max depth 32,
# max vector/arg count 64) MUST be applied identically to all three files
# and their corresponding unit tests.
# ============================================================================

.FORMULA_MAX_LEN   <- 512L
.FORMULA_MAX_DEPTH <- 32L
.FORMULA_MAX_VEC   <- 64L
.FORMULA_PI        <- 3.141592653589793238462643383279502884
.FORMULA_E         <- 2.718281828459045235360287471352662498

.formula_round_half_away <- function(x) {
  if (!is.finite(x)) return(x)
  if (x >= 0.0) floor(x + 0.5) else ceiling(x - 0.5)
}

.formula_eval_round <- function(x, digits) {
  if (!is.finite(digits)) return(NaN)
  if (!is.finite(x)) return(x)
  d <- trunc(digits)
  if (d == 0.0) return(.formula_round_half_away(x))
  if (d > 300.0) return(x)
  if (d < -300.0) return(0.0)
  scale <- 10.0^d
  .formula_round_half_away(x * scale) / scale
}

.formula_eval_choose <- function(n, k_raw) {
  if (!is.finite(n) || !is.finite(k_raw)) return(NaN)
  k <- .formula_round_half_away(k_raw)
  if (k < 0.0) return(0.0)
  if (k == 0.0) return(1.0)

  n_non_neg_int <- (n >= 0.0 && floor(n) == n)
  if (n_non_neg_int && k > n) return(0.0)

  eff_k <- if (n_non_neg_int) min(k, n - k) else k
  if (eff_k <= 1000.0) {
    res <- 1.0
    steps <- as.integer(eff_k)
    for (i in seq_len(steps)) {
      res <- res * (n - as.double(steps - i)) / as.double(i)
    }
    return(if (n_non_neg_int) .formula_round_half_away(res) else res)
  }

  if (n_non_neg_int) {
    return(.formula_round_half_away(exp(lgamma(n + 1.0) - lgamma(k + 1.0) - lgamma(n - k + 1.0))))
  }
  NaN
}

.formula_tokenize <- function(expr) {
  if (!is.character(expr) || length(expr) != 1L || is.na(expr)) {
    jasp_validation_error("Expression must be a single string.")
  }
  if (nchar(expr, type = "chars") > .FORMULA_MAX_LEN) {
    jasp_validation_error("Expression exceeds maximum length.")
  }
  codes <- utf8ToInt(expr)
  if (any(codes > 127L)) {
    jasp_validation_error("Unsupported non-ASCII character in expression.")
  }

  n <- length(codes)
  chars <- if (n > 0L) strsplit(expr, "", fixed = TRUE)[[1L]] else character(0)
  kinds <- character(0)
  nums  <- numeric(0)
  texts <- character(0)

  push_tok <- function(kind, num = 0.0, txt = "") {
    kinds <<- c(kinds, kind)
    nums  <<- c(nums, num)
    texts <<- c(texts, txt)
  }

  is_space <- function(c) c == 32L || c == 9L || c == 10L || c == 13L
  is_digit <- function(c) c >= 48L && c <= 57L
  is_alpha <- function(c) (c >= 65L && c <= 90L) || (c >= 97L && c <= 122L)
  is_ident <- function(c) is_alpha(c) || is_digit(c) || c == 95L

  i <- 1L
  while (i <= n) {
    c <- codes[i]
    if (is_space(c)) {
      i <- i + 1L
      next
    }

    if (is_digit(c) || (c == 46L && i < n && is_digit(codes[i + 1L]))) {
      start <- i
      while (i <= n && is_digit(codes[i])) i <- i + 1L
      if (i <= n && codes[i] == 46L) {
        i <- i + 1L
        while (i <= n && is_digit(codes[i])) i <- i + 1L
      }
      if (i <= n && (codes[i] == 101L || codes[i] == 69L)) {
        i <- i + 1L
        if (i <= n && (codes[i] == 43L || codes[i] == 45L)) i <- i + 1L
        exp_start <- i
        while (i <= n && is_digit(codes[i])) i <- i + 1L
        if (i == exp_start) {
          jasp_validation_error("Malformed exponent in number literal.")
        }
      }
      if (i <= n && (is_ident(codes[i]) || codes[i] == 46L)) {
        jasp_validation_error("Invalid number literal.")
      }
      lit <- paste0(chars[start:(i - 1L)], collapse = "")
      val <- suppressWarnings(as.numeric(lit))
      if (is.na(val) || is.nan(val)) {
        jasp_validation_error("Invalid number literal.")
      }
      push_tok("NUMBER", num = val)
      next
    }

    if (is_alpha(c)) {
      start <- i
      while (i <= n && is_ident(codes[i])) i <- i + 1L
      push_tok("IDENT", txt = paste0(chars[start:(i - 1L)], collapse = ""))
      next
    }

    if (c == 43L) {
      push_tok("PLUS"); i <- i + 1L
    } else if (c == 45L) {
      push_tok("MINUS"); i <- i + 1L
    } else if (c == 42L) {
      if (i < n && codes[i + 1L] == 42L) {
        push_tok("CARET"); i <- i + 2L
      } else {
        push_tok("STAR"); i <- i + 1L
      }
    } else if (c == 47L) {
      push_tok("SLASH"); i <- i + 1L
    } else if (c == 94L) {
      push_tok("CARET"); i <- i + 1L
    } else if (c == 40L) {
      push_tok("LPAREN"); i <- i + 1L
    } else if (c == 41L) {
      push_tok("RPAREN"); i <- i + 1L
    } else if (c == 44L) {
      push_tok("COMMA"); i <- i + 1L
    } else {
      jasp_validation_error("Unsupported character in expression.")
    }
  }

  push_tok("END")
  list(kinds = kinds, nums = nums, texts = texts, n = length(kinds))
}

.formula_eval_function <- function(name, args) {
  req <- function(expected) {
    if (length(args) != expected) {
      jasp_validation_error(sprintf("Invalid argument count for function '%s'.", name))
    }
  }

  if (name == "abs") {
    req(1L); return(abs(args[1L]))
  }
  if (name == "sqrt") {
    req(1L); return(suppressWarnings(sqrt(args[1L])))
  }
  if (name == "exp") {
    req(1L); return(exp(args[1L]))
  }
  if (name == "expm1") {
    req(1L); return(expm1(args[1L]))
  }
  if (name == "log") {
    if (length(args) == 1L) return(suppressWarnings(log(args[1L])))
    if (length(args) == 2L) return(suppressWarnings(log(args[1L]) / log(args[2L])))
    jasp_validation_error("Function 'log' expects 1 or 2 arguments.")
  }
  if (name == "log10") {
    req(1L); return(suppressWarnings(log10(args[1L])))
  }
  if (name == "log2") {
    req(1L); return(suppressWarnings(log2(args[1L])))
  }
  if (name == "log1p") {
    req(1L); return(suppressWarnings(log1p(args[1L])))
  }
  if (name == "sin") {
    req(1L); return(suppressWarnings(sin(args[1L])))
  }
  if (name == "cos") {
    req(1L); return(suppressWarnings(cos(args[1L])))
  }
  if (name == "tan") {
    req(1L); return(suppressWarnings(tan(args[1L])))
  }
  if (name == "asin") {
    req(1L); return(suppressWarnings(asin(args[1L])))
  }
  if (name == "acos") {
    req(1L); return(suppressWarnings(acos(args[1L])))
  }
  if (name == "atan") {
    req(1L); return(atan(args[1L]))
  }
  if (name == "atan2") {
    req(2L); return(atan2(args[1L], args[2L]))
  }
  if (name == "sinh") {
    req(1L); return(sinh(args[1L]))
  }
  if (name == "cosh") {
    req(1L); return(cosh(args[1L]))
  }
  if (name == "tanh") {
    req(1L); return(tanh(args[1L]))
  }
  if (name == "floor") {
    req(1L); return(floor(args[1L]))
  }
  if (name == "ceiling" || name == "ceil") {
    req(1L); return(ceiling(args[1L]))
  }
  if (name == "trunc") {
    req(1L); return(trunc(args[1L]))
  }
  if (name == "round") {
    if (length(args) == 1L) return(.formula_round_half_away(args[1L]))
    if (length(args) == 2L) return(.formula_eval_round(args[1L], args[2L]))
    jasp_validation_error("Function 'round' expects 1 or 2 arguments.")
  }
  if (name == "sign") {
    req(1L)
    x <- args[1L]
    return(if (x > 0.0) 1.0 else if (x < 0.0) -1.0 else 0.0)
  }
  if (name == "gamma") {
    req(1L)
    x <- args[1L]
    if (is.finite(x) && x <= 0.0 && floor(x) == x) return(NaN)
    return(suppressWarnings(gamma(x)))
  }
  if (name == "lgamma") {
    req(1L); return(suppressWarnings(lgamma(args[1L])))
  }
  if (name == "factorial") {
    req(1L)
    x <- args[1L]
    if (is.finite(x) && x < 0.0 && floor(x) == x) return(NaN)
    v <- suppressWarnings(gamma(x + 1.0))
    if (is.finite(x) && x >= 0.0 && x <= 22.0 && floor(x) == x) {
      v <- .formula_round_half_away(v)
    }
    return(v)
  }
  if (name == "choose") {
    req(2L); return(.formula_eval_choose(args[1L], args[2L]))
  }
  if (name == "min") {
    if (length(args) < 1L) jasp_validation_error("Function 'min' expects at least 1 argument.")
    return(min(args))
  }
  if (name == "max") {
    if (length(args) < 1L) jasp_validation_error("Function 'max' expects at least 1 argument.")
    return(max(args))
  }

  jasp_validation_error(sprintf("Unknown function '%s'.", name))
}

#' Safely evaluate a numeric formula expression without `eval()` or `parse()`.
#'
#' Mirrors C++ `MathExpr::evaluate()` and Python `jasp.eval_formula()`.
#' Returns a numeric vector (length 1 for scalar expressions, length N for
#' top-level `c(...)`). Raises `jasp_validation_error` on invalid syntax,
#' unknown symbols, `NaN`, or exceeded limits.
#' @export
jasp_eval_formula <- function(expression) {
  toks <- .formula_tokenize(expression)
  pos <- 1L

  peek_kind <- function() toks$kinds[pos]
  peek_text <- function() toks$texts[pos]
  peek_num  <- function() toks$nums[pos]
  peek_kind_at <- function(offset) {
    idx <- pos + offset
    if (idx <= toks$n) toks$kinds[idx] else "END"
  }
  advance <- function() {
    old <- pos
    if (pos < toks$n) pos <<- pos + 1L
    old
  }

  parse_expr <- function(depth) {
    if (depth > .FORMULA_MAX_DEPTH) {
      jasp_validation_error("Expression nesting exceeds maximum depth.")
    }
    lhs <- parse_term(depth)
    while (peek_kind() == "PLUS" || peek_kind() == "MINUS") {
      op <- toks$kinds[advance()]
      rhs <- parse_term(depth)
      lhs <- if (op == "PLUS") lhs + rhs else lhs - rhs
    }
    lhs
  }

  parse_term <- function(depth) {
    if (depth > .FORMULA_MAX_DEPTH) {
      jasp_validation_error("Expression nesting exceeds maximum depth.")
    }
    lhs <- parse_unary(depth)
    while (peek_kind() == "STAR" || peek_kind() == "SLASH") {
      op <- toks$kinds[advance()]
      rhs <- parse_unary(depth)
      lhs <- if (op == "STAR") lhs * rhs else lhs / rhs
    }
    lhs
  }

  parse_unary <- function(depth) {
    if (depth > .FORMULA_MAX_DEPTH) {
      jasp_validation_error("Expression nesting exceeds maximum depth.")
    }
    if (peek_kind() == "PLUS") {
      advance()
      return(parse_unary(depth + 1L))
    }
    if (peek_kind() == "MINUS") {
      advance()
      return(-parse_unary(depth + 1L))
    }
    parse_power(depth)
  }

  parse_power <- function(depth) {
    if (depth > .FORMULA_MAX_DEPTH) {
      jasp_validation_error("Expression nesting exceeds maximum depth.")
    }
    base <- parse_primary(depth)
    if (peek_kind() == "CARET") {
      advance()
      exp_val <- parse_unary(depth + 1L)
      return(suppressWarnings(base^exp_val))
    }
    base
  }

  parse_primary <- function(depth) {
    if (depth > .FORMULA_MAX_DEPTH) {
      jasp_validation_error("Expression nesting exceeds maximum depth.")
    }
    k <- peek_kind()
    if (k == "NUMBER") {
      return(toks$nums[advance()])
    }
    if (k == "LPAREN") {
      advance()
      inner <- parse_expr(depth + 1L)
      if (peek_kind() != "RPAREN") {
        jasp_validation_error("Missing closing parenthesis ')'.")
      }
      advance()
      return(inner)
    }
    if (k == "IDENT") {
      ident <- toks$texts[advance()]
      if (peek_kind() == "LPAREN") {
        advance()
        if (peek_kind() == "RPAREN") {
          jasp_validation_error(sprintf("Function '%s' requires at least 1 argument.", ident))
        }
        args <- numeric(0)
        repeat {
          if (length(args) >= .FORMULA_MAX_VEC) {
            jasp_validation_error("Too many function arguments.")
          }
          av <- parse_expr(depth + 1L)
          if (is.na(av) || is.nan(av)) {
            jasp_validation_error("Function argument evaluated to NaN.")
          }
          args <- c(args, av)
          if (peek_kind() == "COMMA") {
            advance()
            next
          }
          if (peek_kind() == "RPAREN") {
            advance()
            break
          }
          jasp_validation_error("Expected ',' or ')' in function call.")
        }
        return(.formula_eval_function(ident, args))
      }

      if (ident == "pi") return(.FORMULA_PI)
      if (ident == "e") return(.FORMULA_E)
      if (ident == "Inf") return(Inf)
      jasp_validation_error(sprintf("Unknown identifier '%s'.", ident))
    }

    jasp_validation_error("Unexpected token in expression.")
  }

  if (peek_kind() == "END") {
    jasp_validation_error("Expression is empty.")
  }

  values <- numeric(0)
  if (peek_kind() == "IDENT" && peek_text() == "c" && peek_kind_at(1L) == "LPAREN") {
    advance() # 'c'
    advance() # '('
    if (peek_kind() == "RPAREN") {
      jasp_validation_error("Empty vector c() is not allowed.")
    }
    repeat {
      if (length(values) >= .FORMULA_MAX_VEC) {
        jasp_validation_error("Vector exceeds maximum allowed length.")
      }
      v <- parse_expr(0L)
      if (is.na(v) || is.nan(v)) {
        jasp_validation_error("Expression evaluated to NaN.")
      }
      values <- c(values, v)
      if (peek_kind() == "COMMA") {
        advance()
        next
      }
      if (peek_kind() == "RPAREN") {
        advance()
        break
      }
      jasp_validation_error("Expected ',' or ')' in vector expression.")
    }
  } else {
    v <- parse_expr(0L)
    if (is.na(v) || is.nan(v)) {
      jasp_validation_error("Expression evaluated to NaN.")
    }
    values <- c(v)
  }

  if (peek_kind() != "END") {
    jasp_validation_error("Unexpected trailing tokens in expression.")
  }

  as.numeric(values)
}

#' Safely parse a numeric or QML FormulaField option value into a scalar double.
#' @export
jasp_parse_formula_num <- function(val, default = NA_real_, name = "value", allow_inf = FALSE) {
  if (is.null(val)) return(default)
  if (is.list(val)) {
    if (!is.null(val$value)) val <- val$value
    else if (length(val) > 0L) val <- val[[1L]]
    else return(default)
  }
  if (is.logical(val)) {
    jasp_validation_error(sprintf("Invalid numeric value for '%s'.", name))
  }
  if (is.numeric(val)) {
    v <- as.numeric(val)[1L]
    if (is.na(v) || is.nan(v) || (!isTRUE(allow_inf) && !is.finite(v))) {
      jasp_validation_error(sprintf("Invalid numeric value for '%s'.", name))
    }
    return(v)
  }

  s <- trimws(as.character(val)[1L])
  if (is.na(s) || !nzchar(s)) return(default)

  vals <- tryCatch(
    jasp_eval_formula(s),
    error = function(e) {
      jasp_validation_error(sprintf("Invalid expression for '%s': '%s'", name, s))
    }
  )
  if (length(vals) != 1L) {
    jasp_validation_error(sprintf("Expression for '%s' must evaluate to a single number: '%s'", name, s))
  }
  res <- vals[1L]
  if (is.na(res) || is.nan(res) || (!isTRUE(allow_inf) && !is.finite(res))) {
    jasp_validation_error(sprintf("Expression for '%s' must evaluate to a finite number: '%s'", name, s))
  }
  as.numeric(res)
}

#' Extract raw trimmed formula string for table footnotes, falling back to `format(parsed_num)`.
#' @export
jasp_raw_formula_str <- function(val, parsed_num) {
  if (is.list(val) && !is.null(val$value)) val <- val$value
  if (is.character(val) && length(val) >= 1L && !is.na(val[1L]) && nzchar(trimws(val[1L]))) {
    return(trimws(val[1L]))
  }
  format(parsed_num)
}
