# Unit tests for the mirrored formula math evaluator in `jaspNg::jasp_eval_formula()`.
# Mirrors the exact C++ test suite (`Tests/testall.cpp::testMathExprEvaluator`)
# and Python test suite (`python/packages/jasp-sdk/tests/test_formula.py`).

test_that("jasp_eval_formula matches C++ and Python scalar parity", {
  cases <- list(
    list("1/3", 1 / 3),
    list("  .5 + 1.5e2  ", 150.5),
    list("2.5E-2", 0.025),
    list("(1 + 2) * 3 - 4 / 2", 7.0),
    list("1 - 2 - 3", -4.0),
    list("1 / 2 / 2", 0.25),
    list("-2^2", -4.0),
    list("(-2)^2", 4.0),
    list("2^-3", 0.125),
    list("-2^-3", -0.125),
    list("2^3^2", 512.0),
    list("2**3", 8.0),
    list("+3 + -2", 1.0),
    list("0^0", 1.0),
    list("pi", pi),
    list("e", exp(1)),
    list("Inf", Inf),
    list("-Inf", -Inf),
    list("1/0", Inf),
    list("sqrt(2)", sqrt(2)),
    list("log(exp(3))", 3.0),
    list("log(8, 2)", 3.0),
    list("log10(1000)", 3.0),
    list("log2(16)", 4.0),
    list("log1p(0)", 0.0),
    list("expm1(0)", 0.0),
    list("abs(-5.5)", 5.5),
    list("sin(pi / 2)", 1.0),
    list("cos(pi)", -1.0),
    list("tan(0)", 0.0),
    list("asin(1)", pi / 2),
    list("acos(1)", 0.0),
    list("atan(0)", 0.0),
    list("atan2(1, 1)", pi / 4),
    list("sinh(0) + cosh(0) + tanh(0)", 1.0),
    list("floor(2.9)", 2.0),
    list("ceiling(2.1)", 3.0),
    list("ceil(2.1)", 3.0),
    list("trunc(-2.9)", -2.0),
    list("round(3.14159, 2)", 3.14),
    list("round(1234, -2)", 1200.0),
    list("round(2.6)", 3.0),
    list("sign(-7) + sign(0) + sign(4)", 0.0),
    list("gamma(5)", 24.0),
    list("lgamma(5)", lgamma(5)),
    list("factorial(5)", 120.0),
    list("factorial(0)", 1.0),
    list("choose(10, 3)", 120.0),
    list("choose(5, 6)", 0.0),
    list("min(3, 1/2, 2)", 0.5),
    list("max(3, 1/2, 2 + 5)", 7.0),
    list("log(sqrt(abs(sin(cos(tan(exp(0)))))))", log(sqrt(abs(sin(cos(tan(1)))))))
  )

  for (tc in cases) {
    vals <- jasp_eval_formula(tc[[1L]])
    expect_length(vals, 1L)
    if (is.infinite(tc[[2L]])) {
      expect_true(is.infinite(vals[1L]) && sign(vals[1L]) == sign(tc[[2L]]), info = tc[[1L]])
    } else {
      expect_equal(vals[1L], tc[[2L]], tolerance = 1e-12, info = tc[[1L]])
    }
  }
})

test_that("jasp_eval_formula handles top-level c(...) vectors", {
  vals <- jasp_eval_formula("c(1/3, 2/3, sqrt(4))")
  expect_length(vals, 3L)
  expect_equal(vals, c(1 / 3, 2 / 3, 2.0), tolerance = 1e-12)
})

test_that("jasp_eval_formula rejects hostile, invalid, and over-limit inputs", {
  bad <- c(
    "",
    "   ",
    'system("id")',
    "base::system('id')",
    'eval(parse(text="1+1"))',
    '1; system("id")',
    "x <- 1",
    "x = 1",
    'get("pi")',
    '"1"',
    "foo",
    "NaN",
    "NA",
    "0/0",
    "Inf - Inf",
    "sqrt(-1)",
    "log(-1)",
    "(-2)^0.5",
    "gamma(0)",
    "factorial(-1)",
    "sqrt()",
    "sqrt(1, 2)",
    "log(1, 2, 3)",
    "c()",
    "c(1, 2) + 1",
    "1 2",
    "2pi",
    "1.2.3",
    "1e",
    "1e+",
    "(1 + 2",
    "1 + 2)",
    "1 + ",
    "0x10",
    "1L",
    paste0(strrep("(", 40L), "1", strrep(")", 40L)),
    paste0("1", strrep("+1", 300L)),
    paste0("c(", paste(rep("1", 70L), collapse = ","), ")")
  )

  for (expr in bad) {
    expect_error(jasp_eval_formula(expr), class = "jasp_validation_error", info = expr)
  }
})

test_that("jasp_parse_formula_num, jasp_raw_formula_str, and opt_formula work", {
  expect_equal(jasp_parse_formula_num("1/3", 0.5, "testValue"), 1 / 3, tolerance = 1e-12)
  expect_equal(jasp_parse_formula_num(list(value = "sqrt(2)/2", types = list()), 0.5), sqrt(2) / 2, tolerance = 1e-12)
  expect_equal(jasp_parse_formula_num(NULL, 0.5), 0.5)
  expect_equal(jasp_parse_formula_num("", 0.5), 0.5)
  expect_equal(jasp_parse_formula_num(0.25, 0.5), 0.25)
  expect_equal(jasp_parse_formula_num("Inf", allow_inf = TRUE), Inf)
  expect_error(jasp_parse_formula_num("Inf"), class = "jasp_validation_error")
  expect_error(jasp_parse_formula_num("c(1/3, 2/3)"), class = "jasp_validation_error")

  expect_equal(jasp_raw_formula_str(" 1/3 ", 1 / 3), "1/3")
  expect_equal(jasp_raw_formula_str(0.5, 0.5), "0.5")

  schema <- jasp_options(
    prior_width = opt_formula(default = "1/2", min = 0.003, max = 2.0)
  )
  o_def <- validate_jasp_options(schema, list())
  expect_equal(o_def$prior_width, 0.5, tolerance = 1e-12)

  o_expr <- validate_jasp_options(schema, list(priorWidth = "sqrt(2)"))
  expect_equal(o_expr$prior_width, sqrt(2), tolerance = 1e-12)

  expect_error(
    validate_jasp_options(schema, list(priorWidth = "3")),
    class = "jasp_validation_error"
  )
  expect_error(
    validate_jasp_options(schema, list(priorWidth = 'system("id")')),
    class = "jasp_validation_error"
  )
})
