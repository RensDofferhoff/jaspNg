test_that("jasp_backtick wraps names safely, strips embedded backticks, and handles edge cases", {
  expect_identical(jasp_backtick(character(0)), character(0))
  expect_identical(jasp_backtick(NULL), character(0))
  expect_identical(jasp_backtick(""), "")
  expect_identical(jasp_backtick(NA), NA_character_)
  expect_identical(jasp_backtick(NA_character_), NA_character_)

  expect_identical(
    jasp_backtick(c("x", "", NA, "Score (%)", "a`b", "`already`", "```", "Group \u03b1")),
    c("`x`", "", NA_character_, "`Score (%)`", "`ab`", "`already`", "", "`Group \u03b1`")
  )

  tok <- "jasp_enc_hex_53636f726520282529_end"
  expect_identical(jasp_backtick(tok), paste0("`", tok, "`"))
})

test_that("jasp_alias_map builds deterministic bidirectional maps and validates prefix", {
  tok_score <- "jasp_enc_hex_53636f726520282529_end"
  tok_greek <- "jasp_enc_hex_ce91202b20ce92_end"
  cols <- c(tok_score, "Age", tok_score, "", NA_character_, tok_greek)

  amap <- jasp_alias_map(cols)
  expect_named(amap, c("to_safe", "to_orig", "cols"))
  expect_identical(amap$cols, c(tok_score, "Age", tok_greek))
  expect_identical(unname(amap$to_safe), c("v1", "v2", "v3"))
  expect_identical(names(amap$to_safe), c(tok_score, "Age", tok_greek))
  expect_identical(unname(amap$to_orig), c(tok_score, "Age", tok_greek))
  expect_identical(names(amap$to_orig), c("v1", "v2", "v3"))

  # Determinism
  expect_identical(amap, jasp_alias_map(cols))

  # Empty / NULL inputs
  empty_map <- jasp_alias_map(character(0))
  expect_identical(empty_map$cols, character(0))
  expect_length(empty_map$to_safe, 0L)
  expect_length(empty_map$to_orig, 0L)
  expect_identical(jasp_alias_map(NULL), empty_map)
  expect_identical(jasp_alias_map(c("", NA)), empty_map)

  # Valid custom prefixes (ASCII letters, dots followed by letter/underscore)
  expect_identical(unname(jasp_alias_map(c("a", "b"), prefix = "col_")$to_safe), c("col_1", "col_2"))
  expect_identical(unname(jasp_alias_map(c("a", "b"), prefix = ".v")$to_safe), c(".v1", ".v2"))
  expect_identical(unname(jasp_alias_map(c("a", "b"), prefix = "._x")$to_safe), c("._x1", "._x2"))
  expect_identical(unname(jasp_alias_map(c("a", "b"), prefix = "x.y")$to_safe), c("x.y1", "x.y2"))

  # Invalid prefixes must error
  bad_prefixes <- list("", NA_character_, NULL, 123, c("v", "w"), "1v", "_v", ".", "..", "v-1", "v 1", "v$1", "v\u00e9")
  for (bp in bad_prefixes) {
    expect_error(jasp_alias_map(c("a", "b"), prefix = bp))
  }
})

test_that("jasp_rename_to_safe renames mapped columns and preserves unmapped columns & attributes", {
  tok1 <- "jasp_enc_hex_53636f726520282529_end"
  tok2 <- "jasp_enc_hex_47726f75702041_end"
  df <- data.frame(
    a = c(1.0, 2.0, 3.0),
    b = factor(c("High", "Low", "Med"), levels = c("High", "Med", "Low")),
    `__row_id` = 0:2,
    check.names = FALSE
  )
  names(df)[1:2] <- c(tok1, tok2)
  rownames(df) <- c("r1", "r2", "r3")

  amap <- jasp_alias_map(c(tok1, tok2, "not_in_df"))
  safe_df <- jasp_rename_to_safe(df, amap)

  expect_s3_class(safe_df, "data.frame")
  expect_identical(names(safe_df), c("v1", "v2", "__row_id"))
  expect_identical(rownames(safe_df), c("r1", "r2", "r3"))
  expect_identical(levels(safe_df$v2), c("High", "Med", "Low"))
  expect_identical(safe_df[["__row_id"]], 0:2)

  # NULL or empty map leaves df untouched
  expect_identical(jasp_rename_to_safe(df, NULL), df)
  expect_identical(jasp_rename_to_safe(df, jasp_alias_map(character(0))), df)

  # Non-data.frame rejected
  expect_error(jasp_rename_to_safe(list(a = 1), amap))
})

test_that("jasp_decode_aliases is boundary-safe (v1 vs v10/v11), backreference-safe, and D11-aware", {
  # 12 columns so v1, v10, v11, v12 all exist simultaneously
  cols <- paste0("Col_", seq_len(12L))
  amap <- jasp_alias_map(cols, prefix = "v")

  # Boundary safety: v10/v11 must never be corrupted by v1; v100/av1/v1_foo stay untouched
  txt <- c(
    "v1 + v10 + v11:v2",
    "I(v1^2) + v12",
    "v100 + av1 + v1_foo + _v1",
    "Variable v1. Contrast v1.L vs v10.Q",
    NA_character_,
    ""
  )
  decoded <- jasp_decode_aliases(txt, amap)
  expect_identical(
    decoded,
    c(
      "Col_1 + Col_10 + Col_11:Col_2",
      "I(Col_1^2) + Col_12",
      "v100 + av1 + v1_foo + _v1",
      "Variable Col_1. Contrast Col_1.L vs Col_10.Q",
      NA_character_,
      ""
    )
  )

  # NULL, empty, and NA inputs
  expect_null(jasp_decode_aliases(NULL, amap))
  expect_identical(jasp_decode_aliases(character(0), amap), character(0))
  expect_identical(jasp_decode_aliases(NA, amap), NA_character_)
  expect_identical(jasp_decode_aliases(NA_character_, amap), NA_character_)
  expect_identical(jasp_decode_aliases("v1", NULL), "v1")

  # Backreference & special character safety (\1, \\1, $1, $&, %, Unicode)
  special_disp <- c(
    Col_1  = "Cost ($1 & $&) \\1 \\\\2",
    Col_2  = "Rate (100% \u03b1/\u03b2)",
    Col_10 = "Group [v1] -> \\U$0"
  )
  dec_special <- jasp_decode_aliases(c("v1 + v10", "v2:v1"), amap, data = special_disp)
  expect_identical(
    dec_special,
    c(
      "Cost ($1 & $&) \\1 \\\\2 + Group [v1] -> \\U$0",
      "Rate (100% \u03b1/\u03b2):Cost ($1 & $&) \\1 \\\\2"
    )
  )

  # Single-pass non-cascading substitution: swapping v1 <-> v2 must not double-decode
  swap_map <- jasp_alias_map(c("v2", "v1"), prefix = "v")
  expect_identical(jasp_decode_aliases("v1 + v2", swap_map), "v2 + v1")

  # Dot-prefixed alias map
  dot_map <- jasp_alias_map(c("Alpha", "Beta"), prefix = ".v")
  expect_identical(jasp_decode_aliases(".v1 + .v2 + foo.v1 + ..v1", dot_map), "Alpha + Beta + foo.v1 + ..v1")

  # End-to-end with D11-encoded jasp_dataset & jasp_dataset_view
  td <- tempfile("cran_bridge_d11_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  enc <- jasp_make_encoded_dataset(
    stats::setNames(
      data.frame(
        c(10, 20, 30),
        c(1, 2, 3),
        check.names = FALSE
      ),
      c("Score ($1 \\1)", "Time-Point (\u03bc)")
    ),
    dest_dir = td
  )
  toks <- unname(unlist(enc$display_to_token[c("Score ($1 \\1)", "Time-Point (\u03bc)")]))
  amap_d11 <- jasp_alias_map(toks)
  expect_identical(
    jasp_decode_aliases("v1 ~ v2", amap_d11, data = NULL),
    paste0(toks[1L], " ~ ", toks[2L])
  )
  expect_identical(
    jasp_decode_aliases("v1 ~ v2", amap_d11, data = enc$dataset),
    "Score ($1 \\1) ~ Time-Point (\u03bc)"
  )
  view <- enc$dataset$select(toks)
  expect_identical(
    jasp_decode_aliases("v2:v1", amap_d11, data = view),
    "Time-Point (\u03bc):Score ($1 \\1)"
  )
})

test_that("jasp_safe_formula builds closure-free formulas from opt_terms, lists, and strings", {
  # 1. With opt_terms(include_nuisance = TRUE) and alias_map
  schema <- jasp_options(
    terms_with_nuis = opt_terms(include_nuisance = TRUE),
    terms_plain     = opt_terms(include_nuisance = FALSE)
  )
  opts <- validate_jasp_options(schema, list(
    terms_with_nuis = list(
      list(components = list("A", "B"), isNuisance = FALSE),
      list(components = list("C"), isNuisance = TRUE)
    ),
    terms_plain = list(
      list(components = list("A", "B")),
      list(components = list("C"))
    )
  ))

  amap <- jasp_alias_map(c("Y", "A", "B", "C"))
  f1 <- jasp_safe_formula(lhs = "Y", rhs_terms = opts$terms_with_nuis, alias_map = amap)
  f2 <- jasp_safe_formula(lhs = "Y", rhs_terms = opts$terms_plain, alias_map = amap)
  f3 <- jasp_safe_formula(lhs = "Y", rhs_terms = c("A:B", "C"), alias_map = amap)

  expect_s3_class(f1, "formula")
  expect_identical(environment(f1), baseenv())
  expect_identical(environment(f2), baseenv())
  expect_identical(environment(f3), baseenv())
  expect_identical(deparse(f1), "v1 ~ v2:v3 + v4")
  expect_identical(deparse(f2), "v1 ~ v2:v3 + v4")
  expect_identical(deparse(f3), "v1 ~ v2:v3 + v4")

  # 2. Empty rhs_terms & intercept combinations
  expect_identical(deparse(jasp_safe_formula(lhs = NULL, rhs_terms = character(0), intercept = TRUE)), "~1")
  expect_identical(deparse(jasp_safe_formula(lhs = NULL, rhs_terms = character(0), intercept = FALSE)), "~0")
  expect_identical(deparse(jasp_safe_formula(lhs = "Y", rhs_terms = list(), alias_map = amap, intercept = TRUE)), "v1 ~ 1")
  expect_identical(deparse(jasp_safe_formula(lhs = "Y", rhs_terms = list(), alias_map = amap, intercept = FALSE)), "v1 ~ 0")
  expect_identical(deparse(jasp_safe_formula(lhs = NULL, rhs_terms = c("A", "B"), alias_map = amap, intercept = FALSE)), "~0 + v2 + v3")
  expect_identical(deparse(jasp_safe_formula(lhs = "Y", rhs_terms = c("A", "B"), alias_map = amap, intercept = FALSE)), "v1 ~ 0 + v2 + v3")

  # 3. Non-syntactic column names with spaces/punctuation/Unicode when alias_map = NULL
  df_raw <- stats::setNames(
    data.frame(
      c(10, 12, 15, 19, 21, 25),
      c(1, 2, 3, 4, 5, 6),
      factor(c("A", "B", "A", "B", "A", "B")),
      check.names = FALSE
    ),
    c("Score (%)", "Dose-Level", "Group \u03b1")
  )
  f_raw <- jasp_safe_formula(
    lhs = "Score (%)",
    rhs_terms = list("Dose-Level", c("Dose-Level", "Group \u03b1")),
    alias_map = NULL
  )
  expect_identical(environment(f_raw), baseenv())
  expect_identical(all.vars(f_raw), c("Score (%)", "Dose-Level", "Group \u03b1"))
  fit_raw <- stats::lm(f_raw, data = df_raw)
  expect_s3_class(fit_raw, "lm")

  # 4. Column name literally containing ":" preserved when present in alias_map
  amap_colon <- jasp_alias_map(c("Y", "Ratio 1:2", "Other"))
  f_colon <- jasp_safe_formula("Y", c("Ratio 1:2", "Other"), alias_map = amap_colon)
  expect_identical(deparse(f_colon), "v1 ~ v2 + v3")

  # 5. Multivariate LHS (`cbind(...)`)
  f_mv <- jasp_safe_formula(c("Y", "A"), c("B", "C"), alias_map = amap)
  expect_identical(deparse(f_mv), "cbind(v1, v2) ~ v3 + v4")
  expect_identical(environment(f_mv), baseenv())
})

test_that("jasp_to_numeric coerces all supported types cleanly without factor-code surprises", {
  # Factor with numeric labels + non-numeric label: NEVER returns factor codes 1, 2, 3!
  f <- factor(c("10", "2", "bad"))
  expect_identical(jasp_to_numeric(f), c(10, 2, NA_real_))

  f_ord <- ordered(c(" 1.5 ", "3", NA, "oops"), levels = c("oops", "3", " 1.5 "))
  expect_identical(jasp_to_numeric(f_ord), c(1.5, 3, NA_real_, NA_real_))

  # Character
  expect_identical(
    jasp_to_numeric(c("10", " -2.5 ", "bad", "", NA, "Inf", "-Inf")),
    c(10, -2.5, NA_real_, NA_real_, NA_real_, Inf, -Inf)
  )
  expect_true(is.nan(jasp_to_numeric("NaN")))

  # Numeric, integer, logical
  expect_identical(jasp_to_numeric(c(1.5, NA_real_, Inf)), c(1.5, NA_real_, Inf))
  expect_identical(jasp_to_numeric(c(1L, 2L, NA_integer_)), c(1, 2, NA_real_))
  expect_identical(jasp_to_numeric(c(TRUE, FALSE, NA)), c(1, 0, NA_real_))

  # bit64::integer64 (if installed; arrow imports bit64)
  if (requireNamespace("bit64", quietly = TRUE)) {
    i64 <- bit64::as.integer64(c(10, -5, NA, 9007199254740992))
    out64 <- expect_no_warning(jasp_to_numeric(i64))
    expect_type(out64, "double")
    expect_false(is.object(out64))
    expect_null(attr(out64, "class"))
    expect_equal(out64[1:2], c(10, -5))
    expect_true(is.na(out64[3L]))
    expect_equal(out64[4L], 9007199254740992)
  }

  # Temporal types: difftime, Date, POSIXct, POSIXlt
  dt <- as.difftime(c(10, 25, NA), units = "secs")
  expect_identical(jasp_to_numeric(dt), c(10, 25, NA_real_))

  d <- as.Date(c("1970-01-01", "1970-01-11", NA))
  expect_identical(jasp_to_numeric(d), c(0, 10, NA_real_))

  ct <- as.POSIXct(c(0, 3600, NA), origin = "1970-01-01", tz = "UTC")
  expect_identical(jasp_to_numeric(ct), c(0, 3600, NA_real_))

  lt <- as.POSIXlt(ct, tz = "UTC")
  expect_identical(jasp_to_numeric(lt), c(0, 3600, NA_real_))

  # Empty and NULL
  expect_identical(jasp_to_numeric(NULL), numeric(0))
  expect_identical(jasp_to_numeric(character(0)), numeric(0))
  expect_identical(jasp_to_numeric(factor(character(0))), numeric(0))
})

test_that("jasp_to_factor preserves non-alphabetical level ordering and supports ordered", {
  # Explicit levels preserved verbatim (including non-alphabetical & unobserved levels)
  x_chr <- c("Med", "High", "Low", NA)
  f1 <- jasp_to_factor(x_chr, levels = c("High", "Low", "Med"))
  expect_s3_class(f1, "factor")
  expect_false(is.ordered(f1))
  expect_identical(levels(f1), c("High", "Low", "Med"))
  expect_identical(as.character(f1), x_chr)

  f_ord <- jasp_to_factor(c("Low", "High"), levels = c("Low", "Med", "High"), ordered = TRUE)
  expect_true(is.ordered(f_ord))
  expect_identical(levels(f_ord), c("Low", "Med", "High"))

  # Preserves existing factor ordering when levels = NULL (never sorts alphabetically!)
  src <- factor(c("Low", "High", "Med", NA), levels = c("High", "Med", "Low"))
  stats::contrasts(src) <- stats::contr.sum(3L)
  f_preserved <- jasp_to_factor(src)
  expect_identical(levels(f_preserved), c("High", "Med", "Low"))
  expect_false(is.ordered(f_preserved))
  expect_null(attr(f_preserved, "contrasts"))

  # Ordered coercion from unordered factor preserves non-alphabetical order
  f_promoted <- jasp_to_factor(src, ordered = TRUE)
  expect_true(is.ordered(f_promoted))
  expect_identical(levels(f_promoted), c("High", "Med", "Low"))

  # Numeric vectors follow numeric ascending jasp_factor_levels() order (not "10" < "2")
  f_num <- jasp_to_factor(c(10, 2, 10, NA))
  expect_identical(levels(f_num), c("2", "10"))
  expect_identical(as.character(f_num), c("10", "2", "10", NA))

  # Empty / NULL inputs
  f_empty <- jasp_to_factor(character(0), levels = c("High", "Low", "Med"))
  expect_identical(length(f_empty), 0L)
  expect_identical(levels(f_empty), c("High", "Low", "Med"))
  expect_identical(length(jasp_to_factor(NULL)), 0L)
})

test_that("jasp_with_optional_seed toggles seeding, restores .Random.seed, and preserves caller scope", {
  # set_seed = TRUE: deterministic and restores .Random.seed
  set.seed(101L)
  before <- .Random.seed
  r1 <- jasp_with_optional_seed(TRUE, 42L, stats::rnorm(5))
  after <- .Random.seed
  r2 <- jasp_with_optional_seed(TRUE, 42L, stats::rnorm(5))
  expect_identical(r1, r2)
  expect_identical(before, after)

  # set_seed = FALSE: advances .Random.seed directly
  set.seed(101L)
  before2 <- .Random.seed
  u1 <- jasp_with_optional_seed(FALSE, 42L, stats::rnorm(5))
  after2 <- .Random.seed
  expect_false(identical(before2, after2))
  expect_false(identical(u1, r1))

  # Non-finite / NULL / NA / overflowing seeds fall back cleanly without warnings
  set.seed(101L)
  b3 <- .Random.seed
  expect_no_warning(jasp_with_optional_seed(TRUE, NULL, stats::runif(2)))
  expect_false(identical(b3, .Random.seed))

  for (bad_seed in list(NA, NA_integer_, NA_real_, NaN, Inf, -Inf, "", "abc", 1e20)) {
    set.seed(101L)
    b_cur <- .Random.seed
    val <- expect_no_warning(jasp_with_optional_seed(TRUE, bad_seed, stats::runif(2)))
    expect_length(val, 2L)
    expect_false(identical(b_cur, .Random.seed))
  }

  # Caller-frame lexical scoping (including variables shadowing internal param names)
  run_scoped <- function(flag) {
    k <- 4L
    seed <- 100
    set_seed <- 200
    expr <- 300
    use_seed <- 400
    out <- jasp_with_optional_seed(flag, 77L, {
      local_side_effect <- k + seed + set_seed + expr + use_seed
      stats::rnorm(k) + local_side_effect
    })
    list(out = out, side = local_side_effect)
  }
  s1 <- run_scoped(TRUE)
  s2 <- run_scoped(TRUE)
  expect_identical(s1, s2)
  expect_identical(s1$side, 1004)
  s3 <- run_scoped(FALSE)
  expect_identical(s3$side, 1004)
})

test_that("jasp_strip_model_env recursively strips nested formulas/terms safely with max_depth", {
  make_heavy_env <- function() {
    e <- new.env(parent = globalenv())
    e$payload <- numeric(5000)
    e
  }

  # 1. Backward compatibility with lm() & glm() including I(wt^2) and family closures
  fit_lm <- stats::lm(mpg ~ wt + I(wt^2) + hp, data = datasets::mtcars)
  he_lm <- make_heavy_env()
  environment(fit_lm$terms) <- he_lm
  attr(attr(fit_lm$model, "terms"), ".Environment") <- he_lm

  stripped_lm <- jasp_strip_model_env(fit_lm)
  expect_s3_class(stripped_lm, "lm")
  expect_identical(environment(stripped_lm$terms), baseenv())
  expect_identical(environment(attr(stripped_lm$model, "terms")), baseenv())
  expect_identical(rownames(stripped_lm$model), rownames(fit_lm$model))
  expect_equal(
    stats::predict(stripped_lm, newdata = datasets::mtcars[1:5, ]),
    stats::predict(fit_lm, newdata = datasets::mtcars[1:5, ])
  )
  # Original fit & shared heavy environment must NOT be mutated
  expect_identical(environment(fit_lm$terms), he_lm)
  expect_length(he_lm$payload, 5000L)

  fit_glm <- stats::glm(am ~ wt + hp, data = datasets::mtcars, family = stats::binomial())
  he_glm <- make_heavy_env()
  environment(fit_glm$formula) <- he_glm
  environment(fit_glm$terms) <- he_glm
  attr(attr(fit_glm$model, "terms"), ".Environment") <- he_glm
  fam_env_before <- environment(fit_glm$family$linkinv)

  stripped_glm <- jasp_strip_model_env(fit_glm)
  expect_s3_class(stripped_glm, "glm")
  expect_identical(environment(stripped_glm$formula), baseenv())
  expect_identical(environment(stripped_glm$terms), baseenv())
  expect_identical(environment(attr(stripped_glm$model, "terms")), baseenv())
  # Function closure environments inside family must be preserved!
  expect_identical(environment(stripped_glm$family$linkinv), fam_env_before)
  expect_equal(
    stats::predict(stripped_glm, newdata = datasets::mtcars[1:5, ], type = "response"),
    stats::predict(fit_glm, newdata = datasets::mtcars[1:5, ], type = "response")
  )

  # 2. Nested structures: list of lm fits, shared DAG formulas, call with formula, NULL slots, empty symbol
  he_shared <- make_heavy_env()
  f_shared <- stats::as.formula("y ~ x + z", env = he_shared)
  cl_with_f <- call("lm", formula = f_shared, data = quote(df))
  cl_empty_idx <- quote(df[, 1])

  nested <- list(
    models = list(m1 = fit_lm, empty_slot = NULL),
    f1 = f_shared,
    f2 = f_shared,
    call_f = cl_with_f,
    call_idx = cl_empty_idx,
    empty_sym = quote(expr = ),
    env_ref = he_shared
  )
  stripped_nested <- jasp_strip_model_env(nested)
  expect_identical(environment(stripped_nested$models$m1$terms), baseenv())
  expect_identical(environment(stripped_nested$models$m1$model |> attr("terms")), baseenv())
  expect_null(stripped_nested$models$empty_slot)
  expect_named(stripped_nested$models, c("m1", "empty_slot"))
  expect_identical(environment(stripped_nested$f1), baseenv())
  expect_identical(environment(stripped_nested$f2), baseenv())
  expect_identical(environment(stripped_nested$call_f[[2L]]), baseenv())
  expect_identical(stripped_nested$call_idx, cl_empty_idx)
  expect_true(identical(stripped_nested$empty_sym, quote(expr = )))
  expect_identical(stripped_nested$env_ref, he_shared)

  # Direct empty symbol input
  expect_true(identical(jasp_strip_model_env(quote(expr = )), quote(expr = )))

  # 3. max_depth enforcement
  he_d <- make_heavy_env()
  f_d <- stats::as.formula("y ~ x", env = he_d)
  deep <- list(lvl1 = list(lvl2 = list(lvl3 = f_d)))

  s_d0 <- jasp_strip_model_env(deep, max_depth = 0L)
  expect_identical(environment(s_d0$lvl1$lvl2$lvl3), he_d)

  s_d2 <- jasp_strip_model_env(deep, max_depth = 2L)
  expect_identical(environment(s_d2$lvl1$lvl2$lvl3), he_d)

  s_d3 <- jasp_strip_model_env(deep, max_depth = 3L)
  expect_identical(environment(s_d3$lvl1$lvl2$lvl3), baseenv())

  # Root formula at max_depth = 0L is still stripped
  expect_identical(environment(jasp_strip_model_env(f_d, max_depth = 0L)), baseenv())
})
