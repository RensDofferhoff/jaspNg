# Comprehensive unit tests for Two-Layer QML Unpacking, Wire Normalization,
# Salsa-tracked QML types, nested ComponentsList item_schema, Layer 2 descriptors
# (opt_ci, opt_proportion, opt_pairs, opt_terms), shared SDK ergonomics
# (jasp_make_footnotes, jasp_format_level, jasp_format_term, jasp_safe_slug_id),
# R/time.R helpers, and recursive jasp_check().

test_that("Layer 1 wire helpers decode $jaspFloat, detect QML envelopes safely, and unwrap scalars", {
  # $jaspFloat sentinels
  expect_true(jasp_is_float_sentinel(list(`$jaspFloat` = "Inf")))
  expect_true(jasp_is_float_sentinel(list(`$jaspFloat` = "-Infinity")))
  expect_true(jasp_is_float_sentinel(list(`$jaspFloat` = "NaN")))
  expect_false(jasp_is_float_sentinel(list(`$jaspFloat` = "Inf", extra = 1)))
  expect_false(jasp_is_float_sentinel(list(value = "Inf")))
  expect_false(jasp_is_float_sentinel("Inf"))
  expect_false(jasp_is_float_sentinel(data.frame(`$jaspFloat` = "Inf", check.names = FALSE)))

  unwrapped_f <- jasp_unwrap_float_sentinels(list(
    pos_inf  = list(`$jaspFloat` = "Inf"),
    plus_inf = list(`$jaspFloat` = "+Inf"),
    inf_word = list(`$jaspFloat` = "Infinity"),
    neg_inf  = list(`$jaspFloat` = "-Inf"),
    neg_word = list(`$jaspFloat` = "-Infinity"),
    nan_val  = list(`$jaspFloat` = "NaN"),
    na_val   = list(`$jaspFloat` = "NA"),
    nested   = list(list(`$jaspFloat` = "-Inf"), 42)
  ))
  expect_true(is.infinite(unwrapped_f$pos_inf) && unwrapped_f$pos_inf > 0)
  expect_true(is.infinite(unwrapped_f$plus_inf) && unwrapped_f$plus_inf > 0)
  expect_true(is.infinite(unwrapped_f$inf_word) && unwrapped_f$inf_word > 0)
  expect_true(is.infinite(unwrapped_f$neg_inf) && unwrapped_f$neg_inf < 0)
  expect_true(is.infinite(unwrapped_f$neg_word) && unwrapped_f$neg_word < 0)
  expect_true(is.nan(unwrapped_f$nan_val))
  expect_true(is.nan(unwrapped_f$na_val))
  expect_equal(unwrapped_f$nested[[1L]], -Inf)
  expect_equal(unwrapped_f$nested[[2L]], 42)

  # jasp_is_qml_envelope: positive cases
  expect_true(jasp_is_qml_envelope(list(value = "x")))
  expect_true(jasp_is_qml_envelope(list(value = "x", types = "scale")))
  expect_true(jasp_is_qml_envelope(list(value = list("a"), types = list("scale"), optionKey = "v")))
  expect_true(jasp_is_qml_envelope(list(value = list("a"), isList = TRUE)))
  expect_true(jasp_is_qml_envelope(list(value = 0.5, raw = "1/2")))
  expect_true(jasp_is_qml_envelope(list(value = "m", model = "lin")))

  # jasp_is_qml_envelope: negative cases (SEM multi-key nodes, user row dicts, data.frame, unnamed)
  sem_node <- list(
    value     = list("a", "b"),
    types     = list("scale", "scale"),
    optionKey = "variable",
    columns   = list("a", "b"),
    extra     = list(`$jaspFloat` = "Inf")
  )
  expect_false(jasp_is_qml_envelope(sem_node))
  expect_false(jasp_is_qml_envelope(list(name = "Mean", value = 1.5)))
  expect_false(jasp_is_qml_envelope(list(value = "a", types = "scale", extra = 1)))
  expect_false(jasp_is_qml_envelope(data.frame(value = 1:3)))
  expect_false(jasp_is_qml_envelope(list("a")))
  expect_false(jasp_is_qml_envelope(list()))

  # jasp_unwrap_qml bounded loop & jasp_unwrap_qml_recursive preserving SEM & user dicts
  nested_env <- list(value = list(value = list(`$jaspFloat` = "Inf"), types = "scale"), optionKey = "k")
  expect_equal(jasp_unwrap_qml(nested_env), Inf)

  rec_sem <- jasp_unwrap_qml_recursive(sem_node)
  expect_true(is.list(rec_sem))
  expect_equal(rec_sem$columns, list("a", "b"))
  expect_equal(rec_sem$extra, Inf)

  rec_user <- jasp_unwrap_qml_recursive(list(list(name = "Mean", value = 1.25)))
  expect_equal(rec_user, list(list(name = "Mean", value = 1.25)))

  # jasp_unwrap_scalar: QML envelopes + ComponentsList 1-element scalar wrappers
  expect_equal(jasp_unwrap_scalar(list("0.5")), "0.5")
  expect_equal(jasp_unwrap_scalar(list(2)), 2)
  expect_null(jasp_unwrap_scalar(list()))
  expect_equal(jasp_unwrap_scalar(list(value = list("0.5"), types = list())), "0.5")
  expect_equal(jasp_unwrap_scalar(list(list(`$jaspFloat` = "-Inf"))), -Inf)
  expect_equal(jasp_unwrap_scalar(list(name = "Mean", value = 1.5)), list(name = "Mean", value = 1.5))
})

test_that("validate_jasp_options captures QML types (inline + dotted sibling) and Salsa Mode B tracks reads", {
  schema <- jasp_options(
    dependent         = opt_var(default = NULL),
    grouping_variable = opt_var(default = NULL, alias = "splitBy"),
    variables         = opt_vars(default = character(0)),
    variables_types   = opt_vars(default = character(0)),
    unrelated_flag    = opt_bool(default = FALSE)
  )

  # 1. Inline {value, types} and auto-populated sibling variables_types
  opts1 <- validate_jasp_options(schema, list(
    dependent = list(value = list("Score"), types = list("scale")),
    variables = list(value = list("A", "", "B"), types = list("nominal", "scale")),
    `splitBy.types` = "ordinal",
    splitBy = "Grp"
  ))
  expect_equal(opts1$dependent, "Score")
  expect_equal(opts1$variables, c("A", "B"))
  expect_equal(opts1$grouping_variable, "Grp")
  expect_equal(opts1$variables_types, c("nominal", "scale"))

  expect_equal(jasp_qml_type(opts1, "dependent"), "scale")
  expect_equal(jasp_qml_types(opts1, "variables"), c("nominal", "scale"))
  expect_equal(jasp_qml_type_map(opts1, "variables"), c(A = "nominal", B = "scale"))
  expect_equal(jasp_qml_type_map(opts1, "dependent"), c(Score = "scale"))
  expect_equal(jasp_qml_type(opts1, "grouping_variable"), "ordinal")
  expect_equal(jasp_qml_type(opts1, "groupingVariable"), "ordinal")
  expect_null(jasp_qml_type(opts1, "unrelated_flag"))
  expect_equal(jasp_qml_type(opts1, "unrelated_flag", default = "scale"), "scale")
  expect_equal(jasp_qml_types(opts1, "unrelated_flag"), character(0))

  # Inline types override dotted sibling if both are present
  opts_override <- validate_jasp_options(schema, list(
    `dependent.types` = "nominal",
    dependent = list(value = "Score", types = "scale")
  ))
  expect_equal(jasp_qml_type(opts_override, "dependent"), "scale")

  # as.list() strips internal qml_types attribute cleanly
  plain <- as.list(opts1)
  expect_null(attr(plain, "qml_types"))

  # 2. Salsa Mode B read tracking via jasp_qml_type / jasp_qml_type_map
  td <- tempfile("jasp_salsa_qmltypes_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  cas <- jasp_local_disk_cas(file.path(td, "cas"))

  calls <- 0L
  type_step <- jasp_step(name = "check_qml_type", cache = "always") %jasp% function(opts) {
    calls <<- calls + 1L
    tmap <- jasp_qml_type_map(opts, "variables")
    paste(paste0(names(tmap), ":", unname(tmap)), collapse = ",")
  }

  an <- jasp_analysis("TypeTrackDemo", options = schema, input_mode = "none") %jasp% function(opts) {
    rep <- jasp_report()
    rep$text("out", type_step(opts))
    rep
  }

  raw_a <- list(
    variables = list(value = list("A", "B"), types = list("scale", "ordinal")),
    unrelatedFlag = FALSE
  )
  r1 <- jasp_run_analysis(an, NULL, raw_a, cache = cas)
  expect_equal(calls, 1L)
  expect_equal(r1$document$nodes[[1L]]$content, "A:scale,B:ordinal")

  # Toggling unrelated_flag -> MUST HIT Salsa cache!
  raw_b <- list(
    variables = list(value = list("A", "B"), types = list("scale", "ordinal")),
    unrelatedFlag = TRUE
  )
  r2 <- jasp_run_analysis(an, NULL, raw_b, cache = cas)
  expect_equal(calls, 1L)
  expect_gte(r2$stats$salsa_hits, 1L)

  # Changing ONLY QML types (same variable names "A", "B"!) -> MUST MISS Salsa cache!
  raw_c <- list(
    variables = list(value = list("A", "B"), types = list("nominal", "scale")),
    unrelatedFlag = TRUE
  )
  r3 <- jasp_run_analysis(an, NULL, raw_c, cache = cas)
  expect_equal(calls, 2L)
  expect_equal(r3$document$nodes[[1L]]$content, "A:nominal,B:scale")
})

test_that("blank-widget fallbacks, default = NULL optional semantics, ComponentsList scalars, and strict opt_var/opt_vars work", {
  schema <- jasp_options(
    var_opt    = opt_var(default = NULL),
    vars_opt   = opt_vars(default = character(0)),
    req_num    = opt_number(default = NULL, required = TRUE),
    opt_num    = opt_number(default = NULL),
    def_num    = opt_number(default = 1.5),
    opt_i      = opt_int(default = NULL),
    def_i      = opt_int(default = 5000L),
    opt_f      = opt_formula(default = NULL),
    def_f      = opt_formula(default = 0.707),
    inf_f      = opt_formula(default = -Inf, allow_inf = TRUE),
    opt_b      = opt_bool(default = NULL),
    def_b      = opt_bool(default = TRUE),
    opt_e      = opt_enum(c("additive", "multiplicative"), default = "additive"),
    opt_e_null = opt_enum(c("a", "b"), default = NULL),
    opt_s      = opt_string(default = "fallback"),
    ci_opt     = opt_ci(default = 0.90),
    ci_null    = opt_ci(default = NULL),
    prop_opt   = opt_proportion(default = 0.5),
    prop_null  = opt_proportion(default = NULL)
  )

  # Blank / cleared QML widgets fall back cleanly to defaults (including NULL!)
  o_blank <- validate_jasp_options(schema, list(
    reqNum   = 2.0,
    optNum   = "",
    defNum   = "   ",
    optI     = list(),
    defI     = "",
    optF     = "",
    defF     = list(),
    infF     = NULL,
    optB     = "",
    defB     = list(),
    optE     = "",
    optENull = list(),
    optS     = list(),
    ciOpt    = "",
    ciNull   = list(),
    propOpt  = "  ",
    propNull = NULL
  ))
  expect_null(o_blank$opt_num)
  expect_equal(o_blank$def_num, 1.5)
  expect_null(o_blank$opt_i)
  expect_identical(o_blank$def_i, 5000L)
  expect_null(o_blank$opt_f)
  expect_equal(o_blank$def_f, 0.707)
  expect_equal(o_blank$inf_f, -Inf)
  expect_null(o_blank$opt_b)
  expect_true(o_blank$def_b)
  expect_equal(o_blank$opt_e, "additive")
  expect_null(o_blank$opt_e_null)
  expect_equal(o_blank$opt_s, "fallback")
  expect_equal(o_blank$ci_opt, 0.90)
  expect_null(o_blank$ci_null)
  expect_equal(o_blank$prop_opt, 0.5)
  expect_null(o_blank$prop_null)

  # Required field with default = NULL raises jasp_validation_error when cleared
  expect_error(validate_jasp_options(schema, list(reqNum = "")), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list(reqNum = list())), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list()), class = "jasp_validation_error")

  # ComponentsList 1-element scalar wrappers + bool strings + $jaspFloat
  o_wrapped <- validate_jasp_options(schema, list(
    reqNum = list(`$jaspFloat` = "Inf"),
    defNum = list("2.5"),
    defI   = list("2500.0"),
    defF   = list("1/sqrt(2)"),
    infF   = list(`$jaspFloat` = "-Inf"),
    optB   = list("on"),
    defB   = list("off"),
    optE   = list("multiplicative"),
    optS   = list("CustomLabel"),
    ciOpt  = list("95%"),
    propOpt = list("75%")
  ))
  expect_equal(o_wrapped$req_num, Inf)
  expect_equal(o_wrapped$def_num, 2.5)
  expect_identical(o_wrapped$def_i, 2500L)
  expect_equal(o_wrapped$def_f, 1 / sqrt(2), tolerance = 1e-12)
  expect_equal(o_wrapped$inf_f, -Inf)
  expect_true(o_wrapped$opt_b)
  expect_false(o_wrapped$def_b)
  expect_equal(o_wrapped$opt_e, "multiplicative")
  expect_equal(o_wrapped$opt_s, "CustomLabel")
  expect_equal(o_wrapped$ci_opt, 0.95)
  expect_equal(o_wrapped$prop_opt, 0.75)

  # All accepted bool strings (true/t/1/yes/y/on and false/f/0/no/n/off)
  for (ts in c("true", "T", "1", "yes", "Y", "on")) {
    expect_true(validate_jasp_options(schema, list(reqNum = 1, optB = ts))$opt_b, info = ts)
  }
  for (fs in c("false", "F", "0", "no", "N", "off")) {
    expect_false(validate_jasp_options(schema, list(reqNum = 1, optB = fs))$opt_b, info = fs)
  }
  expect_error(validate_jasp_options(schema, list(reqNum = 1, optB = "maybe")), class = "jasp_validation_error")

  # Strict opt_var & opt_vars reject non-character non-NULL scalars
  expect_error(validate_jasp_options(schema, list(reqNum = 1, varOpt = 12345)), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list(reqNum = 1, varOpt = TRUE)), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list(reqNum = 1, varOpt = list(12345))), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list(reqNum = 1, varsOpt = 12345)), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list(reqNum = 1, varsOpt = TRUE)), class = "jasp_validation_error")
  expect_error(validate_jasp_options(schema, list(reqNum = 1, varsOpt = list("A", 99))), class = "jasp_validation_error")
})

test_that("opt_ci and opt_proportion normalize percentages and reject out-of-range/invalid values", {
  schema <- jasp_options(
    ci   = opt_ci(default = 0.95),
    prop = opt_proportion(default = 0.5)
  )

  expect_equal(validate_jasp_options(schema, list(ci = 0.95))$ci, 0.95)
  expect_equal(validate_jasp_options(schema, list(ci = 95))$ci, 0.95)
  expect_equal(validate_jasp_options(schema, list(ci = "95%"))$ci, 0.95)
  expect_equal(validate_jasp_options(schema, list(ci = list(value = 95)))$ci, 0.95)
  expect_equal(validate_jasp_options(schema, list(ci = list("99%")))$ci, 0.99)

  for (bad_ci in list(0, 1, -0.5, 100, 105, TRUE, "bad")) {
    expect_error(validate_jasp_options(schema, list(ci = bad_ci)), class = "jasp_validation_error")
  }

  expect_equal(validate_jasp_options(schema, list(prop = 0))$prop, 0.0)
  expect_equal(validate_jasp_options(schema, list(prop = 1))$prop, 1.0)
  expect_equal(validate_jasp_options(schema, list(prop = 0.25))$prop, 0.25)
  expect_equal(validate_jasp_options(schema, list(prop = 50))$prop, 0.50)
  expect_equal(validate_jasp_options(schema, list(prop = "50%"))$prop, 0.50)
  expect_equal(validate_jasp_options(schema, list(prop = 100))$prop, 1.0)
  expect_equal(validate_jasp_options(schema, list(prop = "100%"))$prop, 1.0)
  expect_equal(validate_jasp_options(schema, list(prop = "0%"))$prop, 0.0)
  expect_equal(validate_jasp_options(schema, list(prop = "1%"))$prop, 0.01)

  for (bad_prop in list(-0.1, 101, TRUE, "bad")) {
    expect_error(validate_jasp_options(schema, list(prop = bad_prop)), class = "jasp_validation_error")
  }
})

test_that("nested opt_list(item_schema = ...) handles ComponentsList, 1-key rows, data.frames, child qml_types, and recursion", {
  RandomCompSchema <- jasp_options(
    value    = opt_string(default = ""),
    included = opt_bool(default = TRUE)
  )
  RandomEffSchema <- jasp_options(
    value             = opt_string(default = ""),
    indicators        = opt_vars(default = character(0)),
    mode              = opt_enum(c("additive", "multiplicative"), default = "additive"),
    truncation_lower  = opt_formula(default = -Inf, allow_inf = TRUE),
    random_components = opt_list(default = list(), item_schema = RandomCompSchema)
  )
  ParentSchema <- jasp_options(
    random_effects = opt_list(default = list(), item_schema = RandomEffSchema)
  )

  # 1. List-of-lists including 1-key row dict list(value = "EmptyTab"), child qml_types, and nested item_schema
  opts <- validate_jasp_options(ParentSchema, list(
    randomEffects = list(
      list(
        value           = "Factor 1",
        indicators      = list(value = list("i1", "i2"), types = list("ordinal", "scale")),
        mode            = list("multiplicative"),
        truncationLower = list(`$jaspFloat` = "-Inf"),
        randomComponents = list(
          list(value = "Intercept", included = list("true")),
          list(value = "Slope")
        )
      ),
      list(value = "EmptyTab") # 1-key row dict MUST NOT collapse to a bare string!
    )
  ))

  expect_length(opts$random_effects, 2L)
  r1 <- opts$random_effects[[1L]]
  r2 <- opts$random_effects[[2L]]
  expect_s3_class(r1, "jasp_options")
  expect_s3_class(r2, "jasp_options")
  expect_equal(r1$value, "Factor 1")
  expect_equal(r1$indicators, c("i1", "i2"))
  expect_equal(jasp_qml_types(r1, "indicators"), c("ordinal", "scale"))
  expect_equal(jasp_qml_type_map(r1, "indicators"), c(i1 = "ordinal", i2 = "scale"))
  expect_equal(r1$mode, "multiplicative")
  expect_equal(r1$truncation_lower, -Inf)
  expect_length(r1$random_components, 2L)
  expect_equal(r1$random_components[[1L]]$value, "Intercept")
  expect_true(r1$random_components[[1L]]$included)
  expect_equal(r1$random_components[[2L]]$value, "Slope")
  expect_true(r1$random_components[[2L]]$included)
  expect_equal(r2$value, "EmptyTab")
  expect_equal(r2$indicators, character(0))
  expect_equal(r2$mode, "additive")

  # 2. jsonlite::fromJSON() data.frame with list-columns, nested data.frame columns, JSON nulls & $jaspFloat!
  json_payload <- paste0(
    '{"randomEffects":[',
    '{"value":"F1","indicators":{"value":["x1","x2"],"types":["scale","nominal"]},"mode":"multiplicative","truncationLower":{"$jaspFloat":"-Infinity"}},',
    '{"value":"F2","indicators":{"value":["x3"],"types":["ordinal"]},"mode":null,"truncationLower":null}',
    ']}'
  )
  parsed_df_raw <- jsonlite::fromJSON(json_payload, simplifyVector = TRUE)
  expect_true(is.data.frame(parsed_df_raw$randomEffects))
  opts_df <- validate_jasp_options(ParentSchema, parsed_df_raw)
  expect_length(opts_df$random_effects, 2L)
  expect_equal(opts_df$random_effects[[1L]]$value, "F1")
  expect_equal(opts_df$random_effects[[1L]]$indicators, c("x1", "x2"))
  expect_equal(jasp_qml_type_map(opts_df$random_effects[[1L]], "indicators"), c(x1 = "scale", x2 = "nominal"))
  expect_equal(opts_df$random_effects[[1L]]$mode, "multiplicative")
  expect_equal(opts_df$random_effects[[1L]]$truncation_lower, -Inf)
  expect_equal(opts_df$random_effects[[2L]]$value, "F2")
  expect_equal(opts_df$random_effects[[2L]]$indicators, "x3")
  expect_equal(jasp_qml_type_map(opts_df$random_effects[[2L]], "indicators"), c(x3 = "ordinal"))
  expect_equal(opts_df$random_effects[[2L]]$mode, "additive")
  expect_equal(opts_df$random_effects[[2L]]$truncation_lower, -Inf)

  # 3. Per-tab Salsa Mode B caching when looping outside jasp_step(tab)
  td <- tempfile("jasp_tab_salsa_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  cas <- jasp_local_disk_cas(file.path(td, "cas"))
  tab_calls <- 0L
  tab_step <- jasp_step(name = "per_tab_work", cache = "always") %jasp% function(tab) {
    tab_calls <<- tab_calls + 1L
    tmap <- jasp_qml_type_map(tab, "indicators")
    paste(tab$mode, paste(names(tmap), unname(tmap), sep = ":", collapse = ","), sep = "|")
  }
  tab_an <- jasp_analysis("TabSalsaDemo", options = ParentSchema, input_mode = "none") %jasp% function(opts) {
    rep <- jasp_report()
    res <- vapply(opts$random_effects, tab_step, character(1L))
    rep$text("tabs", paste(res, collapse = ";"))
    rep
  }
  tabs_r1 <- jasp_run_analysis(tab_an, NULL, list(randomEffects = list(
    list(value = "Tab 1", indicators = list(value = list("x1"), types = list("scale")), mode = "additive"),
    list(value = "Tab 2", indicators = list(value = list("x2"), types = list("nominal")), mode = "multiplicative")
  )), cache = cas)
  expect_equal(tab_calls, 2L)
  expect_equal(tabs_r1$document$nodes[[1L]]$content, "additive|x1:scale;multiplicative|x2:nominal")

  # Rename Tab 1 title (unread!) and edit Tab 2's child qml_type -> Tab 1 HITS, Tab 2 MISSES!
  tabs_r2 <- jasp_run_analysis(tab_an, NULL, list(randomEffects = list(
    list(value = "Tab 1 Renamed", indicators = list(value = list("x1"), types = list("scale")), mode = "additive"),
    list(value = "Tab 2", indicators = list(value = list("x2"), types = list("ordinal")), mode = "multiplicative")
  )), cache = cas)
  expect_equal(tab_calls, 3L)
  expect_equal(tabs_r2$stats$salsa_hits, 1L)
  expect_equal(tabs_r2$document$nodes[[1L]]$content, "additive|x1:scale;multiplicative|x2:ordinal")

  # 4. options_accepted_names walks recursively into nested item_schema
  acc <- options_accepted_names(ParentSchema)
  expect_true(all(c(
    "random_effects", "randomEffects",
    "indicators", "truncationLower", "randomComponents", "included"
  ) %in% acc))
})

test_that("opt_pairs normalizes QML shapes and enforces declarative column constraints via runtime", {
  td <- tempfile("jasp_pairs_cc_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df <- data.frame(
    `Pre Score`  = c(1.0, 2.0, 3.0, 4.0),
    `Post Score` = c(-1.0, 2.0, 3.0, 4.0),
    `Const Col`  = c(5.0, 5.0, 5.0, 5.0),
    check.names  = FALSE
  )
  enc <- jasp_make_encoded_dataset(df, file.path(td, "v3_ds"))
  d2t <- enc$display_to_token

  schema <- jasp_options(
    variable_pairs = opt_pairs(min_numeric_levels = 2L, positive = TRUE)
  )

  # Direct coercion across {value, types}, nested envelopes, empty pairs, and 2-col matrix
  o1 <- validate_jasp_options(schema, list(
    variablePairs = list(
      value = list(
        list("X", "Y"),
        list("", ""),
        list(value = list("Z", "W"), types = list("scale", "scale"))
      ),
      types = list()
    )
  ))
  expect_equal(o1$variable_pairs, list(c("X", "Y"), c("Z", "W")))

  mat <- matrix(c("A", "C", "B", "D"), nrow = 2L, ncol = 2L)
  o_mat <- validate_jasp_options(schema, list(variablePairs = mat))
  expect_equal(o_mat$variable_pairs, list(c("A", "B"), c("C", "D")))

  schema_keep <- jasp_options(pairs = opt_pairs(drop_empty = FALSE))
  expect_equal(
    validate_jasp_options(schema_keep, list(pairs = list(list("A", ""), list("B", "C"))))$pairs,
    list(c("A", ""), c("B", "C"))
  )

  # Declarative column constraints on opt_pairs inside jasp_run_analysis (with D11 decoding!)
  an <- jasp_analysis("PairsCheck", options = schema) %jasp% function(data, opts) {
    rep <- jasp_report()
    rep$text("ok", as.character(length(opts$variable_pairs)))
    rep
  }

  # Valid pair passes
  res_ok <- jasp_run_analysis(an, data = enc$dataset, options = list(
    variablePairs = list(list(d2t[["Pre Score"]], d2t[["Pre Score"]]))
  ))
  expect_equal(res_ok$document$status, "complete")

  # Pair containing Const Col (1 numeric level) and Post Score (negative value) fails with option="variablePairs"
  err <- tryCatch(
    jasp_run_analysis(an, data = enc$dataset, options = list(
      variablePairs = list(
        value = list(
          list(d2t[["Pre Score"]], d2t[["Post Score"]]),
          list(d2t[["Pre Score"]], d2t[["Const Col"]])
        ),
        types = list(list("scale", "scale"), list("scale", "scale"))
      )
    )),
    jasp_validation_error = function(e) e
  )
  expect_s3_class(err, "jasp_validation_error")
  expect_length(err$option_errors, 2L)
  expect_equal(vapply(err$option_errors, `[[`, character(1L), "option"), c("variablePairs", "variablePairs"))
  expect_equal(vapply(err$option_errors, `[[`, character(1L), "variable"), c("Post Score", "Const Col"))
  expect_equal(vapply(err$option_errors, `[[`, character(1L), "code"), c("positive", "min_numeric_levels"))
})

test_that("opt_terms and jasp_parse_model_terms normalize ModelTermsList, data.frames, envelopes, and defaults", {
  schema <- jasp_options(
    model_terms    = opt_terms(include_nuisance = TRUE),
    post_hoc_terms = opt_terms(include_nuisance = FALSE)
  )

  # QML list-of-dicts with nested {value, types} and isNuisance
  o1 <- validate_jasp_options(schema, list(
    modelTerms = list(
      list(components = list(value = list("A"), types = list("nominal")), isNuisance = FALSE),
      list(components = list("A", "B"), isNuisance = TRUE)
    ),
    postHocTerms = list(
      value = list(list("A"), list("A", "B")),
      types = list(list("nominal"), list("nominal", "nominal"))
    )
  ))
  expect_equal(o1$model_terms, list(
    list(components = "A", is_nuisance = FALSE),
    list(components = c("A", "B"), is_nuisance = TRUE)
  ))
  expect_equal(o1$post_hoc_terms, list("A", c("A", "B")))

  # data.frame from jsonlite::fromJSON(..., simplifyVector = TRUE)
  df_terms <- jsonlite::fromJSON(
    '[{"components":["A"],"isNuisance":false},{"components":["A","B"],"isNuisance":true}]',
    simplifyVector = TRUE
  )
  expect_true(is.data.frame(df_terms))
  o_df <- validate_jasp_options(schema, list(modelTerms = df_terms, postHocTerms = c("A", "B")))
  expect_equal(o_df$model_terms, list(
    list(components = "A", is_nuisance = FALSE),
    list(components = c("A", "B"), is_nuisance = TRUE)
  ))
  expect_equal(o_df$post_hoc_terms, list("A", "B"))

  # Default factorial expansion in jasp_parse_model_terms
  def_full <- jasp_parse_model_terms(list(), default_factors = c("F1", "F2"), default_covs = "Cov1")
  expect_equal(def_full, list(
    list(components = "F1", is_nuisance = FALSE),
    list(components = "F2", is_nuisance = FALSE),
    list(components = c("F1", "F2"), is_nuisance = FALSE),
    list(components = "Cov1", is_nuisance = FALSE)
  ))
  def_main <- jasp_parse_model_terms(
    NULL,
    default_factors = c("F1", "F2"),
    default_covs = "Cov1",
    include_interactions = FALSE,
    include_nuisance = FALSE
  )
  expect_equal(def_main, list("F1", "F2", "Cov1"))
})

test_that("jasp_make_footnotes, report$table plain footnotes, jasp_format_level, jasp_format_term, and jasp_safe_slug_id work", {
  # jasp_make_footnotes
  expect_null(jasp_make_footnotes(NULL))
  expect_null(jasp_make_footnotes(c("", "  ", NA)))
  fns <- jasp_make_footnotes(
    list("Note 1", NULL, "", NA_character_, jasp_footnote("custom", "Note 2")),
    prefix = "tbl"
  )
  expect_length(fns, 2L)
  expect_equal(vapply(fns, `[[`, character(1L), "id"), c("tbl_1", "custom"))
  expect_equal(vapply(fns, `[[`, character(1L), "text"), c("Note 1", "Note 2"))

  # report$table accepts plain character vector footnotes and omits empty footnotes
  rep <- jasp_report()
  t1 <- rep$table(
    "t1", "Table 1",
    columns = list(jasp_col("x", "X", "number")),
    rows = list(list(x = 1.0)),
    footnotes = c("Plain note 1", "", NA, "Plain note 2")
  )
  expect_length(t1$footnotes, 2L)
  expect_equal(t1$footnotes[[1L]]$text, "Plain note 1")
  expect_equal(t1$footnotes[[2L]]$text, "Plain note 2")

  t2 <- rep$table(
    "t2", "Table 2",
    columns = list(jasp_col("x", "X", "number")),
    rows = list(list(x = 2.0)),
    footnotes = c("", NA)
  )
  expect_null(t2$footnotes)
  expect_valid_document(rep$to_document())

  # jasp_format_level
  expect_identical(jasp_format_level(NULL), "")
  expect_identical(jasp_format_level(NA), "")
  expect_identical(jasp_format_level(NA_real_), "")
  expect_identical(jasp_format_level(NA_character_), "")
  expect_identical(jasp_format_level(TRUE), "TRUE")
  expect_identical(jasp_format_level(FALSE), "FALSE")
  expect_identical(jasp_format_level(3L), "3")
  expect_identical(jasp_format_level(3.0), "3")
  expect_identical(jasp_format_level(-0.0), "0")
  expect_identical(jasp_format_level(100000.0), "100000")
  expect_identical(jasp_format_level(3.25), "3.25")
  expect_identical(jasp_format_level(factor("High", levels = c("Low", "High"))), "High")
  expect_identical(jasp_format_level("Alpha"), "Alpha")
  expect_identical(jasp_format_level(c(1.0, 2.5, NA)), c("1", "2.5", ""))

  # jasp_format_term & jasp_safe_slug_id with D11 tokens
  tok_score <- jaspNg:::.d11_encode_name("Score (\u20ac)")
  tok_group <- jaspNg:::.d11_encode_name("Group")
  expect_identical(jasp_format_term(c(tok_score, tok_group)), "Score (\u20ac) * Group")
  expect_identical(jasp_format_term(paste0(tok_score, ":", tok_group)), "Score (\u20ac) * Group")
  expect_identical(jasp_format_term(list(components = c(tok_score, tok_group), is_nuisance = FALSE), sep = " \u00d7 "),
                   "Score (\u20ac) \u00d7 Group")

  sid <- jasp_safe_slug_id("plot", tok_score, 0L)
  expect_false(grepl("jasp_enc_hex_", sid, fixed = TRUE))
  expect_true(startsWith(sid, "plot_0_Score"))
  expect_identical(jasp_safe_slug_id("plot", "", 3L), "plot_3")
  expect_identical(jasp_safe_slug_id("plot"), "plot")
})

test_that("R/time.R parses time axes, formats ISO/display timestamps, steps calendars, and infers periods", {
  expect_equal(unname(JASP_UNIT_TO_SECONDS["days"]), 86400.0)
  expect_equal(unname(JASP_UNIT_TO_SECONDS["weeks"]), 7.0 * 86400.0)
  expect_equal(unname(JASP_UNIT_TO_DAYS["hours"]), 1.0 / 24.0)
  expect_equal(unname(JASP_UNIT_TO_DAYS["years"]), 365.0)

  # Native Date & POSIXct
  d_vec <- as.Date(c("2024-01-01", "2024-01-02", "2024-01-03"))
  p_date <- jasp_parse_time_axis(d_vec)
  expect_equal(p_date$status, "date")
  expect_true(p_date$is_date)
  expect_length(p_date$t, 3L)
  expect_equal(jasp_format_time_value(p_date$t[1L], is_date = TRUE, format = "iso"), "2024-01-01T00:00:00Z")
  expect_equal(jasp_format_time_value(p_date$t, is_date = TRUE, format = "display"),
               c("2024-01-01", "2024-01-02", "2024-01-03"))
  expect_equal(jasp_format_time_value(c(1, 2, 3), is_date = FALSE), c(1, 2, 3))

  # ISO datetime with timezone offset
  p_tz <- jasp_parse_time_axis(c("2024-01-01T02:00:00+02:00", "2024-01-01T01:00:00Z"))
  expect_equal(p_tz$status, "date")
  expect_equal(jasp_format_time_value(p_tz$t, is_date = TRUE, format = "iso"),
               c("2024-01-01T00:00:00Z", "2024-01-01T01:00:00Z"))
  expect_equal(jasp_format_time_value(p_tz$t, is_date = TRUE, format = "display"),
               c("2024-01-01 00:00:00", "2024-01-01 01:00:00"))

  # Unambiguous DMY, unambiguous MDY, ambiguous DMY/MDY, inconsistent, yearMonth
  p_dmy <- jasp_parse_time_axis(c("15-01-2024", "16-01-2024", "01-02-2024"))
  expect_equal(p_dmy$status, "date")
  expect_equal(p_dmy$date_conventions, "dmy")

  p_mdy <- jasp_parse_time_axis(c("01/15/2024", "01/16/2024", "02/01/2024"))
  expect_equal(p_mdy$status, "date")
  expect_equal(p_mdy$date_conventions, "mdy")

  p_amb <- jasp_parse_time_axis(c("01-02-2024", "02-03-2024"))
  expect_equal(p_amb$status, "ambiguous")
  expect_false(p_amb$is_date)

  p_inc <- jasp_parse_time_axis(c("15-01-2024", "01-16-2024"))
  expect_equal(p_inc$status, "invalid")
  expect_equal(p_inc$reason, "inconsistent")

  p_ym <- jasp_parse_time_axis(c("2024.1", "2024.2", "2024.10"))
  expect_equal(p_ym$status, "ambiguous")
  expect_equal(p_ym$reason, "yearMonth")

  p_num <- jasp_parse_time_axis(c(10, 20, 30))
  expect_equal(p_num$status, "numeric")
  expect_false(p_num$is_date)
  expect_equal(jasp_parse_time_axis(c(10, 20, 30), strict_date = TRUE)$status, "invalid")

  # Calendar stepping: months (leap clamp) & years (leap clamp)
  start_ep <- jasp_parse_time_axis("2024-01-31", strict_date = TRUE)$t
  steps_m <- jasp_make_period_steps(start_ep, 2L, "months")
  expect_equal(jasp_format_time_value(steps_m, format = "display"), c("2024-02-29", "2024-03-31"))
  steps_inc <- jasp_make_period_steps(start_ep, 2L, "months", include_start = TRUE)
  expect_equal(jasp_format_time_value(steps_inc, format = "display"), c("2024-01-31", "2024-02-29", "2024-03-31"))

  leap_ep <- jasp_parse_time_axis("2024-02-29", strict_date = TRUE)$t
  steps_y <- jasp_make_period_steps(leap_ep, 4L, "years")
  expect_equal(jasp_format_time_value(steps_y, format = "display"),
               c("2025-02-28", "2026-02-28", "2027-02-28", "2028-02-29"))

  # Range sequence
  seq_d <- jasp_make_range_sequence("2024-01-01", "2024-01-04", "days")
  expect_equal(jasp_format_time_value(seq_d, format = "display"),
               c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04"))
  seq_m <- jasp_make_range_sequence("2024-01-31", "2024-04-01", "months")
  expect_equal(jasp_format_time_value(seq_m, format = "display"),
               c("2024-01-31", "2024-02-29", "2024-03-31"))
  expect_error(jasp_make_range_sequence("2024-01-05", "2024-01-01", "days"), class = "jasp_validation_error")
  expect_error(jasp_make_range_sequence("2024-01-01", "2024-01-10", "secs", max_steps = 100L), class = "jasp_validation_error")

  # Pre-1970 negative epoch & fractional sub-second ISO formatting
  expect_equal(jasp_format_time_value(-1.0, is_date = TRUE, format = "iso"), "1969-12-31T23:59:59Z")
  expect_equal(jasp_format_time_value(0.5, is_date = TRUE, format = "iso"), "1970-01-01T00:00:00.5Z")

  # Period inference
  daily_with_gap <- as.Date(c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-05", "2024-01-06"))
  expect_equal(jasp_infer_period_seconds(daily_with_gap), 86400.0)
  hourly <- seq(0, by = 3600, length.out = 5)
  expect_equal(jasp_infer_period_seconds(hourly), 3600.0)
  expect_equal(jasp_infer_period_seconds(c(100), default = 60.0), 60.0)
})

test_that("jasp_check validates nested ComponentsList item_schema controls and child enums recursively", {
  td <- tempfile("jasp_check_nested_")
  ui_dir <- file.path(td, "NestedMod")
  dir.create(file.path(ui_dir, "qml"), recursive = TRUE)
  dir.create(file.path(ui_dir, "icons"), recursive = TRUE)
  writeLines('{"name":"NestedMod","version":"0.1.0","runtime":"r-ng","analyses":["NestedDemo"]}',
             file.path(ui_dir, "jasp-module.json"))
  writeLines('Description { Analysis { title: "Nested"; func: "NestedDemo" } }',
             file.path(ui_dir, "Description.qml"))
  writeLines(c(
    'Form {',
    '  ComponentsList {',
    '    name: "factors"',
    '    AssignedVariablesList { name: "indicators" }',
    '    DropDown {',
    '      name: "mode"',
    '      values: [{ label: "Add", value: "additive" }, { label: "Bad", value: "quadratic" }]',
    '    }',
    '  }',
    '}'
  ), file.path(ui_dir, "qml", "NestedDemo.qml"))
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  RowSchema <- jasp_options(
    indicators = opt_vars(),
    mode       = opt_enum(c("additive", "multiplicative"), default = "additive")
  )
  ParentSchema <- jasp_options(
    factors = opt_list(item_schema = RowSchema)
  )
  an <- jasp_analysis("NestedDemo", options = ParentSchema, input_mode = "none") %jasp% function(opts) jasp_report()
  mod <- jasp_module("NestedMod", version = "0.1.0", analyses = list(NestedDemo = an), ui_dir = ui_dir)

  warns <- jasp_check(mod, check_qml_options = TRUE)
  # Child control names ("indicators", "mode") MUST NOT be flagged as unknown!
  expect_false(any(grepl("controls not in options schema", warns)))
  # Child enum mismatch ("quadratic" not in c("additive", "multiplicative")) MUST be caught!
  expect_true(any(grepl("mode.*quadratic", warns)))
})
