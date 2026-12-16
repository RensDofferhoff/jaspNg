test_that("jasp_options validates types, camelCase aliases, ranges, enums, and variable lists", {
  schema <- jasp_options(
    dependent = opt_vars(default = character(0)),
    grouping = opt_var(default = NULL),
    alternative = opt_enum(c("twoSided", "greater", "less"), default = "twoSided"),
    effect_size = opt_bool(default = FALSE),
    ci_level = opt_number(default = 0.95, min = 0.5, max = 0.9999),
    n_boot = opt_int(default = 100L, min = 10L, max = 10000L),
    label = opt_string(default = "default")
  )

  # Accepts camelCase wire payload (e.g. effectSize, ciLevel, nBoot) and unknown keys silently
  opts <- validate_jasp_options(schema, list(
    dependent = "Score",        # single string coerced to character(1)
    grouping = "",              # empty string coerced to NULL for opt_var
    effectSize = TRUE,
    ciLevel = 0.90,
    nBoot = 500,
    unknownFutureFlag = 42
  ))

  expect_s3_class(opts, "jasp_options")
  expect_equal(opts$dependent, "Score")
  expect_null(opts$grouping)
  expect_true(opts$effect_size)
  expect_equal(opts$ci_level, 0.90)
  expect_identical(opts$n_boot, 500L)
  expect_equal(opts$alternative, "twoSided")

  # Accepted names include both snake_case and camelCase
  acc <- options_accepted_names(schema)
  expect_true(all(c("effect_size", "effectSize", "ci_level", "ciLevel", "n_boot", "nBoot") %in% acc))

  # Validation failures raise jasp_validation_error
  expect_error(
    validate_jasp_options(schema, list(ciLevel = 1.5)),
    class = "jasp_validation_error"
  )
  expect_error(
    validate_jasp_options(schema, list(alternative = "bogus")),
    class = "jasp_validation_error"
  )
  expect_error(
    validate_jasp_options(schema, list(nBoot = 5L)),
    class = "jasp_validation_error"
  )
  expect_error(
    validate_jasp_options(schema, list(nBoot = 12.5)),
    class = "jasp_validation_error"
  )

  # Real Qt Desktop QML typed variable wrappers: { types: [...], value: [...] }
  qml_opts <- validate_jasp_options(schema, list(
    dependent = list(types = list("scale", "scale"), value = list("jasp_enc_hex_79_end", "jasp_enc_hex_7a_end")),
    grouping  = list(types = "nominal", value = "jasp_enc_hex_67_end")
  ))
  expect_equal(qml_opts$dependent, c("jasp_enc_hex_79_end", "jasp_enc_hex_7a_end"))
  expect_equal(qml_opts$grouping, "jasp_enc_hex_67_end")

  qml_empty <- validate_jasp_options(schema, list(
    dependent = list(types = list(), value = list()),
    grouping  = list(types = list(), value = "")
  ))
  expect_equal(qml_empty$dependent, character(0))
  expect_null(qml_empty$grouping)
})
