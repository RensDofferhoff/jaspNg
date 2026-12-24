test_that("report node builders support optional export payloads and omit export when NULL", {
  td <- tempfile("jasp_exp_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  rep <- jasp_report(output_dir = td)

  rep$table(
    "tbl_plain",
    "Plain Table",
    columns = list(jasp_col("x", "X", "number")),
    rows = list(list(x = 1.0))
  )
  rep$table(
    "tbl_tagged",
    "Tagged Table",
    columns = list(jasp_col("x", "X", "number")),
    rows = list(list(x = 2.0)),
    export = list(n = 10L, mean = 2.0, bad = NaN, posInf = Inf, negInf = -Inf, miss = NA_real_)
  )
  rep$plot(
    "plt_vl",
    "VL Plot",
    list(mark = "point", data = list(values = data.frame(x = 1:3, y = 4:6))),
    export = list(bfType = "BF10", maxBF = 8.5, maxBFPriorWidth = 0.707)
  )
  rep$custom_plot(
    "plt_custom",
    "Custom Plot",
    asset = "plots/demo.svg",
    format = "svg",
    export = list(layers = 2L)
  )
  rep$text("txt", "Hello", title = "Note", export = list(words = 1L))
  rep$callout("co", "Warning text", level = "warning", export = list(code = "W1"))
  rep$code("cd", "x <- 1", language = "r", export = list(lines = 1L))
  rep$section(
    "sec",
    "Section",
    children = list(list(type = "text", id = "inner_txt", status = "complete", format = "plain", content = "hi")),
    export = list(childCount = 1L)
  )

  doc <- rep$to_document()
  parsed <- expect_valid_document(doc)
  by_id <- stats::setNames(parsed$nodes, vapply(parsed$nodes, function(n) n$id, character(1L)))

  expect_false("export" %in% names(by_id[["tbl_plain"]]))
  expect_equal(by_id[["tbl_tagged"]]$export$n, 10L)
  expect_equal(by_id[["tbl_tagged"]]$export$mean, 2.0)
  expect_equal(by_id[["tbl_tagged"]]$export$bad, "NaN")
  expect_equal(by_id[["tbl_tagged"]]$export$posInf, "Inf")
  expect_equal(by_id[["tbl_tagged"]]$export$negInf, "-Inf")
  expect_null(by_id[["tbl_tagged"]]$export$miss)

  expect_equal(by_id[["plt_vl"]]$export, list(bfType = "BF10", maxBF = 8.5, maxBFPriorWidth = 0.707))
  expect_equal(by_id[["plt_custom"]]$export, list(layers = 2L))
  expect_equal(by_id[["txt"]]$export, list(words = 1L))
  expect_equal(by_id[["co"]]$export, list(code = "W1"))
  expect_equal(by_id[["cd"]]$export, list(lines = 1L))
  expect_equal(by_id[["sec"]]$export, list(childCount = 1L))
})

test_that("report$data emits invisible DataNode with IEEE 754 hygiene and Arrow Feather sidecar", {
  td <- tempfile("jasp_data_node_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  rep <- jasp_report(output_dir = td)

  # 1. Inline data with IEEE special floats and NA
  rep$data(
    "assumptions",
    data = list(
      normalityViolated = TRUE,
      pValue = 0.014,
      nanVal = NaN,
      posInf = Inf,
      negInf = -Inf,
      naVal = NA_real_,
      vec = c(1.0, NaN, -Inf)
    ),
    title = "Assumptions Summary"
  )

  # 2. Empty default data list serializes as JSON object `{}` (not `[]`)
  rep$data("empty_data")

  # 3. DataFrame sidecar -> LZ4 Arrow Feather file + dataRef
  df_draws <- data.frame(
    draw = 1:5,
    delta = c(0.2, 0.3, NaN, 0.5, 0.6),
    chain = factor(c("c1", "c1", "c2", "c2", "c2"), levels = c("c1", "c2")),
    stringsAsFactors = FALSE
  )
  rep$data(
    "posterior/draws",
    data = list(nDraws = 5L),
    title = "Posterior Draws",
    df = df_draws
  )

  # 4. Arrow Table sidecar
  tbl_arrow <- arrow::arrow_table(a = c(10L, 20L), b = c(1.5, 2.5))
  rep$data("matrix_data", df = tbl_arrow)

  # 5. Explicit data_ref takes precedence
  rep$data("external_data", data = list(tag = "ext"), data_ref = "custom/ref.arrow", df = df_draws)

  doc <- rep$to_document()
  raw_json <- jasp_to_json(doc)
  expect_true(grepl('"id":"empty_data"[^}]*"data":\\{\\}', raw_json))
  parsed <- expect_valid_document(doc)
  by_id <- stats::setNames(parsed$nodes, vapply(parsed$nodes, function(n) n$id, character(1L)))

  d1 <- by_id[["assumptions"]]
  expect_equal(d1$type, "data")
  expect_equal(d1$status, "complete")
  expect_equal(d1$title, "Assumptions Summary")
  expect_true(isTRUE(d1$data$normalityViolated))
  expect_equal(d1$data$pValue, 0.014)
  expect_equal(d1$data$nanVal, "NaN")
  expect_equal(d1$data$posInf, "Inf")
  expect_equal(d1$data$negInf, "-Inf")
  expect_null(d1$data$naVal)
  expect_equal(d1$data$vec, list(1.0, "NaN", "-Inf"))
  expect_null(d1$dataRef)

  d3 <- by_id[["posterior/draws"]]
  expect_equal(d3$type, "data")
  expect_true(grepl("^data_posterior_draws_[0-9a-f]{12}\\.arrow$", d3$dataRef))
  sidecar <- file.path(td, d3$dataRef)
  expect_true(file.exists(sidecar))
  read_df <- arrow::read_feather(sidecar)
  expect_equal(nrow(read_df), 5L)
  expect_equal(read_df$draw, 1:5)
  expect_true(is.nan(read_df$delta[3L]))
  expect_equal(levels(read_df$chain), c("c1", "c2"))

  d4 <- by_id[["matrix_data"]]
  expect_true(file.exists(file.path(td, d4$dataRef)))
  read_tbl <- arrow::read_feather(file.path(td, d4$dataRef))
  expect_equal(read_tbl$a, c(10L, 20L))

  d5 <- by_id[["external_data"]]
  expect_equal(d5$dataRef, "custom/ref.arrow")
})

test_that("expect_no_leaked_tokens traverses node$export and DataNode$data keys and values", {
  tok <- paste0("jasp_enc_hex_", paste(sprintf("%02x", as.integer(charToRaw("Score (%)"))), collapse = ""), "_end")

  # Clean doc passes
  clean_rep <- jasp_report()
  clean_rep$table(
    "t1", "Clean",
    columns = list(jasp_col("v", "V", "string")),
    rows = list(list(v = "Score (%)")),
    export = list(variable = "Score (%)", name = "Score (%)")
  )
  clean_rep$data("summary", data = list(variables = I(list("Score (%)")), key = "Score (%)"))
  expect_true(expect_no_leaked_tokens(clean_rep$to_document(), check_ids = TRUE))

  # Leaked token in export value (including structural-named key "name" and "key")
  for (bad_exp in list(
    list(variable = tok),
    list(name = tok),
    list(key = tok),
    stats::setNames(list(0.05), tok)
  )) {
    r <- jasp_report()
    r$table("t1", "T", columns = list(jasp_col("v", "V", "string")), rows = list(list(v = "ok")), export = bad_exp)
    expect_error(expect_no_leaked_tokens(r$to_document(), check_ids = TRUE), "Leaked D11 token")
  }

  # Leaked token in DataNode$data value or key (including structural-named keys)
  for (bad_dat in list(
    list(dependent = I(list(tok))),
    list(name = tok),
    list(field = tok),
    list(byVar = stats::setNames(list(0.02), tok)),
    stats::setNames(list(TRUE), tok)
  )) {
    r <- jasp_report()
    r$data("summary", data = bad_dat)
    expect_error(expect_no_leaked_tokens(r$to_document(), check_ids = TRUE), "Leaked D11 token")
  }

  # D11 token in DataNode id is auto-slugged by report$data()
  r_slug <- jasp_report()
  dn <- r_slug$data(paste0("summary/", tok), data = list(ok = TRUE))
  expect_false(grepl("jasp_enc_hex_", dn$id, fixed = TRUE))
  expect_true(expect_no_leaked_tokens(r_slug$to_document(), check_ids = TRUE))
})

test_that("jasp_test_run works end-to-end with export payloads, DataNode sidecar, and encoded=TRUE", {
  Opts <- jasp_options(var = opt_var())
  an <- jasp_analysis("DataExportDemo", options = Opts) %jasp% function(data, opts) {
    disp <- data$display_name(opts$var)
    df <- data$select(opts$var)$to_data_frame()
    vals <- df[[opts$var]]
    m <- mean(vals, na.rm = TRUE)

    r <- jasp_report()
    r$plot(
      paste0("plots/dist/", opts$var),
      paste0("Distribution — ", disp),
      list(mark = "point", data = list(values = data.frame(x = seq_along(vals), y = vals))),
      export = list(variable = disp, mean = m, nanCheck = NaN)
    )
    r$data(
      "summary",
      data = list(variable = disp, mean = m, n = length(vals)),
      title = "Summary",
      df = data.frame(value = vals)
    )
    r
  }

  wd <- tempfile("jasp_e2e_de_")
  dir.create(wd)
  on.exit(unlink(wd, recursive = TRUE), add = TRUE)

  df_in <- data.frame("Score (%)" = c(2.0, 4.0, 6.0), check.names = FALSE)
  res <- jasp_test_run(an, data = df_in, options = list(var = "Score (%)"), encoded = TRUE, work_dir = wd)

  dn <- res$data("summary")
  expect_equal(dn$type, "data")
  expect_equal(dn$data$variable, "Score (%)")
  expect_equal(dn$data$mean, 4.0)
  expect_equal(dn$data$n, 3L)
  expect_true(file.exists(file.path(wd, "results", dn$dataRef)))
  sidecar_df <- arrow::read_feather(file.path(wd, "results", dn$dataRef))
  expect_equal(sidecar_df$value, c(2.0, 4.0, 6.0))

  plt_id <- grep("^plots/dist/", res$node_ids, value = TRUE)[1L]
  plt <- res$plot(plt_id)
  expect_equal(plt$export$variable, "Score (%)")
  expect_equal(plt$export$mean, 4.0)
  expect_equal(plt$export$nanCheck, "NaN")
})
