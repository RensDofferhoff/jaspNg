test_that("av2 dual-cast options resolve {value, types} to pre-cast columns without analysis conversions", {
  tmp <- tempfile("jasp-ng-casts-")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  v1_tok <- "jasp_enc_hex_5631_end"
  f5_tok <- "jasp_enc_hex_66616346697665_end"

  arrow::write_feather(data.frame(c0 = c(1, 2, 3, 4, 5)), file.path(tmp, "v1.arrow"))
  arrow::write_feather(
    data.frame(c12 = ordered(c("1", "2", "3", "4", "5"), levels = c("1", "2", "3", "4", "5"))),
    file.path(tmp, "f5_ord.arrow")
  )
  arrow::write_feather(data.frame(c0 = c(1, 2, 3, 4, 5)), file.path(tmp, "f5_scale.arrow"))
  arrow::write_feather(data.frame("__base_row" = 0:4, check.names = FALSE), file.path(tmp, "rows.arrow"))

  av2 <- list(
    format_version = "av2",
    dataset_id = "ds-1",
    rows = 5L,
    base_row_column = "__base_row",
    base_row_path = file.path(tmp, "rows.arrow"),
    token_map = stats::setNames(list("V1", "facFive"), c(v1_tok, f5_tok)),
    columns = list(
      list(as = "scale",   blob_col = "c0",  field = paste0(v1_tok, "_scale"),   path = file.path(tmp, "v1.arrow"),       token = v1_tok),
      list(as = "ordinal", blob_col = "c12", field = paste0(f5_tok, "_ordinal"), path = file.path(tmp, "f5_ord.arrow"),   token = f5_tok),
      list(as = "scale",   blob_col = "c0",  field = paste0(f5_tok, "_scale"),   path = file.path(tmp, "f5_scale.arrow"), token = f5_tok)
    )
  )
  manifest <- file.path(tmp, "view.json")
  jsonlite::write_json(av2, manifest, auto_unbox = TRUE)

  ds <- jasp_dataset(manifest, dataset_id = "ds-1")
  expect_identical(ds$resolve_cast(v1_tok, "scale"), v1_tok)
  expect_identical(ds$resolve_cast(f5_tok, "ordinal"), f5_tok)
  expect_identical(ds$resolve_cast(f5_tok, "scale"), paste0(f5_tok, "_scale"))
  expect_identical(ds$resolve_cast("facFive", "scale"), paste0(f5_tok, "_scale"))

  obs <- new.env(parent = emptyenv())
  schema <- jasp_options(
    id = opt_var(default = ""),
    values = opt_var(default = ""),
    group = opt_var(default = ""),
    variables = opt_vars(default = character(0)),
    terms = opt_list(default = list()),
    rows = opt_list(default = list())
  )

  fn <- jasp_analysis("DualCastCheck", fn = function(data, opts) {
    obs$id <- opts$id
    obs$values <- opts$values
    obs$group <- opts$group
    obs$variables <- opts$variables
    obs$terms <- opts$terms
    obs$rows <- opts$rows

    df <- data$select(c(opts$id, opts$values, opts$group))$to_data_frame()
    obs$is_num <- is.numeric(df[[opts$values]])
    obs$is_fac <- is.factor(df[[opts$group]])
    obs$total  <- sum(df[[opts$values]])
    obs$disp   <- data$display_name(opts$values)

    rep <- jasp_report()
    rep$table(
      id = "summary",
      title = paste("Summary for", opts$values),
      columns = list(
        jasp_col("var", "Variable", "string"),
        jasp_col("total", "Total", "number")
      ),
      rows = list(list(var = opts$values, total = obs$total))
    )
    rep
  }, options = schema)

  raw_opts <- list(
    id = list(value = v1_tok, types = list("scale")),
    values = list(value = f5_tok, types = list("scale")),
    group = list(value = f5_tok, types = list("ordinal")),
    variables = list(value = list(v1_tok, f5_tok), types = list("scale", "scale")),
    terms = list(value = list(list(f5_tok, f5_tok)), types = list(list("ordinal", "scale"))),
    rows = list(
      optionKey = "variable",
      value = list(list(variable = f5_tok, flag = TRUE)),
      types = list("scale")
    )
  )

  out <- jasp_run_analysis(fn, data = ds, options = raw_opts)
  expect_identical(obs$id, v1_tok)
  expect_identical(obs$values, paste0(f5_tok, "_scale"))
  expect_identical(obs$group, f5_tok)
  expect_identical(obs$variables, c(v1_tok, paste0(f5_tok, "_scale")))
  expect_identical(obs$terms[[1L]], list(f5_tok, paste0(f5_tok, "_scale")))
  expect_identical(obs$rows[[1L]]$variable, paste0(f5_tok, "_scale"))
  expect_true(obs$is_num)
  expect_true(obs$is_fac)
  expect_equal(obs$total, 15)
  expect_identical(obs$disp, "facFive")

  # Verify zero D11 token leaks (including `_scale` suffix)
  doc_json <- jsonlite::toJSON(out$document, auto_unbox = TRUE)
  expect_false(grepl("jasp_enc_hex_", doc_json, fixed = TRUE))
  expect_identical(out$document$nodes[[1L]]$title, "Summary for facFive")
  expect_identical(out$document$nodes[[1L]]$rows[[1L]]$var, "facFive")
})
