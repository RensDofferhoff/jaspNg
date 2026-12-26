test_that("jasp-table-v3 dual-cast view options resolve {value, types} to pre-cast columns without analysis conversions", {
  tmp <- tempfile("jasp-ng-casts-")
  dir.create(file.path(tmp, "cols"), recursive = TRUE)
  dir.create(file.path(tmp, "rows"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  v1_tok <- "jasp_enc_hex_5631_end"
  f5_tok <- "jasp_enc_hex_66616346697665_end"

  arrow::write_feather(arrow::arrow_table(c0 = c(1, 2, 3, 4, 5)), file.path(tmp, "cols", "v1.arrow"), compression = "lz4")
  arrow::write_feather(
    arrow::arrow_table(
      c12 = arrow::Array$create(
        factor(c("1", "2", "3", "4", "5"), levels = c("1", "2", "3", "4", "5")),
        type = arrow::dictionary(arrow::int32(), arrow::utf8(), ordered = FALSE)
      )
    ),
    file.path(tmp, "cols", "f5_ord.arrow"),
    compression = "lz4"
  )
  arrow::write_feather(arrow::arrow_table(c0 = c(1, 2, 3, 4, 5)), file.path(tmp, "cols", "f5_scale.arrow"), compression = "lz4")
  arrow::write_feather(
    arrow::arrow_table(`__base_row` = arrow::Array$create(0:4, type = arrow::int32())),
    file.path(tmp, "rows", "rows.arrow"),
    compression = "lz4"
  )

  v3_view <- list(
    format_version = "jasp-table-v3",
    kind = "view",
    dataset_id = "ds-1",
    dataset_uid = "uid-1",
    revision = 0L,
    rows = 5L,
    row_rev = 0L,
    columns = list(
      list(
        name = paste0(v1_tok, "_scale"),
        display_name = "V1",
        measure = "scale",
        data_type = "float64",
        nullable = TRUE,
        col_hash = "h-v1",
        blob = "cols/v1.arrow",
        blob_col = "c0",
        view = list(source_token = v1_tok, cast = "scale")
      ),
      list(
        name = paste0(f5_tok, "_ordinal"),
        display_name = "facFive",
        measure = "ordinal",
        data_type = "dictionary",
        nullable = TRUE,
        col_hash = "h-f5-ord",
        blob = "cols/f5_ord.arrow",
        blob_col = "c12",
        levels = list("1", "2", "3", "4", "5"),
        view = list(source_token = f5_tok, cast = "ordinal")
      ),
      list(
        name = paste0(f5_tok, "_scale"),
        display_name = "facFive",
        measure = "scale",
        data_type = "float64",
        nullable = TRUE,
        col_hash = "h-f5-scale",
        blob = "cols/f5_scale.arrow",
        blob_col = "c0",
        view = list(source_token = f5_tok, cast = "scale")
      )
    ),
    view = list(
      view_id = "v-casts",
      row_mask_hash = "rmh-casts",
      base_row = list(
        blob = "rows/rows.arrow",
        blob_col = "__base_row",
        base_rows = 5L,
        base_row_rev = 0L
      ),
      spec = structure(list(), names = character(0))
    )
  )
  manifest <- file.path(tmp, "view.json")
  jsonlite::write_json(v3_view, manifest, auto_unbox = TRUE)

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
    obs$is_ord <- is.ordered(df[[opts$group]])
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
  expect_true(obs$is_ord)
  expect_equal(obs$total, 15)
  expect_identical(obs$disp, "facFive")

  # Verify zero D11 token leaks (including `_scale` suffix)
  doc_json <- jsonlite::toJSON(out$document, auto_unbox = TRUE)
  expect_false(grepl("jasp_enc_hex_", doc_json, fixed = TRUE))
  expect_identical(out$document$nodes[[1L]]$title, "Summary for facFive")
  expect_identical(out$document$nodes[[1L]]$rows[[1L]]$var, "facFive")
})

test_that("jasp-table-v3 unstructured measure & _unstructured view casts resolve and decode cleanly", {
  tmp <- tempfile("jasp-ng-unstr-cast-")
  dir.create(file.path(tmp, "cols"), recursive = TRUE)
  dir.create(file.path(tmp, "rows"), recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  notes_tok <- "jasp_enc_hex_4e6f746573_end"
  arrow::write_feather(arrow::arrow_table(c0 = c("a", "b", NA_character_)), file.path(tmp, "cols", "notes.arrow"), compression = "lz4")
  arrow::write_feather(
    arrow::arrow_table(
      c0 = arrow::Array$create(
        factor(c("a", "b", NA_character_), levels = c("a", "b")),
        type = arrow::dictionary(arrow::int32(), arrow::utf8(), ordered = FALSE)
      )
    ),
    file.path(tmp, "cols", "notes_nom.arrow"),
    compression = "lz4"
  )
  arrow::write_feather(
    arrow::arrow_table(`__base_row` = arrow::Array$create(0:2, type = arrow::int32())),
    file.path(tmp, "rows", "rows.arrow"),
    compression = "lz4"
  )

  v3_view <- list(
    format_version = "jasp-table-v3",
    kind = "view",
    dataset_id = "ds-u",
    dataset_uid = "uid-u",
    revision = 0L,
    rows = 3L,
    row_rev = 0L,
    columns = list(
      list(
        name = paste0(notes_tok, "_unstructured"),
        display_name = "Notes",
        measure = "unstructured",
        data_type = "utf8",
        nullable = TRUE,
        col_hash = "h-notes-unstr",
        blob = "cols/notes.arrow",
        blob_col = "c0",
        view = list(source_token = notes_tok, cast = "unstructured")
      ),
      list(
        name = paste0(notes_tok, "_nominal"),
        display_name = "Notes",
        measure = "nominal",
        data_type = "dictionary",
        nullable = TRUE,
        col_hash = "h-notes-nom",
        blob = "cols/notes_nom.arrow",
        blob_col = "c0",
        levels = list("a", "b"),
        view = list(source_token = notes_tok, cast = "nominal")
      )
    ),
    view = list(
      view_id = "v-unstr",
      row_mask_hash = "rmh-unstr",
      base_row = list(
        blob = "rows/rows.arrow",
        blob_col = "__base_row",
        base_rows = 3L,
        base_row_rev = 0L
      ),
      spec = structure(list(), names = character(0))
    )
  )
  manifest <- file.path(tmp, "view.json")
  jsonlite::write_json(v3_view, manifest, auto_unbox = TRUE)

  ds <- jasp_dataset(manifest, dataset_id = "ds-u")
  expect_identical(ds$column_meta(notes_tok)$measure, "unstructured")
  expect_identical(ds$resolve_cast(notes_tok, "unstructured"), notes_tok)
  expect_identical(ds$resolve_cast(notes_tok, "nominal"), paste0(notes_tok, "_nominal"))
  expect_identical(jasp_slug_id(paste0(notes_tok, "_unstructured")), "Notes")
  expect_identical(ds$decode_text(paste0("Column ", notes_tok, "_unstructured")), "Column Notes")
})
