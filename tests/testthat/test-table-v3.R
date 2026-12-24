test_that("jasp-table-v3 levels inline boundary (0, 1, 256) creates zero meta/ dir while 257 & 500 spill cleanly in dataset and view", {
  td <- tempfile("jasp_v3_levels_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # Inline boundary: 0, 1, 256 levels -> inline in manifest JSON, zero meta/ directory!
  for (n in c(0L, 1L, 256L)) {
    lvls <- if (n == 0L) character(0) else rev(sprintf("lvl_%03d", seq_len(n)))
    vals <- if (n == 0L) character(0) else c(lvls[1L], lvls[n], NA_character_)
    df <- data.frame(cat = factor(vals, levels = lvls, ordered = (n == 256L)))

    for (kind in c("dataset", "view")) {
      sub <- file.path(td, sprintf("inline_%d_%s", n, kind))
      ds <- jasp_test_dataset(df, sub, dataset_id = sprintf("ds-%d", n), kind = kind)
      expect_false(dir.exists(file.path(sub, "meta")))

      man <- jsonlite::fromJSON(attr(ds, "manifest_path"), simplifyVector = FALSE)
      expect_equal(man$format_version, "jasp-table-v3")
      expect_equal(man$kind, kind)
      expect_null(man$columns[[1L]][["levels_blob"]])
      expect_equal(length(man$columns[[1L]][["levels"]]), n)

      loaded <- ds$select("cat")$to_data_frame()
      expect_true(is.factor(loaded$cat))
      expect_equal(is.ordered(loaded$cat), n == 256L)
      expect_equal(levels(loaded$cat), lvls)
    }
  }

  # Spill boundary: 257 and 500 levels -> spilled to meta/levels_<24hex>.json in exact non-alphabetical order!
  for (n in c(257L, 500L)) {
    lvls <- rev(sprintf("sku_%04d", seq_len(n)))
    vals <- c(lvls[1L], lvls[128L], lvls[n], NA_character_)
    df <- data.frame(sku = ordered(vals, levels = lvls))

    for (kind in c("dataset", "view")) {
      sub <- file.path(td, sprintf("spill_%d_%s", n, kind))
      ds <- jasp_test_dataset(df, sub, dataset_id = sprintf("ds-%d", n), kind = kind)
      expect_true(dir.exists(file.path(sub, "meta")))

      man <- jsonlite::fromJSON(attr(ds, "manifest_path"), simplifyVector = FALSE)
      col <- man$columns[[1L]]
      expect_null(col[["levels"]])
      expect_true(is.character(col[["levels_blob"]]))
      expect_true(grepl("^meta/levels_[0-9a-f]{24}\\.json$", col[["levels_blob"]]))
      expect_true(file.exists(file.path(sub, col[["levels_blob"]])))

      loaded <- ds$select("sku")$to_data_frame()
      expect_true(is.ordered(loaded$sku))
      expect_equal(levels(loaded$sku), lvls)
      expect_equal(as.character(loaded$sku), vals)
    }
  }

  # Shared absolute levels_blob on kind = "view" referencing a dataset's meta/levels_*.json (zero copy!)
  lvls500 <- rev(sprintf("shared_%04d", seq_len(500L)))
  ds_dir <- file.path(td, "shared_ds")
  ds_base <- jasp_test_dataset(
    data.frame(item = factor(c(lvls500[1L], lvls500[500L]), levels = lvls500)),
    ds_dir,
    dataset_id = "ds-shared",
    kind = "dataset"
  )
  ds_man <- jsonlite::fromJSON(attr(ds_base, "manifest_path"), simplifyVector = FALSE)
  abs_levels_blob <- normalizePath(file.path(ds_dir, ds_man$columns[[1L]]$levels_blob), winslash = "/")
  abs_arrow_blob <- normalizePath(file.path(ds_dir, ds_man$columns[[1L]]$blob), winslash = "/")

  vw_dir <- file.path(td, "shared_view")
  dir.create(vw_dir, recursive = TRUE)
  vw_path <- file.path(vw_dir, "view.json")
  writeLines(jasp_to_json(list(
    format_version = "jasp-table-v3",
    kind = "view",
    dataset_id = "ds-shared",
    dataset_uid = "uid-shared",
    revision = 0L,
    rows = 2L,
    row_rev = 0L,
    columns = I(list(list(
      name = "item",
      display_name = "item",
      measure = "ordinal",
      data_type = "dictionary",
      nullable = TRUE,
      col_hash = "h-shared",
      blob = abs_arrow_blob,
      blob_col = "c0",
      levels_blob = abs_levels_blob,
      view = list(source_token = "item", cast = "ordinal")
    ))),
    view = list(
      view_id = "v-shared",
      row_mask_hash = "rmh-shared",
      base_row = list(blob = abs_arrow_blob, blob_col = "c0", base_rows = 2L, base_row_rev = 0L),
      spec = structure(list(), names = character(0))
    )
  )), vw_path)

  vw_ds <- jasp_dataset(vw_path, dataset_id = "ds-shared")
  expect_false(dir.exists(file.path(vw_dir, "meta")))
  loaded_vw <- vw_ds$select("item")$to_data_frame()
  expect_true(is.ordered(loaded_vw$item))
  expect_equal(levels(loaded_vw$item), lvls500)
  expect_equal(as.character(loaded_vw$item), c(lvls500[1L], lvls500[500L]))
})

test_that("jasp-table-v3 enforces authoritative measure (Nominal <-> Ordinal) on zero-copy hardlinked Arrow blobs", {
  td <- tempfile("jasp_v3_ord_")
  dir.create(file.path(td, "cols"), recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  lvls <- c("Bronze", "Silver", "Gold")
  # 1. Blob is UNORDERED Dictionary(Int32, Utf8, ordered = FALSE), manifest declares measure = "ordinal"
  blob_unord <- file.path(td, "cols", "unord.arrow")
  arr_unord <- arrow::Array$create(
    factor(c("Gold", "Bronze", "Silver"), levels = lvls, ordered = FALSE),
    type = arrow::dictionary(arrow::int32(), arrow::utf8(), ordered = FALSE)
  )
  arrow::write_feather(
    arrow::arrow_table(c0 = arr_unord, schema = arrow::schema(arrow::field("c0", arr_unord$type))),
    blob_unord,
    compression = "lz4"
  )

  # 2. Blob is ORDERED Dictionary(Int32, Utf8, ordered = TRUE), manifest declares measure = "nominal"
  blob_ord <- file.path(td, "cols", "ord.arrow")
  arr_ord <- arrow::Array$create(
    ordered(c("Gold", "Bronze", "Silver"), levels = lvls),
    type = arrow::dictionary(arrow::int32(), arrow::utf8(), ordered = TRUE)
  )
  arrow::write_feather(
    arrow::arrow_table(c0 = arr_ord, schema = arrow::schema(arrow::field("c0", arr_ord$type))),
    blob_ord,
    compression = "lz4"
  )

  man_path <- file.path(td, "rev_0.json")
  writeLines(jasp_to_json(list(
    format_version = "jasp-table-v3",
    kind = "dataset",
    dataset_id = "ds-flip",
    dataset_uid = "uid-flip",
    revision = 1L,
    rows = 3L,
    row_rev = 0L,
    columns = I(list(
      list(
        name = "flipped_to_ordinal",
        display_name = "Flipped Ordinal",
        measure = "ordinal",
        data_type = "dictionary",
        nullable = TRUE,
        col_hash = "h-ord",
        blob = "cols/unord.arrow",
        blob_col = "c0",
        levels = I(as.list(lvls))
      ),
      list(
        name = "flipped_to_nominal",
        display_name = "Flipped Nominal",
        measure = "nominal",
        data_type = "dictionary",
        nullable = TRUE,
        col_hash = "h-nom",
        blob = "cols/ord.arrow",
        blob_col = "c0",
        levels = I(as.list(lvls))
      )
    )),
    storage = list(next_rev = 2L, filters = I(list()))
  )), man_path)

  ds <- jasp_dataset(man_path, dataset_id = "ds-flip")
  df <- ds$to_data_frame()

  expect_true(is.ordered(df$flipped_to_ordinal))
  expect_equal(levels(df$flipped_to_ordinal), lvls)
  expect_equal(as.character(df$flipped_to_ordinal), c("Gold", "Bronze", "Silver"))

  expect_true(is.factor(df$flipped_to_nominal))
  expect_false(is.ordered(df$flipped_to_nominal))
  expect_equal(levels(df$flipped_to_nominal), lvls)
  expect_equal(as.character(df$flipped_to_nominal), c("Gold", "Bronze", "Silver"))
})

test_that("pure .arrow staging output emits ColumnDescriptor with format, >256 levels_blob spill, and zero jasp:* headers", {
  td <- tempfile("jasp_v3_stage_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  lvls_256 <- rev(sprintf("k_%03d", seq_len(256L)))
  lvls_300 <- rev(sprintf("sku_%04d", seq_len(300L)))

  an <- jasp_analysis(name = "StageDemo", options = jasp_options(), input_mode = "none") %jasp% function(opts) {
    rep <- jasp_report()

    # 1. Decimal128 currency column output
    dec_arr <- arrow::Array$create(c(12.50, 99.95, NA_real_))$cast(arrow::decimal128(38L, 6L))
    rep$output_column(
      key = "net_margin",
      name = "Net Margin (EUR)",
      values = dec_arr,
      target = "ds-1",
      format = list(semantic = "currency", currency_code = "EUR", decimals = 2L),
      description = "Revenue minus cost"
    )

    # 2. High-cardinality 300-level ordered factor -> spills to meta/levels_<24hex>.json
    rep$output_column(
      key = "high_card",
      name = "SKU Tier",
      values = ordered(c(lvls_300[1L], lvls_300[150L], lvls_300[300L]), levels = lvls_300),
      target = "ds-1",
      labels = list("sku_0300" = "Top"),
      empty_values = c("-999")
    )

    # 3. Output dataset combining 256 inline levels, 300 spilled levels, decimal currency, and free-text utf8
    ds_tbl <- arrow::arrow_table(
      revenue = arrow::Array$create(c(10.0, 20.0))$cast(arrow::decimal128(38L, 6L)),
      cat256 = arrow::Array$create(factor(c(lvls_256[1L], lvls_256[256L]), levels = lvls_256)),
      cat300 = arrow::Array$create(ordered(c(lvls_300[1L], lvls_300[300L]), levels = lvls_300)),
      notes = arrow::Array$create(c("hello", "world"), type = arrow::utf8())
    )
    rep$output_dataset(
      key = "rich_ds",
      title = "Rich Dataset",
      data = ds_tbl,
      column_data_types = list(notes = "utf8"),
      column_formats = list(revenue = list(semantic = "currency", currency_code = "USD", decimals = 2L)),
      column_descriptions = list(revenue = "Total USD")
    )
    rep
  }

  work_dir <- file.path(td, "run")
  res <- jasp_test_run(an, work_dir = work_dir)
  results_dir <- file.path(work_dir, "results")

  # Inspect net_margin ColumnDescriptor & zero jasp:* headers in .arrow
  d_margin <- res$output_column_descriptor("net_margin")
  expect_equal(d_margin$display_name, "Net Margin (EUR)")
  expect_equal(d_margin$measure, "scale")
  expect_equal(d_margin$data_type, "decimal128")
  expect_equal(d_margin$format$decimal_scale, 6L)
  expect_equal(d_margin$format$semantic, "currency")
  expect_equal(d_margin$format$currency_code, "EUR")
  expect_equal(d_margin$format$decimals, 2L)
  expect_equal(d_margin$description, "Revenue minus cost")

  # Inspect high_card ColumnDescriptor with >256 levels_blob spill
  d_hc <- res$output_column_descriptor("high_card")
  expect_equal(d_hc$measure, "ordinal")
  expect_equal(d_hc$data_type, "dictionary")
  expect_null(d_hc[["levels"]])
  expect_true(grepl("^meta/levels_[0-9a-f]{24}\\.json$", d_hc[["levels_blob"]]))
  expect_true(file.exists(file.path(results_dir, d_hc[["levels_blob"]])))
  expect_equal(res$output_column_levels$high_card, lvls_300)
  expect_equal(d_hc$labels, list("sku_0300" = "Top"))
  expect_equal(unlist(d_hc$empty_values), "-999")

  # Verify zero jasp:* metadata inside every staging .arrow file
  for (sp in unclass(res$data_outputs$columns)) {
    tbl <- arrow::read_feather(file.path(results_dir, sp$staging_path), as_data_frame = FALSE)
    expect_length(tbl$schema$metadata, 0L)
    for (i in seq_len(tbl$num_columns)) {
      expect_length(tbl$schema$field(i - 1L)$metadata, 0L)
    }
  }

  # Inspect output_dataset descriptors
  ds_descs <- res$output_dataset_descriptors("rich_ds")
  expect_equal(length(ds_descs), 4L)
  expect_equal(ds_descs[[1L]]$name, "revenue")
  expect_equal(ds_descs[[1L]]$data_type, "decimal128")
  expect_equal(ds_descs[[1L]]$format$currency_code, "USD")
  expect_equal(ds_descs[[1L]]$format$decimal_scale, 6L)
  expect_equal(ds_descs[[1L]]$description, "Total USD")

  expect_equal(ds_descs[[2L]]$name, "cat256")
  expect_equal(length(ds_descs[[2L]][["levels"]]), 256L)
  expect_null(ds_descs[[2L]][["levels_blob"]])

  expect_equal(ds_descs[[3L]]$name, "cat300")
  expect_equal(ds_descs[[3L]]$measure, "ordinal")
  expect_null(ds_descs[[3L]][["levels"]])
  expect_true(grepl("^meta/levels_[0-9a-f]{24}\\.json$", ds_descs[[3L]][["levels_blob"]]))
  expect_equal(res$output_dataset_levels$rich_ds$cat300, lvls_300)

  expect_equal(ds_descs[[4L]]$name, "notes")
  expect_equal(ds_descs[[4L]]$data_type, "utf8")
  expect_null(ds_descs[[4L]][["levels"]])

  ds_arrow <- arrow::read_feather(
    file.path(results_dir, unclass(res$data_outputs$datasets)[[1L]]$staging_path),
    as_data_frame = FALSE
  )
  expect_length(ds_arrow$schema$metadata, 0L)
  for (i in seq_len(ds_arrow$num_columns)) {
    expect_length(ds_arrow$schema$field(i - 1L)$metadata, 0L)
  }

  # Verify content_hash changes when ColumnDescriptor metadata changes even with identical data!
  rep_a <- jasp_report(output_dir = file.path(td, "hash_a"))
  rep_a$output_column("x", "X", c(1, 2), target = "ds-1", format = list(semantic = "currency", currency_code = "USD"))
  rep_b <- jasp_report(output_dir = file.path(td, "hash_b"))
  rep_b$output_column("x", "X", c(1, 2), target = "ds-1", format = list(semantic = "currency", currency_code = "EUR"))
  expect_false(identical(
    unclass(rep_a$data_outputs()$columns)[[1L]]$content_hash,
    unclass(rep_b$data_outputs()$columns)[[1L]]$content_hash
  ))
})

test_that("jasp-table-v3 parser rejects mutual-exclusion, path traversal, T2/T4 violations, and legacy ds2/av2", {
  td <- tempfile("jasp_v3_guard_")
  dir.create(file.path(td, "cols"), recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  blob <- file.path(td, "cols", "c0.arrow")
  arrow::write_feather(arrow::arrow_table(c0 = c(1.0, 2.0)), blob, compression = "lz4")

  write_man <- function(name, obj) {
    p <- file.path(td, name)
    writeLines(jasp_to_json(obj), p)
    p
  }

  base_col <- list(
    name = "x", display_name = "x", measure = "nominal", data_type = "dictionary",
    nullable = TRUE, col_hash = "h1", blob = "cols/c0.arrow", blob_col = "c0"
  )
  base_ds <- function(col = base_col, kind = "dataset", extra = list()) {
    c(list(
      format_version = "jasp-table-v3", kind = kind, dataset_id = "ds-1",
      dataset_uid = "u-1", revision = 0L, rows = 2L, row_rev = 0L,
      columns = I(list(col))
    ), extra)
  }

  # 1. Mutual exclusion of levels and levels_blob
  bad_both <- base_col
  bad_both$levels <- I(list("A", "B"))
  bad_both$levels_blob <- "meta/levels_0123456789abcdef01234567.json"
  expect_error(jasp_dataset(write_man("both.json", base_ds(bad_both))), "mutually exclusive")

  # 2. Path traversal in blob & levels_blob
  bad_trav <- base_col
  bad_trav$blob <- "../escape.arrow"
  expect_error(jasp_dataset(write_man("trav.json", base_ds(bad_trav))), "traversal")

  bad_ltrav <- base_col
  bad_ltrav$levels_blob <- "meta/../../etc/passwd.json"
  expect_error(jasp_dataset(write_man("ltrav.json", base_ds(bad_ltrav))), "traversal")

  # 3. Absolute path rejected on kind = "dataset"
  bad_abs <- base_col
  bad_abs$blob <- normalizePath(blob, winslash = "/")
  expect_error(jasp_dataset(write_man("abs_ds.json", base_ds(bad_abs))), "not permitted")

  # 4. Invariant T4: labels & empty_values forbidden on kind = "view"
  bad_v_lbl <- base_col
  bad_v_lbl$labels <- list("A" = "Alpha")
  expect_error(jasp_dataset(write_man("v_lbl.json", base_ds(bad_v_lbl, kind = "view"))), "labels")

  bad_v_ev <- base_col
  bad_v_ev$empty_values <- I(list("-999"))
  expect_error(jasp_dataset(write_man("v_ev.json", base_ds(bad_v_ev, kind = "view"))), "empty_values")

  # 5. Invariant T2: storage forbidden on view, view forbidden on dataset
  expect_error(
    jasp_dataset(write_man("v_stor.json", base_ds(base_col, kind = "view", extra = list(storage = list(next_rev = 1L))))),
    "storage"
  )
  expect_error(
    jasp_dataset(write_man("ds_vw.json", base_ds(base_col, kind = "dataset", extra = list(view = list(view_id = "v"))))),
    "view"
  )

  # 6. Legacy ds2 / av2 rejected cleanly
  expect_error(jasp_dataset(write_man("legacy_ds2.json", list(format_version = "ds2"))), "jasp-table-v3")
  expect_error(jasp_dataset(write_man("legacy_av2.json", list(format_version = "av2"))), "jasp-table-v3")
})
