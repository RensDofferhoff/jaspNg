test_that("data$column_meta() extracts all 10 physical Arrow types and jasp:* metadata cleanly", {
  td <- tempfile("jasp_meta_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  tok <- function(name) jaspNg:::.d11_encode_name(name)
  t_amt   <- tok("Amount (EUR)")
  t_cnt   <- tok("Count")
  t_ratio <- tok("Ratio")
  t_date  <- tok("Order Date")
  t_ts    <- tok("Event Time")
  t_ts_n  <- tok("Naive Time")
  t_clock <- tok("Clock")
  t_dur   <- tok("Elapsed")
  t_bool  <- tok("Active")
  t_tier  <- tok("Tier")
  t_notes <- tok("Notes")

  sch <- arrow::schema(
    arrow::field(t_amt, arrow::decimal128(38L, 6L), metadata = list(
      "jasp:display_name" = "Amount (EUR)",
      "jasp:measure" = "scale",
      "jasp:semantic" = "currency",
      "jasp:currency_code" = "eur",
      "jasp:decimals" = "2"
    )),
    arrow::field(t_cnt, arrow::int64(), metadata = list(
      "jasp:display_name" = "Count",
      "jasp:type" = "scale",
      "jasp:semantic" = "unit",
      "jasp:unit" = "items"
    )),
    arrow::field(t_ratio, arrow::float64(), metadata = list(
      "jasp:display_name" = "Ratio",
      "jasp:type" = "scale",
      "jasp:semantic" = "percent",
      "jasp:decimals" = "1"
    )),
    arrow::field(t_date, arrow::date32(), metadata = list(
      "jasp:display_name" = "Order Date",
      "jasp:measure" = "scale",
      "jasp:date_format" = "iso"
    )),
    arrow::field(t_ts, arrow::timestamp("us", timezone = "Europe/Amsterdam"), metadata = list(
      "jasp:display_name" = "Event Time",
      "jasp:type" = "scale",
      "jasp:timezone" = "Europe/Amsterdam",
      "jasp:date_format" = "%Y-%m-%d %H:%M"
    )),
    arrow::field(t_ts_n, arrow::timestamp("us"), metadata = list(
      "jasp:display_name" = "Naive Time",
      "jasp:type" = "scale"
    )),
    arrow::field(t_clock, arrow::time64("us"), metadata = list(
      "jasp:display_name" = "Clock",
      "jasp:type" = "scale"
    )),
    arrow::field(t_dur, arrow::duration("us"), metadata = list(
      "jasp:display_name" = "Elapsed",
      "jasp:type" = "scale",
      "jasp:duration_unit" = "h"
    )),
    arrow::field(t_bool, arrow::bool(), metadata = list(
      "jasp:display_name" = "Active",
      "jasp:type" = "nominal"
    )),
    arrow::field(t_tier, arrow::dictionary(index_type = arrow::int32(), value_type = arrow::utf8(), ordered = TRUE), metadata = list(
      "jasp:display_name" = "Tier",
      "jasp:type" = "ordinal"
    )),
    arrow::field(t_notes, arrow::utf8(), metadata = list(
      "jasp:display_name" = "Notes",
      "jasp:type" = "nominal",
      "jasp:semantic" = "general"
    ))
  )

  cols <- list()
  cols[[t_amt]]   <- arrow::Array$create(c(12.5, 99.95, NA_real_))$cast(arrow::decimal128(38L, 6L))
  cols[[t_cnt]]   <- arrow::Array$create(c(10L, 25L, 42L), type = arrow::int64())
  cols[[t_ratio]] <- arrow::Array$create(c(0.125, 0.5, 0.875), type = arrow::float64())
  cols[[t_date]]  <- arrow::Array$create(as.Date(c("2026-01-15", "2026-02-01", "2026-03-20")), type = arrow::date32())
  cols[[t_ts]]    <- arrow::Array$create(
    as.POSIXct(c("2026-01-15 10:30:00", "2026-02-01 14:00:00", "2026-03-20 09:15:00"), tz = "Europe/Amsterdam"),
    type = arrow::timestamp("us", timezone = "Europe/Amsterdam")
  )
  cols[[t_ts_n]]  <- arrow::Array$create(
    as.POSIXct(c("2026-01-15 10:30:00", "2026-02-01 14:00:00", "2026-03-20 09:15:00"), tz = "UTC"),
    type = arrow::timestamp("us")
  )
  cols[[t_clock]] <- arrow::Array$create(c(29700000000, 45000000000, 63930000000))$cast(arrow::int64())$cast(arrow::time64("us"))
  cols[[t_dur]]   <- arrow::Array$create(c(9000000000, 2700000000, 3600000000))$cast(arrow::int64())$cast(arrow::duration("us"))
  cols[[t_bool]]  <- arrow::Array$create(c(TRUE, FALSE, TRUE), type = arrow::bool())
  cols[[t_tier]]  <- arrow::Array$create(ordered(c("Bronze", "Gold", "Silver"), levels = c("Gold", "Silver", "Bronze")),
                                         type = arrow::dictionary(arrow::int32(), arrow::utf8(), ordered = TRUE))
  cols[[t_notes]] <- arrow::Array$create(c("first", "second", NA_character_), type = arrow::utf8())

  tbl <- do.call(arrow::arrow_table, c(cols, list(schema = sch)))
  fpath <- file.path(td, "all_types.arrow")
  arrow::write_feather(tbl, fpath, compression = "lz4")

  ds <- jasp_dataset(fpath, dataset_id = "ds-types")

  # Lookup works via BOTH storage token AND display name!
  m_amt <- ds$column_meta(t_amt)
  expect_equal(m_amt, ds$column_meta("Amount (EUR)"))
  expect_equal(m_amt$name, t_amt)
  expect_equal(m_amt$display_name, "Amount (EUR)")
  expect_equal(m_amt$measure, "scale")
  expect_equal(m_amt$data_type, "decimal")
  expect_equal(m_amt$semantic, "currency")
  expect_equal(m_amt$currency_code, "EUR")
  expect_equal(m_amt$decimals, 2L)
  expect_equal(m_amt$decimal_scale, 6L)

  expect_equal(ds$column_meta("Count")$data_type, "int64")
  expect_equal(ds$column_meta("Count")$semantic, "unit")
  expect_equal(ds$column_meta("Count")$unit_label, "items")

  expect_equal(ds$column_meta("Ratio")$data_type, "float64")
  expect_equal(ds$column_meta("Ratio")$semantic, "percent")
  expect_equal(ds$column_meta("Ratio")$decimals, 1L)

  expect_equal(ds$column_meta("Order Date")$data_type, "date")
  expect_equal(ds$column_meta("Order Date")$date_format, "iso")

  expect_equal(ds$column_meta("Event Time")$data_type, "datetime")
  expect_equal(ds$column_meta("Event Time")$timezone, "Europe/Amsterdam")
  expect_equal(ds$column_meta("Event Time")$date_format, "%Y-%m-%d %H:%M")

  expect_equal(ds$column_meta("Clock")$data_type, "time")
  expect_equal(ds$column_meta("Elapsed")$data_type, "duration")
  expect_equal(ds$column_meta("Elapsed")$duration_unit, "h")
  expect_equal(ds$column_meta("Active")$data_type, "boolean")
  expect_equal(ds$column_meta("Active")$measure, "nominal")
  expect_equal(ds$column_meta("Tier")$data_type, "categorical")
  expect_equal(ds$column_meta("Tier")$measure, "ordinal")
  expect_equal(ds$column_meta("Notes")$data_type, "text")
  expect_null(ds$column_meta("Notes")$semantic)

  # Native R types round-trip cleanly without breaking factor levels or tzone!
  v <- ds$select(c("Amount (EUR)", "Count", "Ratio", "Order Date", "Event Time",
                   "Naive Time", "Clock", "Elapsed", "Active", "Tier", "Notes"))
  df <- v$to_data_frame()
  expect_true(is.numeric(df[["Amount (EUR)"]]))
  expect_true(is.integer(df[["Count"]]))
  expect_true(is.numeric(df[["Ratio"]]))
  expect_s3_class(df[["Order Date"]], "Date")
  expect_s3_class(df[["Event Time"]], "POSIXct")
  expect_equal(attr(df[["Event Time"]], "tzone"), "Europe/Amsterdam")
  expect_s3_class(df[["Naive Time"]], "POSIXct")
  expect_equal(attr(df[["Naive Time"]], "tzone"), "UTC")
  expect_s3_class(df[["Clock"]], "hms")
  expect_s3_class(df[["Elapsed"]], "difftime")
  expect_true(is.logical(df[["Active"]]))
  expect_true(is.ordered(df[["Tier"]]))
  expect_equal(levels(df[["Tier"]]), c("Gold", "Silver", "Bronze"))
  expect_equal(jasp_factor_levels(df[["Tier"]]), c("Gold", "Silver", "Bronze"))
  expect_equal(jasp_factor_levels(df[["Order Date"]]), c("2026-01-15", "2026-02-01", "2026-03-20"))
  expect_true(is.character(df[["Notes"]]))

  # Projection enforcement on DatasetView$column_meta
  sub <- ds$select(c("Order Date"))
  expect_equal(sub$column_meta("Order Date")$data_type, "date")
  expect_error(sub$column_meta("Count"), class = "jasp_projection_error")
})

test_that("column_meta works on ds2 and av2 manifests and jasp_column emits formatSpec JSON", {
  td <- tempfile("jasp_meta_man_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  tok_rev <- jaspNg:::.d11_encode_name("Revenue")
  blob_path <- file.path(td, "rev.arrow")
  arrow::write_feather(
    arrow::arrow_table(
      c0 = arrow::Array$create(c(100.25, 250.50))$cast(arrow::decimal128(38L, 6L)),
      schema = arrow::schema(arrow::field(
        "c0", arrow::decimal128(38L, 6L),
        metadata = list("jasp:semantic" = "currency", "jasp:currency_code" = "USD", "jasp:decimals" = "2")
      ))
    ),
    blob_path,
    compression = "uncompressed"
  )

  # ds2 manifest
  ds2_path <- file.path(td, "rev_0.json")
  writeLines(jsonlite::toJSON(list(
    format_version = "ds2",
    dataset_uid = "u-1",
    row_rev = 0L,
    rows = 2L,
    columns = list(list(
      name = tok_rev,
      display_name = "Revenue",
      level = "scale",
      arrow_type = "decimal128",
      decimal_scale = 6L,
      semantic = "currency",
      currency_code = "USD",
      decimals = 2L,
      col_rev = 1L,
      blob = "rev.arrow",
      blob_col = "c0"
    ))
  ), auto_unbox = TRUE), ds2_path)
  ds2 <- jasp_dataset(ds2_path)
  m_ds2 <- ds2$column_meta("Revenue")
  expect_equal(m_ds2$data_type, "decimal")
  expect_equal(m_ds2$decimal_scale, 6L)
  expect_equal(m_ds2$semantic, "currency")
  expect_equal(m_ds2$currency_code, "USD")

  # av2 manifest
  av2_path <- file.path(td, "view.json")
  writeLines(jsonlite::toJSON(list(
    format_version = "av2",
    rows = 2L,
    row_mask_hash = "rmh",
    token_map = stats::setNames(list("Revenue"), tok_rev),
    col_hashes = stats::setNames(list("h1"), tok_rev),
    columns = list(list(
      field = tok_rev,
      token = tok_rev,
      as = "scale",
      path = normalizePath(blob_path, winslash = "/"),
      blob_col = "c0"
    ))
  ), auto_unbox = TRUE), av2_path)
  av2 <- jasp_dataset(av2_path)
  m_av2 <- av2$column_meta("Revenue")
  expect_equal(m_av2$data_type, "decimal")
  expect_equal(m_av2$semantic, "currency")
  expect_equal(m_av2$currency_code, "USD")
  expect_equal(m_av2$decimals, 2L)

  # jasp_format_spec_from_meta & jasp_column / jasp_col formatSpec JSON emission
  fspec <- jasp_format_spec_from_meta(m_ds2)
  expect_equal(fspec$kind, "currency")
  expect_equal(fspec$currencyCode, "USD")
  expect_equal(fspec$currencySymbol, "$")
  expect_equal(fspec$decimals, 2L)

  expect_null(jasp_format_spec_from_meta(list(
    name = "x", display_name = "X", measure = "scale", data_type = "float64", semantic = NULL
  )))

  rep <- jasp_report()
  rep$table(
    "t1", "Formatted Summary",
    columns = list(
      jasp_column("rev", "Revenue", "number", format_spec = fspec),
      jasp_col("dt", "Date", "string", format_spec = list(kind = "date", date_format = "iso")),
      jasp_col("dur", "Elapsed", "number", format_spec = list(kind = "duration", duration_unit = "h"))
    ),
    rows = list(list(
      rev = 1234.56,
      dt = as.Date("2026-12-24"),
      dur = as.difftime(2, units = "hours")
    ))
  )
  doc <- rep$to_document()
  parsed <- expect_valid_document(doc)
  cols <- parsed$nodes[[1L]]$columns
  expect_equal(cols[[1L]]$formatSpec$kind, "currency")
  expect_equal(cols[[1L]]$formatSpec$currencyCode, "USD")
  expect_equal(cols[[1L]]$formatSpec$currencySymbol, "$")
  expect_equal(cols[[2L]]$formatSpec$kind, "date")
  expect_equal(cols[[2L]]$formatSpec$dateFormat, "iso")
  expect_equal(cols[[3L]]$formatSpec$kind, "duration")
  expect_equal(cols[[3L]]$formatSpec$durationUnit, "h")
  expect_equal(parsed$nodes[[1L]]$rows[[1L]]$dt, "2026-12-24")
  expect_equal(parsed$nodes[[1L]]$rows[[1L]]$dur, 7200000000)

  # Zero-copy hardlinked bg_*.arrow blob: empty Arrow field metadata, jasp:* lives in entry$metadata
  bg_blob <- file.path(td, "bg_base.arrow")
  bg_tbl <- arrow::arrow_table(c0 = arrow::Array$create(c(12.34), type = arrow::decimal128(38L, 6L)))
  arrow::write_feather(bg_tbl, bg_blob, compression = "uncompressed")
  av2_bg_path <- file.path(td, "view_bg.json")
  writeLines(jsonlite::toJSON(list(
    format_version = "av2",
    view_id = "v-bg",
    base_revision = 0L,
    dataset_id = "ds-1",
    rows = 1L,
    token_map = stats::setNames(list("Amount EUR"), tok_rev),
    columns = list(list(
      field = paste0(tok_rev, "_scale"),
      token = tok_rev,
      as = "scale",
      path = bg_blob,
      blob_col = "c0",
      metadata = list(
        `jasp:display_name` = "Amount EUR",
        `jasp:type` = "scale",
        `jasp:semantic` = "currency",
        `jasp:currency_code` = "EUR",
        `jasp:decimals` = "2"
      )
    ))
  ), auto_unbox = TRUE), av2_bg_path)
  av2_bg <- jasp_dataset(av2_bg_path)
  m_bg <- av2_bg$column_meta(tok_rev)
  expect_equal(m_bg$data_type, "decimal")
  expect_equal(m_bg$semantic, "currency")
  expect_equal(m_bg$currency_code, "EUR")
  expect_equal(m_bg$decimals, 2L)
})
