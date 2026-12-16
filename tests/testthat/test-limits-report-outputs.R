test_that("declarative step limits and report$optional() produce structured limit callouts and respect limitOverrides", {
  td <- tempfile("jasp_lim_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  expensive_plot <- jasp_step(name = "expensive_plot", limit_id = "plots/big", max_rows = 5L) %jasp% function(view) {
    df <- view$to_data_frame()
    list(n = nrow(df))
  }

  Opts <- jasp_options(var = opt_var())
  an <- jasp_analysis(name = "LimDemo", options = Opts) %jasp% function(data, opts) {
    report <- jasp_report()
    v <- data$select(opts$var)
    report$table("summary", "Summary",
                 columns = list(jasp_col("n", "N", "int")),
                 rows = list(list(n = v$num_rows)))
    report$optional("plots/big", function() {
      res <- expensive_plot(v)
      report$text("plots/big", paste("Rendered", res$n))
    }, title = "Expensive Plot")
    report
  }

  df <- data.frame(x = seq_len(10L))
  ds <- jasp_dataset_from_df(df, file.path(td, "big.arrow"))

  # Without override: optional block emits warning callout with limitInfo
  r1 <- jasp_run_analysis(an, ds, list(var = "x"))
  expect_equal(r1$document$status, "complete")
  expect_equal(length(r1$document$nodes), 2L)
  callout <- r1$document$nodes[[2L]]
  expect_equal(callout$type, "callout")
  expect_equal(callout$id, "plots/big")
  expect_equal(callout$level, "warning")
  expect_equal(callout$limitInfo$stepId, "plots/big")
  expect_equal(callout$limitInfo$metric, "rows")
  expect_equal(callout$limitInfo$actual, 10L)
  expect_equal(callout$limitInfo$limit, 5L)
  expect_true(callout$limitInfo$overridable)

  # With specific override for "plots/big": runs normally!
  r2 <- jasp_run_analysis(an, ds, list(var = "x"), limit_overrides = "plots/big")
  expect_equal(r2$document$nodes[[2L]]$type, "text")
  expect_equal(r2$document$nodes[[2L]]$content, "Rendered 10")

  # With wildcard "*" override: runs normally!
  r3 <- jasp_run_analysis(an, ds, list(var = "x"), limit_overrides = "*")
  expect_equal(r3$document$nodes[[2L]]$type, "text")
})

test_that("jasp_to_json enforces RFC 8259 hygiene and report externalizes large Vega-Lite datasets to uncompressed Arrow IPC", {
  td <- tempfile("jasp_json_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # RFC 8259: NaN/Inf/-Inf become JSON strings "NaN"/"Inf"/"-Inf" (never bare invalid literals!),
  # NA becomes JSON null, I() single-element stays JSON array.
  raw_obj <- list(a = NaN, b = Inf, c = -Inf, d = NA_real_, arr = I(list(1L)), ok = 3.5)
  txt <- jasp_to_json(raw_obj)
  expect_false(grepl(":(NaN|Infinity|-Infinity)\\b", txt))
  expect_true(grepl('"arr":\\[1\\]', txt))
  parsed <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  expect_equal(parsed$a, "NaN")
  expect_equal(parsed$b, "Inf")
  expect_equal(parsed$c, "-Inf")
  expect_null(parsed$d)
  expect_equal(parsed$arr, list(1L))
  expect_equal(parsed$ok, 3.5)

  # Test lazy Vega-Lite Arrow IPC sidecar externalization using threshold env override
  old_min <- Sys.getenv("JASP_PLOT_ARROW_MIN_ROWS", unset = NA_character_)
  Sys.setenv(JASP_PLOT_ARROW_MIN_ROWS = "5")
  on.exit({
    if (is.na(old_min)) Sys.unsetenv("JASP_PLOT_ARROW_MIN_ROWS")
    else Sys.setenv(JASP_PLOT_ARROW_MIN_ROWS = old_min)
  }, add = TRUE)

  df_big <- data.frame(x = seq_len(10L), y = stats::rnorm(10L), `_row_id` = seq.int(0L, 9L), check.names = FALSE)
  spec <- list(
    `$schema` = "https://vega.github.io/schema/vega-lite/v6.json",
    data = structure(list(values = df_big), class = "jasp_vl_lazy_data"),
    mark = "point",
    encoding = list(x = list(field = "x", type = "quantitative"), y = list(field = "y", type = "quantitative"))
  )

  rep <- jasp_report(output_dir = td)
  rep$plot("plots/scatter", "Scatter", spec)
  doc <- rep$to_document()
  pnode <- doc$nodes[[1L]]
  expect_equal(pnode$spec$data$format$type, "arrow")
  expect_true(grepl("^plotdata_.*\\.arrow$", pnode$spec$data$url))

  sidecar_path <- file.path(td, pnode$spec$data$url)
  expect_true(file.exists(sidecar_path))
  tbl <- arrow::read_feather(sidecar_path)
  expect_equal(nrow(tbl), 10L)
  expect_true("_row_id" %in% names(tbl))
})

test_that("report$output_column and report$output_dataset write spec-compliant Arrow files with metadata and hashes", {
  td <- tempfile("jasp_out_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  rep <- jasp_report(output_dir = td)

  # Dense factor column -> Arrow string with jasp:type="nominal" & jasp:levels metadata
  fac <- factor(c("ctrl", "trt", "ctrl"), levels = c("ctrl", "trt"))
  rep$output_column(
    key = "group_out",
    name = "GroupOut",
    values = fac,
    target = "ds-1",
    column_type = "nominal",
    description = "Predicted group"
  )

  # Sparse residual column with explicit row_ids
  rep$output_column(
    key = "resid",
    name = "Resid",
    values = c(0.1, -0.2),
    target = "ds-1",
    row_ids = c(2L, 5L),
    column_type = "scale"
  )

  # Derived dataset output
  rep$output_dataset(
    key = "joined_ds",
    title = "Joined Table",
    data = data.frame(id = 1:4, score = c(1.1, 2.2, 3.3, 4.4))
  )

  doc <- rep$to_document()
  outs <- rep$data_outputs()
  expect_equal(length(outs$columns), 2L)
  expect_equal(length(outs$datasets), 1L)

  # Check column 1 (dense factor)
  c1 <- outs$columns[[1L]]
  expect_equal(c1$output_key, "group_out")
  expect_equal(c1$display_name, "GroupOut")
  expect_equal(c1$target_dataset_id, "ds-1")
  expect_equal(nchar(c1$content_hash), 64L)
  p1 <- file.path(td, c1$staging_path)
  expect_true(file.exists(p1))
  tbl1 <- arrow::read_feather(p1, as_data_frame = FALSE)
  expect_equal(tbl1$schema$GetFieldByName("value")$metadata[["jasp:type"]], "nominal")
  expect_equal(jsonlite::fromJSON(tbl1$schema$GetFieldByName("value")$metadata[["jasp:levels"]]), c("ctrl", "trt"))

  # Check column 2 (sparse with __row_id)
  c2 <- outs$columns[[2L]]
  expect_equal(c2$row_id_column, "__row_id")
  p2 <- file.path(td, c2$staging_path)
  tbl2 <- arrow::read_feather(p2)
  expect_equal(names(tbl2), c("__row_id", "value"))
  expect_equal(tbl2[["__row_id"]], c(2L, 5L))

  # Check output_dataset + preview card emitted
  d1 <- outs$datasets[[1L]]
  expect_equal(d1$output_key, "joined_ds")
  expect_equal(d1$title, "Joined Table")
  expect_true(file.exists(file.path(td, d1$staging_path)))
  expect_valid_document(doc)
})
