test_that("monolithic Feather dataset computes column-granular fingerprints and enforces projection", {
  td <- tempfile("jasp_data_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df1 <- data.frame(a = c(1, 2, 3), b = c(10, 20, 30), c = c("x", "y", "z"), stringsAsFactors = FALSE)
  df2 <- data.frame(a = c(1, 2, 3), b = c(99, 20, 30), c = c("x", "y", "z"), stringsAsFactors = FALSE)
  p1 <- file.path(td, "d1.arrow")
  p2 <- file.path(td, "d2.arrow")
  ds1 <- jasp_dataset_from_df(df1, p1, dataset_id = "ds-1")
  ds2 <- jasp_dataset_from_df(df2, p2, dataset_id = "ds-1")

  expect_equal(ds1$num_rows, 3L)
  expect_equal(ds1$num_cols, 3L)

  # Selecting unchanged columns yields IDENTICAL fingerprint even when column `b` changed!
  v1_ac <- ds1$select(c("a", "c"))
  v2_ac <- ds2$select(c("c", "a"))  # order-independent!
  expect_equal(v1_ac$fingerprint, v2_ac$fingerprint)

  # Selecting modified column `b` yields DIFFERENT fingerprint
  expect_false(identical(ds1$select("b")$fingerprint, ds2$select("b")$fingerprint))
  expect_false(identical(ds1$fingerprint, ds2$fingerprint))

  # Projection enforcement: selecting column outside view fails with jasp_projection_error
  expect_error(v1_ac$select("b"), class = "jasp_projection_error")
  # Sub-projection within view works
  v1_a <- v1_ac$select("a")
  expect_equal(v1_a$columns, "a")
  out_df <- v1_a$to_data_frame(include_row_id = TRUE)
  expect_equal(names(out_df), c("__row_id", "a"))
  expect_equal(out_df[["__row_id"]], c(0L, 1L, 2L))
  expect_equal(out_df[["a"]], c(1, 2, 3))
})

test_that("av2 view manifest supports clumped blobs, base_row_ids, and O(1) manifest fingerprinting", {
  td <- tempfile("jasp_av2_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  blob1 <- normalizePath(file.path(td, "blob1.arrow"), winslash = "/", mustWork = FALSE)
  blob2 <- normalizePath(file.path(td, "blob2.arrow"), winslash = "/", mustWork = FALSE)
  br_blob <- normalizePath(file.path(td, "base_row.arrow"), winslash = "/", mustWork = FALSE)

  arrow::write_feather(arrow::arrow_table(
    jasp_enc_hex_78_end = c(10.0, 20.0, 30.0),
    jasp_enc_hex_79_end = c(1.0, 2.0, 3.0)
  ), blob1, compression = "uncompressed")
  arrow::write_feather(arrow::arrow_table(
    jasp_enc_hex_67_end = c("A", "B", "A")
  ), blob2, compression = "uncompressed")
  arrow::write_feather(arrow::arrow_table(
    `__base_row` = arrow::Array$create(c(2L, 5L, 9L), type = arrow::int32())
  ), br_blob, compression = "uncompressed")

  av2_path <- file.path(td, "view.av2")
  manifest <- list(
    format_version = "av2",
    rows = 3L,
    base_rows = 10L,
    base_row_rev = 4L,
    base_row_path = br_blob,
    base_row_column = "__base_row",
    row_mask_hash = "rmh-001",
    token_map = list(
      jasp_enc_hex_78_end = "x",
      jasp_enc_hex_79_end = "y",
      jasp_enc_hex_67_end = "g"
    ),
    col_hashes = list(
      jasp_enc_hex_78_end = "h-x",
      jasp_enc_hex_79_end = "h-y",
      jasp_enc_hex_67_end = "h-g"
    ),
    columns = list(
      list(field = "jasp_enc_hex_78_end", token = "jasp_enc_hex_78_end", path = blob1, blob_col = "jasp_enc_hex_78_end"),
      list(field = "jasp_enc_hex_79_end", token = "jasp_enc_hex_79_end", path = blob1, blob_col = "jasp_enc_hex_79_end"),
      list(field = "jasp_enc_hex_67_end", token = "jasp_enc_hex_67_end", path = blob2, blob_col = "jasp_enc_hex_67_end")
    )
  )
  writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE), av2_path)

  ds <- jasp_dataset(av2_path, dataset_id = "ds-1", filter_hash = "flt-abc")
  expect_equal(ds$dataset_id, "ds-1")
  expect_equal(ds$num_rows, 3L)
  expect_equal(ds$base_rows, 10L)
  expect_equal(ds$base_row_rev, 4L)
  expect_equal(ds$display_name("jasp_enc_hex_78_end"), "x")
  expect_equal(ds$display_name("jasp_enc_hex_79_end"), "y")
  expect_equal(ds$display_name("jasp_enc_hex_67_end"), "g")
  expect_equal(ds$display_columns, c("x", "y", "g"))

  # Alias resolution: both encoded token and decoded display name resolve cleanly
  v <- ds$select(c("jasp_enc_hex_78_end", "g"))
  df <- v$to_data_frame(include_row_id = TRUE)
  expect_equal(df[["__row_id"]], c(2L, 5L, 9L))
  expect_equal(df[["jasp_enc_hex_78_end"]], c(10, 20, 30))
  expect_equal(df[["g"]], c("A", "B", "A"))
  expect_equal(v$base_row_ids(), c(2L, 5L, 9L))

  # Verify exact BLAKE3 manifest formula matches spec
  expected_fp <- jasp_blake3_chunks(list(
    "jasp-data-v1", as.raw(0L),
    "ds-1", as.raw(0L),
    "rmh-001", as.raw(0L),
    "flt-abc", as.raw(0L),
    "jasp_enc_hex_78_end=h-x", as.raw(0L)
  ))
  expect_equal(ds$select("jasp_enc_hex_78_end")$fingerprint, expected_fp)
})

test_that("ds2 dataset manifest computes O(1) jasp-baserow-v1 / jasp-basecol-v1 BLAKE3 fingerprints", {
  td <- tempfile("jasp_ds2_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  blob <- file.path(td, "score.arrow")
  arrow::write_feather(arrow::arrow_table(Score = c(1.5, 2.5)), blob, compression = "uncompressed")
  ds2_path <- file.path(td, "base.ds2")
  writeLines(jsonlite::toJSON(list(
    format_version = "ds2",
    dataset_uid = "uid-99",
    row_rev = 5L,
    rows = 2L,
    columns = list(list(
      name = "Score",
      display_name = "Score",
      blob = "score.arrow",
      blob_col = "Score",
      arrow_type = "double",
      level = "scale",
      col_rev = 3L
    ))
  ), auto_unbox = TRUE), ds2_path)

  ds <- jasp_dataset(ds2_path, dataset_id = "ds-base")
  expect_equal(ds$dataset_id, "ds-base")
  expect_equal(ds$num_rows, 2L)
  expect_equal(ds$base_row_rev, 5L)
  expect_equal(ds$select("Score")$to_data_frame(include_row_id = TRUE)[["__row_id"]], c(0L, 1L))

  exp_row_h <- jasp_blake3_chunks(list("jasp-baserow-v1", as.raw(0L), "uid-99", as.raw(0L), "5"))
  exp_col_h <- jasp_blake3_chunks(list(
    "jasp-basecol-v1", as.raw(0L), "uid-99", as.raw(0L), "5", as.raw(0L),
    "Score", as.raw(0L), "double", as.raw(0L), "scale", as.raw(0L), "3"
  ))
  exp_fp <- jasp_blake3_chunks(list(
    "jasp-data-v1", as.raw(0L), "ds-base", as.raw(0L),
    exp_row_h, as.raw(0L), "", as.raw(0L),
    "Score=", exp_col_h, as.raw(0L)
  ))
  expect_equal(ds$select("Score")$fingerprint, exp_fp)
})

test_that("D11 single-pass token decoder decodes hex tokens safely and preserves structural keys", {
  tok_score <- jaspNg:::.d11_encode_name("Score (A+B)")
  tok_group <- jaspNg:::.d11_encode_name("Group")
  expect_true(endsWith(tok_score, "_end"))
  expect_equal(decode_jasp_token(tok_score), "Score (A+B)")
  expect_equal(decode_jasp_token(paste0(tok_score, "_scale")), "Score (A+B)")
  expect_equal(decode_jasp_token(tok_group), "Group")
  expect_null(decode_jasp_token("jasp_enc_hex_61"))
  expect_null(decode_jasp_token("plain_col"))

  td <- tempfile("jasp_d11_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  enc <- jasp_make_encoded_dataset(
    data.frame(`Score (A+B)` = 1:3, Group = c("a", "b", "a"), check.names = FALSE),
    td
  )
  ds <- enc$dataset
  ts <- enc$display_to_token[["Score (A+B)"]]
  tg <- enc$display_to_token[["Group"]]

  # `_end` terminator allows decoding even when R concatenates hex-starting levels (`0`, `female`)
  expect_equal(ds$decode_text(paste0(tg, "0 - ", tg, "1")), "Group0 - Group1")
  expect_equal(ds$decode_text(paste0(tg, "female")), "Groupfemale")
  expect_equal(ds$decode_text(paste0(ts, "_scale")), "Score (A+B)")

  # Structural keys (id, key, field, url, ...) must stay untouched while user labels/rows decode
  tree <- list(
    id = paste0("plot_", ts),
    title = paste("Plot of", ts, "by", tg),
    spec = list(
      data = list(url = paste0(ts, ".arrow")),
      encoding = list(
        x = list(field = ts, title = ts),
        y = list(field = tg, title = tg)
      )
    )
  )
  decoded <- ds$decode_result_tree(tree)
  expect_equal(decoded$id, paste0("plot_", ts))
  expect_equal(decoded$title, "Plot of Score (A+B) by Group")
  expect_equal(decoded$spec$data$url, paste0(ts, ".arrow"))
  expect_equal(decoded$spec$encoding$x$field, ts)
  expect_equal(decoded$spec$encoding$x$title, "Score (A+B)")
  expect_equal(decoded$spec$encoding$y$title, "Group")
})

test_that("jasp_factor_levels, jasp_safe_lookup, and jasp_slug_id / report ID hygiene work cleanly", {
  # jasp_factor_levels preserves non-alphabetical factor levels and numeric sort
  f <- factor(c("Zebra", "Alpha", NA), levels = c("Zebra", "Middle", "Alpha"))
  expect_equal(jasp_factor_levels(f), c("Zebra", "Alpha"))
  expect_equal(jasp_factor_levels(f, observed_only = FALSE), c("Zebra", "Middle", "Alpha"))
  expect_equal(jasp_factor_levels(c(10, 2, 1, NA, 2)), c("1", "2", "10"))
  expect_equal(jasp_factor_levels(c("b", "a", "c", NA)), c("a", "b", "c"))

  # jasp_safe_lookup works on both named atomic vectors and named lists without OOB errors
  vmap <- c(a = "Alpha", b = "Beta")
  expect_equal(jasp_safe_lookup(vmap, "a"), "Alpha")
  expect_equal(jasp_safe_lookup(vmap, "missing"), "missing")
  expect_equal(jasp_safe_lookup(vmap, "missing", default = "Fallback"), "Fallback")
  expect_equal(jasp_safe_lookup(list(x = 10, y = NULL), "x"), 10)
  expect_equal(jasp_safe_lookup(list(x = 10, y = NULL), "y", default = 0), 0)
  expect_equal(jasp_safe_lookup(NULL, "z"), "z")

  # jasp_slug_id cleans D11 tokens deterministically & avoids collisions on stripped punctuation
  expect_equal(jasp_slug_id("plots/qq_residuals"), "plots/qq_residuals")
  tok_plain <- jaspNg:::.d11_encode_name("contNormal")
  expect_equal(jasp_slug_id(paste0("qq_", tok_plain)), "qq_contNormal")

  tok_pct <- jaspNg:::.d11_encode_name("My Score (%)")
  tok_usd <- jaspNg:::.d11_encode_name("My Score ($)")
  s_pct <- jasp_slug_id(paste0("tbl/", tok_pct))
  s_usd <- jasp_slug_id(paste0("tbl/", tok_usd))
  expect_true(startsWith(s_pct, "tbl/My_Score_") && !grepl("jasp_enc_hex_", s_pct, fixed = TRUE))
  expect_true(startsWith(s_usd, "tbl/My_Score_") && !grepl("jasp_enc_hex_", s_usd, fixed = TRUE))
  expect_false(identical(s_pct, s_usd))

  # jasp_report auto-slugs node$id and expect_no_leaked_tokens enforces check_ids = TRUE
  rep <- jasp_report()
  p_node <- rep$pending(paste0("plot/", tok_plain), node_type = "plot")
  expect_equal(p_node$id, "plot/contNormal")
  rep$plot(paste0("plot/", tok_plain), "Plot", list(mark = "point", data = list(values = list())))
  doc <- rep$to_document()
  expect_equal(length(doc$nodes), 1L)
  expect_equal(doc$nodes[[1L]]$id, "plot/contNormal")
  expect_true(expect_no_leaked_tokens(doc, check_ids = TRUE))

  bad_doc <- list(nodes = list(list(type = "text", id = paste0("bad/", tok_plain), content = "ok")))
  expect_error(expect_no_leaked_tokens(bad_doc, check_ids = TRUE), "Leaked D11 token")
  expect_true(expect_no_leaked_tokens(bad_doc, check_ids = FALSE))
})

test_that("jasp_check catches QML RadioButtonGroup / DropDown enum mismatches", {
  td <- tempfile("jasp_check_enum_")
  ui_dir <- file.path(td, "EnumMod")
  dir.create(file.path(ui_dir, "qml"), recursive = TRUE)
  dir.create(file.path(ui_dir, "icons"), recursive = TRUE)
  writeLines('{"name":"EnumMod","version":"0.1.0","runtime":"r-ng","analyses":["Demo"]}',
             file.path(ui_dir, "jasp-module.json"))
  writeLines('Description { Analysis { title: "Demo"; func: "Demo" } }',
             file.path(ui_dir, "Description.qml"))
  writeLines(c(
    'Form {',
    '  RadioButtonGroup {',
    '    name: "method"',
    '    RadioButton { value: "enter"; label: "Enter" }',
    '    RadioButton { value: "backward"; label: "Backward" }',
    '  }',
    '}'
  ), file.path(ui_dir, "qml", "Demo.qml"))
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  opts <- jasp_options(method = opt_enum(c("forcedEntry", "backward"), default = "forcedEntry"))
  an <- jasp_analysis(name = "Demo", options = opts, input_mode = "none") %jasp% function(opts) jasp_report()
  mod <- jasp_module("EnumMod", version = "0.1.0", analyses = list(Demo = an), ui_dir = ui_dir)
  warns <- jasp_check(mod, check_qml_options = TRUE)
  expect_true(any(grepl("method.*enter.*forcedEntry", warns)))
})
