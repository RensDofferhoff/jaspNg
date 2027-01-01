# Comprehensive unit tests for sandbox guards, strict numeric coercion, table cell
# sanitizers, multi-dataset resolution, output column emission, CRAN model term
# decoding, and chunked artifact dataset round-trips.

test_that("jasp_with_sandbox_guards scopes mc.cores, isolates null graphics device, and prevents Rplots.pdf", {
  td <- tempfile("jasp_sandbox_dev_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  old_wd <- getwd()
  setwd(td)
  on.exit(setwd(old_wd), add = TRUE)

  # 1. mc.cores scoping: unset -> 1L -> restored unset; preset 4L -> 1L -> restored 4L
  old_mc_outer <- options(mc.cores = NULL)
  on.exit(options(old_mc_outer), add = TRUE)

  expect_null(getOption("mc.cores"))
  seen_mc <- jasp_with_sandbox_guards(getOption("mc.cores"), single_core = TRUE, null_device = FALSE)
  expect_identical(seen_mc, 1L)
  expect_null(getOption("mc.cores"))

  options(mc.cores = 4L)
  seen_mc2 <- jasp_with_sandbox_guards(getOption("mc.cores"), single_core = TRUE, null_device = FALSE)
  expect_identical(seen_mc2, 1L)
  expect_identical(getOption("mc.cores"), 4L)

  seen_mc_off <- jasp_with_sandbox_guards(getOption("mc.cores"), single_core = FALSE, null_device = FALSE)
  expect_identical(seen_mc_off, 4L)

  # 2. Null device prevents Rplots.pdf leak even when base graphics plots are invoked
  devs_before <- grDevices::dev.list()
  res_plot <- jasp_with_sandbox_guards({
    graphics::plot.new()
    graphics::rect(0, 0, 1, 1)
    list(dev = as.integer(grDevices::dev.cur()), ok = TRUE)
  }, single_core = TRUE, null_device = TRUE)
  expect_true(res_plot$ok)
  expect_gt(res_plot$dev, 1L)
  expect_identical(grDevices::dev.list(), devs_before)
  expect_false(file.exists(file.path(td, "Rplots.pdf")))

  # 3. Caller's open device is preserved and restored (never closed by guard!)
  grDevices::pdf(file = NULL)
  caller_dev <- as.integer(grDevices::dev.cur())
  on.exit({
    if (caller_dev %in% as.integer(grDevices::dev.list())) {
      try(grDevices::dev.off(which = caller_dev), silent = TRUE)
    }
  }, add = TRUE)

  inner_info <- jasp_with_sandbox_guards({
    d1 <- as.integer(grDevices::dev.cur())
    d2 <- jasp_with_sandbox_guards({
      graphics::plot.new()
      as.integer(grDevices::dev.cur())
    }, null_device = TRUE)
    # After inner guard exits, outer guard's null device must be active again
    d1_after <- as.integer(grDevices::dev.cur())
    list(d1 = d1, d2 = d2, d1_after = d1_after)
  }, null_device = TRUE)

  expect_true(inner_info$d1 != caller_dev)
  expect_true(inner_info$d2 != inner_info$d1)
  expect_identical(inner_info$d1_after, inner_info$d1)
  expect_identical(as.integer(grDevices::dev.cur()), caller_dev)
  expect_true(caller_dev %in% as.integer(grDevices::dev.list()))
  expect_false(inner_info$d1 %in% as.integer(grDevices::dev.list()))
  expect_false(inner_info$d2 %in% as.integer(grDevices::dev.list()))
  expect_false(file.exists(file.path(td, "Rplots.pdf")))

  # 4. Cleanup still restores mc.cores and caller device on error
  expect_error(
    jasp_with_sandbox_guards({
      expect_identical(getOption("mc.cores"), 1L)
      stop("boom inside sandbox")
    }, single_core = TRUE, null_device = TRUE),
    "boom inside sandbox"
  )
  expect_identical(getOption("mc.cores"), 4L)
  expect_identical(as.integer(grDevices::dev.cur()), caller_dev)
})

test_that("jasp_with_sandbox_guards quiet mode suppresses stdout/messages, handles NULL/invisible/errors, and preserves lexical scope", {
  # Suppresses stdout and messages while returning value
  captured_outer <- utils::capture.output(
    out_val <- expect_no_message(
      jasp_with_sandbox_guards({
        cat("stdout noise\n")
        print(1:3)
        message("diagnostic message")
        list(ans = 42L)
      }, null_device = FALSE, quiet = TRUE)
    ),
    type = "output"
  )
  expect_identical(captured_outer, character(0))
  expect_identical(out_val, list(ans = 42L))

  # Returns NULL cleanly when expr evaluates to NULL
  vis_null <- withVisible(jasp_with_sandbox_guards({
    cat("quiet null\n")
    NULL
  }, null_device = FALSE, quiet = TRUE))
  expect_null(vis_null$value)
  expect_true(vis_null$visible)

  # Preserves invisible() return value and visibility flag
  vis_inv <- withVisible(jasp_with_sandbox_guards({
    cat("quiet invisible\n")
    invisible(99L)
  }, null_device = FALSE, quiet = TRUE))
  expect_identical(vis_inv$value, 99L)
  expect_false(vis_inv$visible)

  vis_inv_null <- withVisible(jasp_with_sandbox_guards({
    invisible(NULL)
  }, null_device = FALSE, quiet = TRUE))
  expect_null(vis_inv_null$value)
  expect_false(vis_inv_null$visible)

  # Propagates errors cleanly and releases sink without leaking output redirection
  expect_error(
    jasp_with_sandbox_guards({
      cat("before error\n")
      stop("quiet failure")
    }, null_device = FALSE, quiet = TRUE),
    "quiet failure"
  )
  expect_identical(sink.number(), 0L)

  # Caller-frame lexical scoping (even with shadowed internal variable names)
  run_scoped <- function(q_flag, sw_flag = FALSE) {
    expr <- 10
    single_core <- 20
    null_device <- 30
    quiet <- 40
    suppress_warnings <- 5
    res_box <- 50
    vis <- 60
    val <- jasp_with_sandbox_guards({
      if (q_flag) {
        cat("shadowed stdout\n")
        message("shadowed message")
      }
      if (sw_flag) {
        warning("shadowed warning")
      }
      side <- expr + single_core + null_device + quiet + suppress_warnings + res_box + vis
      side * 2
    }, single_core = TRUE, null_device = FALSE, quiet = q_flag, suppress_warnings = sw_flag)
    list(val = val, side = side)
  }
  s_quiet <- run_scoped(TRUE, FALSE)
  expect_identical(s_quiet$side, 215)
  expect_identical(s_quiet$val, 430)
  s_loud <- run_scoped(FALSE, FALSE)
  expect_identical(s_loud$side, 215)
  expect_identical(s_loud$val, 430)
  s_sw_loud <- expect_no_warning(run_scoped(FALSE, TRUE))
  expect_identical(s_sw_loud$side, 215)
  expect_identical(s_sw_loud$val, 430)
  s_sw_quiet <- expect_no_warning(run_scoped(TRUE, TRUE))
  expect_identical(s_sw_quiet$side, 215)
  expect_identical(s_sw_quiet$val, 430)
})

test_that("jasp_with_sandbox_guards suppress_warnings suppresses warnings while preserving NULL, visibility, scope, and errors", {
  # Default suppress_warnings = FALSE lets warnings propagate (both quiet = FALSE and quiet = TRUE)
  expect_warning(
    res_w1 <- jasp_with_sandbox_guards({
      warning("kept warning loud")
      11L
    }, null_device = FALSE, quiet = FALSE, suppress_warnings = FALSE),
    "kept warning loud"
  )
  expect_identical(res_w1, 11L)

  expect_warning(
    res_w2 <- jasp_with_sandbox_guards({
      cat("muted stdout\n")
      warning("kept warning quiet")
      12L
    }, null_device = FALSE, quiet = TRUE, suppress_warnings = FALSE),
    "kept warning quiet"
  )
  expect_identical(res_w2, 12L)

  # suppress_warnings = TRUE suppresses warnings without suppressing stdout/messages when quiet = FALSE
  captured_loud <- utils::capture.output(
    expect_message(
      res_sw_loud <- expect_no_warning(
        jasp_with_sandbox_guards({
          cat("visible stdout\n")
          message("visible message")
          warning("suppressed warning loud")
          list(ok = TRUE)
        }, null_device = FALSE, quiet = FALSE, suppress_warnings = TRUE)
      ),
      "visible message"
    ),
    type = "output"
  )
  expect_identical(captured_loud, "visible stdout")
  expect_identical(res_sw_loud, list(ok = TRUE))

  # suppress_warnings = TRUE + quiet = TRUE suppresses stdout, messages, and warnings together
  captured_all <- utils::capture.output(
    res_sw_all <- expect_no_message(
      expect_no_warning(
        jasp_with_sandbox_guards({
          cat("hidden stdout\n")
          message("hidden message")
          warning("suppressed warning all")
          list(ok = 2L)
        }, null_device = FALSE, quiet = TRUE, suppress_warnings = TRUE)
      )
    ),
    type = "output"
  )
  expect_identical(captured_all, character(0))
  expect_identical(res_sw_all, list(ok = 2L))

  # Preserves NULL and visibility for both quiet = FALSE and quiet = TRUE
  for (q_flag in c(FALSE, TRUE)) {
    vis_null <- expect_no_warning(withVisible(jasp_with_sandbox_guards({
      warning("warn before NULL")
      NULL
    }, null_device = FALSE, quiet = q_flag, suppress_warnings = TRUE)))
    expect_null(vis_null$value)
    expect_true(vis_null$visible)

    vis_inv <- expect_no_warning(withVisible(jasp_with_sandbox_guards({
      warning("warn before invisible")
      invisible(77L)
    }, null_device = FALSE, quiet = q_flag, suppress_warnings = TRUE)))
    expect_identical(vis_inv$value, 77L)
    expect_false(vis_inv$visible)

    vis_inv_null <- expect_no_warning(withVisible(jasp_with_sandbox_guards({
      warning("warn before invisible NULL")
      invisible(NULL)
    }, null_device = FALSE, quiet = q_flag, suppress_warnings = TRUE)))
    expect_null(vis_inv_null$value)
    expect_false(vis_inv_null$visible)

    # Propagates errors cleanly (and restores mc.cores / sink) even with warnings emitted prior
    old_mc <- options(mc.cores = 3L)
    expect_no_warning(
      expect_error(
        jasp_with_sandbox_guards({
          warning("warn before stop")
          stop("hard error with suppress_warnings")
        }, single_core = TRUE, null_device = FALSE, quiet = q_flag, suppress_warnings = TRUE),
        "hard error with suppress_warnings"
      )
    )
    expect_identical(getOption("mc.cores"), 3L)
    expect_identical(sink.number(), 0L)
    options(old_mc)
  }
})

test_that("jasp_coerce_numeric validates types, ordinal labels, missing vs non-numeric text, Inf, and error modes", {
  # Standard numeric / integer / logical / temporal types
  expect_identical(jasp_coerce_numeric(c(1, 2.5, NA)), c(1, 2.5, NA_real_))
  expect_identical(jasp_coerce_numeric(c(1L, 2L, NA_integer_)), c(1, 2, NA_real_))
  expect_identical(jasp_coerce_numeric(c(TRUE, FALSE, NA)), c(1, 0, NA_real_))
  expect_identical(jasp_coerce_numeric(as.Date(c("1970-01-01", "1970-01-05"))), c(0, 4))
  ct <- as.POSIXct(c(0, 60), origin = "1970-01-01", tz = "UTC")
  expect_identical(jasp_coerce_numeric(ct), c(0, 60))
  expect_identical(jasp_coerce_numeric(as.POSIXlt(ct, tz = "UTC")), c(0, 60))
  expect_identical(jasp_coerce_numeric(as.difftime(c(5, 10), units = "secs")), c(5, 10))

  if (requireNamespace("bit64", quietly = TRUE)) {
    i64 <- bit64::as.integer64(c(10, -5, NA))
    res64 <- expect_no_warning(jasp_coerce_numeric(i64, error_mode = "list"))
    expect_true(res64$ok)
    expect_identical(res64$value, c(10, -5, NA_real_))
    expect_true(res64$has_missing)
    expect_null(res64$error)
  }

  # Empty / NULL inputs
  expect_identical(jasp_coerce_numeric(NULL), numeric(0))
  expect_identical(jasp_coerce_numeric(numeric(0)), numeric(0))
  empty_list <- jasp_coerce_numeric(character(0), allow_ordinal_labels = TRUE, error_mode = "list")
  expect_true(empty_list$ok)
  expect_identical(empty_list$value, numeric(0))
  expect_false(empty_list$has_missing)

  # Factor / character with numeric labels & true missing markers (NA, "", "NA", "NaN")
  f_ok <- ordered(c("10", " 2.5 ", "", " NA ", "NaN", NA), levels = c("NaN", " NA ", "", " 2.5 ", "10"))
  r_fac <- jasp_coerce_numeric(f_ok, label = "Rating", allow_ordinal_labels = TRUE, error_mode = "list")
  expect_true(r_fac$ok)
  expect_null(r_fac$error)
  expect_true(r_fac$has_missing)
  expect_equal(r_fac$value[1:2], c(10, 2.5))
  expect_true(all(is.na(r_fac$value[3:6])))
  expect_true(is.nan(r_fac$value[5L]))
  expect_false(is.nan(r_fac$value[3L]))

  # Rejects factor & character when allow_ordinal_labels = FALSE
  r_no_fac <- jasp_coerce_numeric(factor(c("1", "2")), label = "Score", allow_ordinal_labels = FALSE, error_mode = "list")
  expect_false(r_no_fac$ok)
  expect_null(r_no_fac$value)
  expect_true(grepl("Score", r_no_fac$error, fixed = TRUE))

  r_no_chr <- jasp_coerce_numeric(c("1", "2"), label = "TextCol", allow_ordinal_labels = FALSE, error_mode = "list")
  expect_false(r_no_chr$ok)
  expect_true(grepl("TextCol", r_no_chr$error, fixed = TRUE))

  # Empty factor/character still rejected when allow_ordinal_labels = FALSE
  expect_false(jasp_coerce_numeric(factor(character(0)), allow_ordinal_labels = FALSE, error_mode = "list")$ok)

  # Distinguishes invalid non-numeric text ("abc") from true missing
  r_bad_txt <- jasp_coerce_numeric(c("1", "", "NA", "abc", "xyz"), label = "Weight", error_mode = "list")
  expect_false(r_bad_txt$ok)
  expect_null(r_bad_txt$value)
  expect_true(r_bad_txt$has_missing)
  expect_true(grepl("Weight", r_bad_txt$error, fixed = TRUE))
  expect_true(grepl("abc", r_bad_txt$error, fixed = TRUE))

  # allow_na = FALSE rejects NA and NaN
  r_no_na <- jasp_coerce_numeric(c(1, NA, 3), label = "Height", allow_na = FALSE, error_mode = "list")
  expect_false(r_no_na$ok)
  expect_true(r_no_na$has_missing)
  expect_true(grepl("Height", r_no_na$error, fixed = TRUE))

  r_no_nan <- jasp_coerce_numeric(c(1, NaN, 3), label = "Height", allow_na = FALSE, error_mode = "list")
  expect_false(r_no_nan$ok)
  expect_true(r_no_nan$has_missing)

  # allow_inf enforcement (default FALSE)
  r_inf_rej <- jasp_coerce_numeric(c(1, Inf, -Inf), label = "Ratio", allow_inf = FALSE, error_mode = "list")
  expect_false(r_inf_rej$ok)
  expect_false(r_inf_rej$has_missing)
  expect_true(grepl("Ratio", r_inf_rej$error, fixed = TRUE))

  r_inf_ok <- jasp_coerce_numeric(c("1", "Inf", "-Inf"), label = "Ratio", allow_inf = TRUE, error_mode = "list")
  expect_true(r_inf_ok$ok)
  expect_identical(r_inf_ok$value, c(1, Inf, -Inf))
  expect_false(r_inf_ok$has_missing)

  # error_mode = "validation_error" raises jasp_validation_error with option metadata
  cnd <- tryCatch(
    jasp_coerce_numeric(c("1", "bad"), label = "Dependent", option = "dependent", error_mode = "validation_error"),
    jasp_validation_error = function(e) e
  )
  expect_s3_class(cnd, "jasp_validation_error")
  expect_true(grepl("Dependent", cnd$message, fixed = TRUE))
  expect_equal(cnd$option_errors[[1L]]$option, "dependent")
})

test_that("table cell sanitizers and jasp_df_to_rows handle NaN, Inf, NA, rounding, and JSON parity", {
  # jasp_cell_num scalar cases
  expect_null(jasp_cell_num(NULL))
  expect_null(jasp_cell_num(numeric(0)))
  expect_null(jasp_cell_num(NA))
  expect_null(jasp_cell_num(NA_real_))
  expect_null(jasp_cell_num("abc"))
  expect_identical(jasp_cell_num(3L), 3.0)
  expect_identical(jasp_cell_num("2.5"), 2.5)
  expect_identical(jasp_cell_num(factor("10", levels = c("2", "10"))), 10.0)
  expect_true(is.nan(jasp_cell_num(NaN, allow_nan = TRUE)))
  expect_null(jasp_cell_num(NaN, allow_nan = FALSE))
  expect_identical(jasp_cell_num(Inf, allow_inf = TRUE), Inf)
  expect_identical(jasp_cell_num(-Inf, allow_inf = TRUE), -Inf)
  expect_null(jasp_cell_num(Inf, allow_inf = FALSE))
  expect_null(jasp_cell_num(-Inf, allow_inf = FALSE))

  # jasp_cell_num vector cases
  v_in <- c(1.5, NA_real_, NaN, Inf, -Inf)
  v_all <- jasp_cell_num(v_in, allow_nan = TRUE, allow_inf = TRUE)
  expect_equal(v_all[1L], 1.5)
  expect_true(is.na(v_all[2L]) && !is.nan(v_all[2L]))
  expect_true(is.nan(v_all[3L]))
  expect_identical(v_all[4:5], c(Inf, -Inf))

  v_no_nan <- jasp_cell_num(v_in, allow_nan = FALSE, allow_inf = TRUE)
  expect_false(any(is.nan(v_no_nan)))
  expect_true(is.na(v_no_nan[3L]))
  expect_identical(v_no_nan[4:5], c(Inf, -Inf))

  v_no_inf <- jasp_cell_num(v_in, allow_nan = TRUE, allow_inf = FALSE)
  expect_true(is.nan(v_no_inf[3L]))
  expect_false(any(is.infinite(v_no_inf)))
  expect_true(all(is.na(v_no_inf[4:5])))

  # jasp_cell_int scalar & vector cases
  expect_null(jasp_cell_int(NULL))
  expect_null(jasp_cell_int(integer(0)))
  expect_null(jasp_cell_int(NA))
  expect_null(jasp_cell_int(NaN))
  expect_null(jasp_cell_int(Inf))
  expect_null(jasp_cell_int(-Inf))
  expect_null(jasp_cell_int("abc"))
  expect_null(expect_no_warning(jasp_cell_int(1e20)))
  expect_identical(jasp_cell_int(3.6), 4L)
  expect_identical(jasp_cell_int(-2.6), -3L)
  expect_identical(jasp_cell_int("42"), 42L)
  expect_identical(
    expect_no_warning(jasp_cell_int(c(1.2, NA, NaN, Inf, 4.7, 1e20))),
    c(1L, NA_integer_, NA_integer_, NA_integer_, 5L, NA_integer_)
  )

  # jasp_cell_str cases
  expect_null(jasp_cell_str(NULL))
  expect_null(jasp_cell_str(character(0)))
  expect_null(jasp_cell_str(NA))
  expect_null(jasp_cell_str(NA_character_))
  expect_null(jasp_cell_str(NaN))
  expect_null(jasp_cell_str(""))
  expect_null(jasp_cell_str("   \t\n "))
  expect_identical(jasp_cell_str(NA, default = "-"), "-")
  expect_identical(jasp_cell_str("", default = "N/A"), "N/A")
  expect_identical(jasp_cell_str("Group A"), "Group A")
  expect_identical(jasp_cell_str("  Subgroup"), "  Subgroup")
  expect_identical(jasp_cell_str(factor("Low", levels = c("High", "Low"))), "Low")
  expect_identical(jasp_cell_str(42L), "42")

  # jasp_df_to_rows matches report$table() row serialization exactly
  df_tbl <- data.frame(
    term = factor(c("A", "B", "C", NA), levels = c("C", "B", "A")),
    stat = c(1.25, NaN, Inf, NA_real_),
    neg  = c(-Inf, 0.0, NA_real_, 2.5),
    n    = c(10L, NA_integer_, 5L, 0L),
    stringsAsFactors = FALSE
  )
  rows <- jasp_df_to_rows(df_tbl)
  expect_s3_class(rows, "AsIs")
  expect_length(rows, 4L)
  expect_identical(rows[[1L]], list(term = "A", stat = 1.25, neg = "-Inf", n = 10L))
  expect_identical(rows[[2L]], list(term = "B", stat = "NaN", neg = 0.0, n = NULL))
  expect_identical(rows[[3L]], list(term = "C", stat = "Inf", neg = NULL, n = 5L))
  expect_identical(rows[[4L]], list(term = NULL, stat = NULL, neg = 2.5, n = 0L))

  # Empty and NULL inputs
  expect_identical(unclass(jasp_df_to_rows(NULL)), list())
  expect_identical(unclass(jasp_df_to_rows(df_tbl[0, , drop = FALSE])), list())
  expect_error(jasp_df_to_rows(list(a = 1)), "data.frame")

  # Parity with report$table(rows = df) vs report$table(rows = jasp_df_to_rows(df))
  cols <- list(
    jasp_col("term", "Term", "string"),
    jasp_col("stat", "Stat", "number"),
    jasp_col("neg", "Neg", "number"),
    jasp_col("n", "N", "int")
  )
  rep1 <- jasp_report()
  rep1$table("t", "T", columns = cols, rows = df_tbl)
  rep2 <- jasp_report()
  rep2$table("t", "T", columns = cols, rows = jasp_df_to_rows(df_tbl))
  expect_identical(rep1$to_json(), rep2$to_json())

  # Cell sanitizers compose directly inside manual row lists
  rep3 <- jasp_report()
  rep3$table(
    "manual", "Manual",
    columns = list(
      jasp_col("lbl", "Label", "string"),
      jasp_col("v_keep", "Keep", "number"),
      jasp_col("v_blank", "Blank", "number"),
      jasp_col("cnt", "Count", "int")
    ),
    rows = list(
      list(
        lbl     = jasp_cell_str(factor("One")),
        v_keep  = jasp_cell_num(NaN, allow_nan = TRUE),
        v_blank = jasp_cell_num(NaN, allow_nan = FALSE),
        cnt     = jasp_cell_int(4.6)
      ),
      list(
        lbl     = jasp_cell_str("", default = "Missing"),
        v_keep  = jasp_cell_num(-Inf, allow_inf = TRUE),
        v_blank = jasp_cell_num(Inf, allow_inf = FALSE),
        cnt     = jasp_cell_int(Inf)
      )
    )
  )
  parsed3 <- jsonlite::fromJSON(rep3$to_json(), simplifyVector = FALSE)
  r1 <- parsed3$nodes[[1L]]$rows[[1L]]
  r2 <- parsed3$nodes[[1L]]$rows[[2L]]
  expect_identical(r1$lbl, "One")
  expect_identical(r1$v_keep, "NaN")
  expect_null(r1$v_blank)
  expect_identical(r1$cnt, 5L)
  expect_identical(r2$lbl, "Missing")
  expect_identical(r2$v_keep, "-Inf")
  expect_null(r2$v_blank)
  expect_null(r2$cnt)
})

test_that("jasp_resolve_dataset unwraps single/multi datasets and respects slot vs fallback_first", {
  td <- tempfile("jasp_resolve_ds_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  ds1 <- jasp_dataset_from_df(data.frame(x = 1:3), file.path(td, "d1.arrow"), dataset_id = "ds-1")
  ds2 <- jasp_dataset_from_df(data.frame(x = 4:6), file.path(td, "d2.arrow"), dataset_id = "ds-2")
  view1 <- ds1$select("x")

  # NULL / empty / non-dataset inputs
  expect_null(jasp_resolve_dataset(NULL))
  expect_null(jasp_resolve_dataset(list()))
  expect_null(jasp_resolve_dataset(data.frame(x = 1:3)))

  # Direct jasp_dataset or jasp_dataset_view: returned when slot is NULL or fallback_first = TRUE
  expect_identical(jasp_resolve_dataset(ds1), ds1)
  expect_identical(jasp_resolve_dataset(view1), view1)
  expect_identical(jasp_resolve_dataset(ds1, slot = NULL, fallback_first = FALSE), ds1)
  expect_identical(jasp_resolve_dataset(view1, slot = NULL, fallback_first = FALSE), view1)

  # Direct jasp_dataset or jasp_dataset_view with named slot MUST return NULL when fallback_first is FALSE
  # so optional named slots (e.g. predictionData, trainedModel) never accidentally grab the primary dataset
  expect_null(jasp_resolve_dataset(ds1, slot = "data"))
  expect_null(jasp_resolve_dataset(ds1, slot = "predictionData"))
  expect_null(jasp_resolve_dataset(ds1, slot = "trainedModel"))
  expect_null(jasp_resolve_dataset(view1, slot = "predictionData"))
  expect_null(jasp_resolve_dataset(view1, slot = "trainedModel"))

  # Explicit fallback_first = TRUE returns the bare dataset/view even when slot is provided
  expect_identical(jasp_resolve_dataset(ds1, slot = "data", fallback_first = TRUE), ds1)
  expect_identical(jasp_resolve_dataset(ds1, slot = "predictionData", fallback_first = TRUE), ds1)
  expect_identical(jasp_resolve_dataset(view1, slot = "trainedModel", fallback_first = TRUE), view1)

  # Multi-dataset list resolution
  multi <- list(data = ds1, predictionData = ds2, trainedModel = NULL)
  expect_identical(jasp_resolve_dataset(multi), ds1)
  expect_identical(jasp_resolve_dataset(multi, index = 2L), ds2)
  expect_identical(jasp_resolve_dataset(multi, slot = "data"), ds1)
  expect_identical(jasp_resolve_dataset(multi, slot = "predictionData"), ds2)

  # Optional named slot missing or NULL MUST return NULL (never accidentally grab ds1!)
  expect_null(jasp_resolve_dataset(multi, slot = "trainedModel"))
  expect_null(jasp_resolve_dataset(multi, slot = "nonExistentSlot"))

  # Explicit fallback_first = TRUE allows fallback when slot is absent
  expect_identical(jasp_resolve_dataset(multi, slot = "nonExistentSlot", fallback_first = TRUE), ds1)
  expect_null(jasp_resolve_dataset(multi, slot = "nonExistentSlot", index = NULL, fallback_first = TRUE))
  expect_null(jasp_resolve_dataset(multi, slot = NULL, index = NULL))
  expect_null(jasp_resolve_dataset(multi, slot = NULL, index = 99L))
  expect_identical(jasp_resolve_dataset(multi, slot = "predictionData", index = NULL), ds2)
})

test_that("jasp_emit_output_column decodes D11 names/prefixes, validates lengths, and emits output columns", {
  td <- tempfile("jasp_emit_col_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  enc <- jasp_make_encoded_dataset(
    stats::setNames(
      data.frame(c(10, 20, 30, 40), c(1, 2, 3, 4), check.names = FALSE),
      c("Score (%)", "Group A")
    ),
    dest_dir = td
  )
  ds <- enc$dataset
  tok_score <- enc$display_to_token[["Score (%)"]]
  tok_group <- enc$display_to_token[["Group A"]]

  rep <- jasp_report(output_dir = td)

  # Prefix without trailing separator joins cleanly with "_" and decodes D11 token
  jasp_emit_output_column(
    report      = rep,
    target      = ds,
    key         = "pred_score",
    name        = tok_score,
    values      = c(11.0, 19.5, 30.2, 39.8),
    column_type = "scale",
    description = paste("Predicted values for", tok_score),
    prefix      = "Pred"
  )

  # Prefix WITH trailing separator ("Resid_") does not double-underscore
  jasp_emit_output_column(
    report      = rep,
    target      = ds,
    key         = "resid_score",
    name        = tok_score,
    values      = c(-1.0, 0.5),
    row_ids     = c(0L, 2L),
    column_type = "scale",
    prefix      = "Resid_"
  )

  # Prefix as D11 token with trailing space
  jasp_emit_output_column(
    report = rep,
    target = list(data = ds),
    key    = "group_copy",
    name   = "Copy",
    values = c("a", "b", "c", "d"),
    prefix = paste0(tok_group, " ")
  )

  outs <- rep$data_outputs()
  expect_length(outs$columns, 3L)
  expect_identical(outs$columns[[1L]]$display_name, "Pred_Score (%)")
  expect_identical(outs$columns[[1L]]$column$description, "Predicted values for Score (%)")
  expect_identical(outs$columns[[2L]]$display_name, "Resid_Score (%)")
  expect_identical(outs$columns[[2L]]$row_id_column, "__row_id")
  expect_identical(outs$columns[[3L]]$display_name, "Group A Copy")
  expect_true(expect_no_leaked_tokens(rep$to_document(), check_ids = TRUE))

  # Length mismatch checks
  expect_error(
    jasp_emit_output_column(rep, ds, key = "bad_dense", name = "Bad", values = c(1, 2)),
    "does not match target row count"
  )
  expect_error(
    jasp_emit_output_column(rep, ds, key = "bad_sparse", name = "Bad", values = c(1, 2), row_ids = c(0L)),
    "length\\(row_ids\\)"
  )
  expect_error(
    jasp_emit_output_column(rep, ds, key = "bad_empty_name", name = "   ", values = c(1, 2, 3, 4)),
    "non-empty"
  )
})

test_that("jasp_decode_model_term handles interactions, formula wrappers, factor levels, v10Level safety, and D11 tokens", {
  # 12 columns so v1 and v10/v11/v12 coexist
  cols <- paste0("Col_", seq_len(12L))
  amap <- jasp_alias_map(cols, prefix = "v")

  # Basic terms, interactions, wrappers, factor-level suffixes, ordered contrasts
  terms_in <- c(
    "(Intercept)",
    "v1",
    "v10",
    "v1:v2",
    "v1:v10:v12",
    "strata(v1)",
    "strata(v1)=High",
    "I(v1^2)",
    "poly(v1, 2)",
    "poly(v1, 2)1",
    "I(v1^2):v10LevelB",
    "v1LevelA",
    "v10Level",
    "v1LevelA:v2LevelB",
    "v1High Risk:v10Low Risk",
    "v1TRUE",
    "v1(0,10]",
    "v1.L",
    "v10.Q",
    "v1^4",
    "`v1`LevelA",
    "`v1`2",
    "`v1High Risk`",
    "v100",
    "av1",
    "v1_foo",
    NA_character_,
    ""
  )
  decoded <- jasp_decode_model_term(terms_in, amap)
  expect_identical(
    decoded,
    c(
      "(Intercept)",
      "Col_1",
      "Col_10",
      "Col_1:Col_2",
      "Col_1:Col_10:Col_12",
      "strata(Col_1)",
      "strata(Col_1)=High",
      "I(Col_1^2)",
      "poly(Col_1, 2)",
      "poly(Col_1, 2)1",
      "I(Col_1^2):Col_10 (LevelB)",
      "Col_1 (LevelA)",
      "Col_10 (Level)",
      "Col_1 (LevelA):Col_2 (LevelB)",
      "Col_1 (High Risk):Col_10 (Low Risk)",
      "Col_1 (TRUE)",
      "Col_1 ((0,10])",
      "Col_1.L",
      "Col_10.Q",
      "Col_1^4",
      "Col_1 (LevelA)",
      "Col_1 (2)",
      "Col_1 (High Risk)",
      "v100",
      "av1",
      "v1_foo",
      NA_character_,
      ""
    )
  )

  # Custom interaction separator `sep` does not split colons inside parentheses or display names
  expect_identical(
    jasp_decode_model_term(c("v1:v2", "v1LevelA:v10LevelB", "I(1:2):v2"), amap, sep = " * "),
    c("Col_1 * Col_2", "Col_1 (LevelA) * Col_10 (LevelB)", "I(1:2) * Col_2")
  )

  # Boundary safety when v10 is NOT in alias_map: v10Level must NOT be corrupted to "VarA (0Level)"!
  small_map <- jasp_alias_map(c("VarA", "VarB"), prefix = "v")
  expect_identical(
    jasp_decode_model_term(c("v1LevelA", "v10Level", "v100", "v2Control"), small_map),
    c("VarA (LevelA)", "v10Level", "v100", "VarB (Control)")
  )

  # Non-cascading swap safety & regex backreference safety
  swap_map <- jasp_alias_map(c("v2", "v1"), prefix = "v")
  expect_identical(jasp_decode_model_term("v1LevelA:v2LevelB", swap_map), "v2 (LevelA):v1 (LevelB)")

  special_disp <- c(Col_1 = "Cost ($1 \\1)", Col_10 = "Rate (100% \u03b1)")
  expect_identical(
    jasp_decode_model_term(c("v1LevelA", "v10LevelB:v1"), amap, data = special_disp, sep = " * "),
    c("Cost ($1 \\1) (LevelA)", "Rate (100% \u03b1) (LevelB) * Cost ($1 \\1)")
  )

  # End-to-end D11-encoded dataset: NEVER leaks jasp_enc_hex_ tokens (with or without `data` or `alias_map`)
  td <- tempfile("jasp_term_d11_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df_d11 <- stats::setNames(
    data.frame(
      c(10, 20, 30, 40),
      factor(c("Low", "High", "Low", "High"), levels = c("Low", "High")),
      c(1, 2, 3, 4),
      check.names = FALSE
    ),
    c("Score (%)", "Group \u03b1", "Ratio 1:2")
  )
  enc <- jasp_make_encoded_dataset(df_d11, dest_dir = td)
  toks <- unname(unlist(enc$display_to_token[c("Score (%)", "Group \u03b1", "Ratio 1:2")]))
  amap_d11 <- jasp_alias_map(toks)

  terms_d11 <- c(
    "v1",
    "v2High",
    "v2High:v3",
    "strata(v2)",
    "I(v1^2)",
    "poly(v3, 2)1",
    paste0(toks[2L], "High"),
    paste0("strata(`", toks[2L], "`)")
  )

  dec_with_ds <- jasp_decode_model_term(terms_d11, amap_d11, data = enc$dataset)
  expect_identical(
    dec_with_ds,
    c(
      "Score (%)",
      "Group \u03b1 (High)",
      "Group \u03b1 (High):Ratio 1:2",
      "strata(Group \u03b1)",
      "I(Score (%)^2)",
      "poly(Ratio 1:2, 2)1",
      "Group \u03b1 (High)",
      "strata(Group \u03b1)"
    )
  )
  expect_false(any(grepl("jasp_enc_hex_", dec_with_ds, fixed = TRUE)))

  # Even with data = NULL, D11 tokens are decoded via stateless hex fallback (zero token leaks!)
  dec_no_ds <- jasp_decode_model_term(terms_d11, amap_d11, data = NULL)
  expect_identical(dec_no_ds, dec_with_ds)
  expect_false(any(grepl("jasp_enc_hex_", dec_no_ds, fixed = TRUE)))

  # NULL / empty / NA inputs
  expect_null(jasp_decode_model_term(NULL, amap))
  expect_identical(jasp_decode_model_term(character(0), amap), character(0))
  expect_identical(jasp_decode_model_term(NA, amap), NA_character_)
})

test_that("jasp_encode_artifact_dataset and jasp_decode_artifact_dataset round-trip models and reject corruptions", {
  td <- tempfile("jasp_artifact_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  # Build an lm() with a heavy local environment attached to verify jasp_strip_model_env() runs
  make_fit <- function() {
    heavy_blob <- numeric(50000L)
    fit <- stats::lm(mpg ~ wt + I(wt^2) + hp, data = datasets::mtcars)
    environment(fit$terms) <- environment()
    attr(attr(fit$model, "terms"), ".Environment") <- environment()
    fit
  }
  fit_orig <- make_fit()
  meta_in <- list(
    modelType = "lm",
    predictors = I(list("wt", "hp")),
    nObs = nrow(datasets::mtcars),
    scoreNaN = NaN
  )

  # Encode with small chunk_size to exercise multi-chunk splitting & reassembly
  art_df <- jasp_encode_artifact_dataset(
    fit_orig,
    format     = "jasp-lm-v1",
    meta       = meta_in,
    chunk_size = 128L
  )
  expect_s3_class(art_df, "data.frame")
  expect_identical(names(art_df), c("chunk_index", "total_chunks", "format", "meta_json", "payload"))
  expect_gt(nrow(art_df), 3L)
  expect_identical(art_df$chunk_index, seq_len(nrow(art_df)))
  expect_true(all(art_df$total_chunks == nrow(art_df)))
  expect_true(all(art_df$format == "jasp-lm-v1"))
  expect_true(all(nchar(art_df$payload) <= 128L))
  expect_false(any(grepl("[\r\n]", art_df$payload)))

  # 1. Direct data.frame round-trip (including shuffled row order!)
  shuffled_df <- art_df[rev(seq_len(nrow(art_df))), , drop = FALSE]
  dec_df <- jasp_decode_artifact_dataset(shuffled_df, expected_format = "jasp-lm-v1")
  expect_identical(dec_df$format, "jasp-lm-v1")
  expect_identical(dec_df$meta$modelType, "lm")
  expect_identical(dec_df$meta$nObs, 32L)
  expect_identical(dec_df$meta$scoreNaN, "NaN")
  expect_s3_class(dec_df$object, "lm")
  expect_identical(environment(dec_df$object$terms), baseenv())
  expect_equal(
    stats::predict(dec_df$object, newdata = datasets::mtcars[1:5, ]),
    stats::predict(fit_orig, newdata = datasets::mtcars[1:5, ])
  )

  # 2. Round-trip through jasp_dataset_from_df() and jasp_dataset_view
  ds_art <- jasp_dataset_from_df(art_df, file.path(td, "art.arrow"), dataset_id = "art-1")
  dec_ds <- jasp_decode_artifact_dataset(ds_art, expected_format = "jasp-lm-v1")
  expect_equal(
    stats::predict(dec_ds$object, newdata = datasets::mtcars[1:5, ]),
    stats::predict(fit_orig, newdata = datasets::mtcars[1:5, ])
  )
  dec_view <- jasp_decode_artifact_dataset(ds_art$select(names(art_df)))
  expect_identical(dec_view$format, "jasp-lm-v1")

  # 3. Round-trip through list-based dataset wrapper and report$output_dataset()
  list_ds <- list(to_data_frame = function() art_df)
  dec_list <- jasp_decode_artifact_dataset(list_ds, expected_format = "jasp-lm-v1")
  expect_s3_class(dec_list$object, "lm")

  rep <- jasp_report(output_dir = td)
  rep$output_dataset(key = "trained_model", title = "Trained Model", data = art_df)
  ds_out_path <- file.path(td, rep$data_outputs()$datasets[[1L]]$staging_path)
  ds_staged <- jasp_dataset(ds_out_path, dataset_id = "staged-art")
  dec_staged <- jasp_decode_artifact_dataset(ds_staged, expected_format = "jasp-lm-v1")
  expect_equal(stats::coef(dec_staged$object), stats::coef(fit_orig))

  # 4. Empty meta & NULL object round-trip cleanly
  art_empty_meta <- jasp_encode_artifact_dataset(list(a = 1:3))
  dec_empty_meta <- jasp_decode_artifact_dataset(art_empty_meta)
  expect_identical(dec_empty_meta$format, "jasp-artifact-v1")
  expect_identical(dec_empty_meta$meta, list())
  expect_identical(dec_empty_meta$object, list(a = 1:3))

  dec_null <- jasp_decode_artifact_dataset(jasp_encode_artifact_dataset(NULL))
  expect_null(dec_null$object)
  expect_identical(dec_null$meta, list())

  # 5. Rejects external pointers on encode
  ext_obj <- list(arr = arrow::Array$create(1:3))
  expect_error(jasp_encode_artifact_dataset(ext_obj), "external pointer")

  # 6. Rejects missing chunks, duplicate chunks, mismatched total_chunks, wrong format, corrupted payload
  expect_error(jasp_decode_artifact_dataset(art_df[-2L, , drop = FALSE]), "missing chunk")

  dup_df <- rbind(art_df, art_df[1L, , drop = FALSE])
  expect_error(jasp_decode_artifact_dataset(dup_df), "duplicate")

  bad_tot <- art_df
  bad_tot$total_chunks[1L] <- 999L
  expect_error(jasp_decode_artifact_dataset(bad_tot), "inconsistent `total_chunks`")

  expect_error(jasp_decode_artifact_dataset(art_df, expected_format = "jasp-other-v2"), "unexpected artifact format")

  bad_col <- art_df[, setdiff(names(art_df), "payload"), drop = FALSE]
  expect_error(jasp_decode_artifact_dataset(bad_col), "missing required column")

  expect_error(jasp_decode_artifact_dataset(art_df[0, , drop = FALSE]), "0 rows")

  bad_b64 <- art_df
  bad_b64$payload[1L] <- "%%%not_base64%%%"
  expect_error(jasp_decode_artifact_dataset(bad_b64), "not valid base64")

  corrupt_gz <- art_df
  # Flip a base64 character inside the payload while keeping valid base64 length/alphabet
  first_ch <- substr(corrupt_gz$payload[2L], 1L, 1L)
  repl_ch <- if (identical(first_ch, "A")) "B" else "A"
  corrupt_gz$payload[2L] <- paste0(repl_ch, substring(corrupt_gz$payload[2L], 2L))
  expect_error(jasp_decode_artifact_dataset(corrupt_gz), "gzip-decompress|unserialize")

  bad_meta <- art_df
  bad_meta$meta_json[] <- "{not valid json"
  expect_error(jasp_decode_artifact_dataset(bad_meta), "invalid `meta_json`")

  expect_error(jasp_decode_artifact_dataset(NULL), "must be a jasp_dataset")
})

test_that("jasp_decode_artifact_dataset normalizes D11-encoded column names via display_name()", {
  td <- tempfile("jasp_artifact_d11_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  fit_orig <- stats::lm(mpg ~ wt + hp, data = datasets::mtcars)
  art_df <- jasp_encode_artifact_dataset(
    fit_orig,
    format     = "jasp-lm-d11-v1",
    meta       = list(modelType = "lm", encoded = TRUE),
    chunk_size = 128L
  )

  # 1. D11-encoded jasp_dataset (`kind = "view"` and `kind = "dataset"`)
  enc_view <- jasp_make_encoded_dataset(art_df, file.path(td, "enc_view"), dataset_id = "art-d11-view", kind = "view")
  dec_ev <- jasp_decode_artifact_dataset(enc_view$dataset, expected_format = "jasp-lm-d11-v1")
  expect_identical(dec_ev$format, "jasp-lm-d11-v1")
  expect_identical(dec_ev$meta$modelType, "lm")
  expect_equal(stats::coef(dec_ev$object), stats::coef(fit_orig))

  enc_ds <- jasp_make_encoded_dataset(art_df, file.path(td, "enc_ds"), dataset_id = "art-d11-ds", kind = "dataset")
  dec_ed <- jasp_decode_artifact_dataset(enc_ds$dataset, expected_format = "jasp-lm-d11-v1")
  expect_equal(stats::coef(dec_ed$object), stats::coef(fit_orig))

  # 2. D11-encoded jasp_dataset_view projected strictly with raw D11 tokens (no plain display aliases in $columns)
  raw_toks <- unname(enc_view$display_to_token[c("chunk_index", "total_chunks", "format", "meta_json", "payload")])
  view_tok <- enc_view$dataset$select(raw_toks)
  expect_true(all(startsWith(view_tok$columns, "jasp_enc_hex_")))
  expect_true(all(startsWith(names(view_tok$to_data_frame()), "jasp_enc_hex_")))
  dec_vtok <- jasp_decode_artifact_dataset(view_tok, expected_format = "jasp-lm-d11-v1")
  expect_identical(dec_vtok$format, "jasp-lm-d11-v1")
  expect_equal(stats::coef(dec_vtok$object), stats::coef(fit_orig))

  # 3. D11-encoded jasp_dataset_view projected with cast-suffixed physical tokens (jasp_enc_hex_*_end_<measure>)
  phys_toks <- enc_view$dataset$fingerprints$ordered_fields
  view_phys <- enc_view$dataset$select(phys_toks)
  expect_true(all(startsWith(view_phys$columns, "jasp_enc_hex_")))
  dec_vphys <- jasp_decode_artifact_dataset(view_phys, expected_format = "jasp-lm-d11-v1")
  expect_equal(stats::coef(dec_vphys$object), stats::coef(fit_orig))

  # 4. D11-encoded jasp_dataset_view with an extra column still projects & decodes cleanly
  art_extra_df <- art_df
  art_extra_df$extra_note <- rep.int("unused", nrow(art_df))
  enc_extra <- jasp_make_encoded_dataset(art_extra_df, file.path(td, "enc_extra"), dataset_id = "art-d11-extra", kind = "view")
  view_extra <- enc_extra$dataset$select(unname(enc_extra$display_to_token))
  dec_extra <- jasp_decode_artifact_dataset(view_extra, expected_format = "jasp-lm-d11-v1")
  expect_equal(stats::coef(dec_extra$object), stats::coef(fit_orig))

  # 5. Missing required column on D11-encoded view reports only the normalized missing column
  view_missing_payload <- enc_view$dataset$select(unname(enc_view$display_to_token[c("chunk_index", "total_chunks", "format", "meta_json")]))
  expect_error(
    jasp_decode_artifact_dataset(view_missing_payload),
    "missing required column\\(s\\): payload\\."
  )

  # 6. Custom wrapper with to_data_frame() + display_name() (no select/columns) using D11 and opaque physical names
  df_d11_names <- art_df
  names(df_d11_names) <- unname(enc_view$display_to_token[names(art_df)])
  tok_to_disp <- stats::setNames(names(enc_view$display_to_token), unname(enc_view$display_to_token))
  wrapper_d11 <- list(
    to_data_frame = function() df_d11_names,
    display_name  = function(col) if (col %in% names(tok_to_disp)) tok_to_disp[[col]] else col
  )
  dec_wrap_d11 <- jasp_decode_artifact_dataset(wrapper_d11, expected_format = "jasp-lm-d11-v1")
  expect_equal(stats::coef(dec_wrap_d11$object), stats::coef(fit_orig))

  opaque_map <- c(c0 = "chunk_index", c1 = "total_chunks", c2 = "format", c3 = "meta_json", c4 = "payload")
  df_opaque <- art_df
  names(df_opaque) <- names(opaque_map)
  wrapper_opaque <- list(
    to_data_frame = function() df_opaque,
    display_name  = function(col) if (col %in% names(opaque_map)) opaque_map[[col]] else col
  )
  dec_wrap_opaque <- jasp_decode_artifact_dataset(wrapper_opaque, expected_format = "jasp-lm-d11-v1")
  expect_equal(stats::coef(dec_wrap_opaque$object), stats::coef(fit_orig))
})

test_that("jasp_max_threads parses JASP_MAX_THREADS and clamps to [1L, logical_cores]", {
  old_env <- Sys.getenv("JASP_MAX_THREADS", unset = NA_character_)
  on.exit({
    if (is.na(old_env)) {
      Sys.unsetenv("JASP_MAX_THREADS")
    } else {
      Sys.setenv(JASP_MAX_THREADS = old_env)
    }
  }, add = TRUE)

  detected <- suppressWarnings(as.integer(parallel::detectCores(logical = TRUE)))
  logical_cores <- if (length(detected) == 1L && !is.na(detected) && detected >= 1L) detected else 1L

  # Unset and empty fall back to logical_cores
  Sys.unsetenv("JASP_MAX_THREADS")
  res_unset <- jasp_max_threads()
  expect_type(res_unset, "integer")
  expect_length(res_unset, 1L)
  expect_identical(res_unset, logical_cores)

  Sys.setenv(JASP_MAX_THREADS = "")
  expect_identical(jasp_max_threads(), logical_cores)

  Sys.setenv(JASP_MAX_THREADS = "   ")
  expect_identical(jasp_max_threads(), logical_cores)

  # Valid positive integer within [1L, logical_cores]
  Sys.setenv(JASP_MAX_THREADS = "1")
  expect_identical(jasp_max_threads(), 1L)

  if (logical_cores >= 2L) {
    Sys.setenv(JASP_MAX_THREADS = "2")
    expect_identical(jasp_max_threads(), 2L)
    Sys.setenv(JASP_MAX_THREADS = " 2 ")
    expect_identical(jasp_max_threads(), 2L)
  }

  # Zero, negative, decimal, and garbage fall back to logical_cores
  for (bad_val in c("0", "-1", "-42", "abc", "2.5", "2abc", "+2")) {
    Sys.setenv(JASP_MAX_THREADS = bad_val)
    res_bad <- jasp_max_threads()
    expect_type(res_bad, "integer")
    expect_length(res_bad, 1L)
    expect_identical(res_bad, logical_cores, info = paste("bad_val =", bad_val))
  }

  # Oversized integer clamps to logical_cores
  Sys.setenv(JASP_MAX_THREADS = as.character(logical_cores + 100L))
  expect_identical(jasp_max_threads(), logical_cores)

  Sys.setenv(JASP_MAX_THREADS = "9999999999999999999999")
  expect_identical(jasp_max_threads(), logical_cores)
})
