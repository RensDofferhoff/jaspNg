test_that("jasp_option_error and jasp_validation_error construct clean structured errors", {
  e_min <- jasp_option_error("groupingVariable", "Too many levels.")
  expect_identical(names(e_min), c("option", "message"))
  expect_equal(e_min$option, "groupingVariable")
  expect_equal(e_min$message, "Too many levels.")
  expect_false("variable" %in% names(e_min))
  expect_false("code" %in% names(e_min))
  expect_equal(jasp_to_json(e_min), '{"option":"groupingVariable","message":"Too many levels."}')

  e_full <- jasp_option_error("groupingVariable", "Too many levels.", variable = "Group", code = "max_levels")
  expect_identical(names(e_full), c("option", "message", "variable", "code"))
  expect_equal(e_full$variable, "Group")
  expect_equal(e_full$code, "max_levels")

  # Backwards compatibility: plain message without option / option_errors
  cnd_plain <- tryCatch(
    jasp_validation_error("Plain validation failure."),
    jasp_validation_error = function(e) e
  )
  expect_s3_class(cnd_plain, "jasp_validation_error")
  expect_equal(conditionMessage(cnd_plain), "Plain validation failure.")
  expect_null(cnd_plain$option_errors)

  # Manual option-targeted validation error produces 1-element option_errors
  cnd_opt <- tryCatch(
    jasp_validation_error("Grouping variable must have 2 levels.", option = "group", variable = "Cond", code = "max_levels"),
    jasp_validation_error = function(e) e
  )
  expect_equal(conditionMessage(cnd_opt), "Grouping variable must have 2 levels.")
  expect_length(cnd_opt$option_errors, 1L)
  expect_equal(cnd_opt$option_errors[[1L]]$option, "group")
  expect_equal(cnd_opt$option_errors[[1L]]$message, "Grouping variable must have 2 levels.")
  expect_equal(cnd_opt$option_errors[[1L]]$variable, "Cond")
  expect_equal(cnd_opt$option_errors[[1L]]$code, "max_levels")

  # Manual option-only (no variable, no code) omits NULL fields
  cnd_opt_min <- tryCatch(
    jasp_validation_error("Bad group.", option = "group"),
    jasp_validation_error = function(e) e
  )
  expect_length(cnd_opt_min$option_errors, 1L)
  expect_identical(names(cnd_opt_min$option_errors[[1L]]), c("option", "message"))

  # Multi-error list with NULL message derives joined condition message
  cnd_multi <- tryCatch(
    jasp_validation_error(option_errors = list(
      jasp_option_error("a", "First error.", variable = "X", code = "min_levels"),
      jasp_option_error("b", "Second error.", variable = "Y", code = "positive")
    )),
    jasp_validation_error = function(e) e
  )
  expect_length(cnd_multi$option_errors, 2L)
  expect_true(grepl("First error.", conditionMessage(cnd_multi), fixed = TRUE))
  expect_true(grepl("Second error.", conditionMessage(cnd_multi), fixed = TRUE))

  # Schema sanity checks
  expect_error(opt_var(min_levels = 3L, max_levels = 2L), "cannot exceed")
  expect_error(opt_vars(min_numeric_levels = 4L, max_numeric_levels = 2L), "cannot exceed")
  expect_error(opt_var(min_non_missing = -1L), "non-negative integer")
})

test_that("opt_var and opt_vars enforce all declarative column constraints", {
  td <- tempfile("jasp_col_constraints_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df <- data.frame(
    f_one      = factor(c("A", "A", "A", NA), levels = c("A", "B", "C")),
    f_two_of_5 = factor(c("A", "B", "A", NA), levels = c("A", "B", "C", "D", "E")),
    f_three    = factor(c("A", "B", "C", "A"), levels = c("A", "B", "C")),
    f_all_na   = factor(c(NA, NA, NA, NA), levels = c("A", "B")),
    f_num2     = factor(c("10", "20", "10", "not_a_num"), levels = c("10", "20", "30", "not_a_num")),
    num_one    = c(5.0, NA_real_, NaN, Inf),
    num_three  = c(1.0, 2.0, 3.0, -Inf),
    num_neg    = c(-0.5, 0.0, 2.0, 3.0),
    num_zero   = c(0.0, 1.0, 2.0, NA_real_),
    num_pos    = c(0.25, 1.5, 4.0, Inf),
    num_all_na = c(NA_real_, NaN, Inf, -Inf),
    chr_two    = c("x", "y", "x", NA_character_),
    stringsAsFactors = FALSE
  )
  ds <- jasp_dataset_from_df(df, file.path(td, "data.arrow"))

  make_an <- function(schema) {
    jasp_analysis("ConstraintTest", options = schema) %jasp% function(data, opts) {
      rep <- jasp_report()
      rep$text("ok", "passed")
      rep
    }
  }

  # 1. Factor with 5 declared levels but only 2 observed levels PASSES max_levels = 2L (and min_levels = 2L)!
  an_two <- make_an(jasp_options(
    grouping_variable = opt_var(min_levels = 2L, max_levels = 2L)
  ))
  res_ok <- jasp_run_analysis(an_two, data = ds, options = list(groupingVariable = "f_two_of_5"))
  expect_equal(res_ok$document$status, "complete")

  # 2. min_levels fails on 1 observed level (singular "level") and 0 observed levels (plural "levels")
  err_one <- tryCatch(
    jasp_run_analysis(an_two, data = ds, options = list(groupingVariable = "f_one")),
    jasp_validation_error = function(e) e
  )
  expect_s3_class(err_one, "jasp_validation_error")
  expect_length(err_one$option_errors, 1L)
  expect_equal(err_one$option_errors[[1L]]$option, "groupingVariable")
  expect_equal(err_one$option_errors[[1L]]$variable, "f_one")
  expect_equal(err_one$option_errors[[1L]]$code, "min_levels")
  expect_equal(
    err_one$option_errors[[1L]]$message,
    "Minimum number of levels is 2. Variable f_one has only 1 level."
  )

  err_zero <- tryCatch(
    jasp_run_analysis(an_two, data = ds, options = list(groupingVariable = "f_all_na")),
    jasp_validation_error = function(e) e
  )
  expect_equal(err_zero$option_errors[[1L]]$code, "min_levels")
  expect_equal(
    err_zero$option_errors[[1L]]$message,
    "Minimum number of levels is 2. Variable f_all_na has only 0 levels."
  )

  # 3. max_levels fails on 3 observed levels
  err_three <- tryCatch(
    jasp_run_analysis(an_two, data = ds, options = list(groupingVariable = "f_three")),
    jasp_validation_error = function(e) e
  )
  expect_equal(err_three$option_errors[[1L]]$code, "max_levels")
  expect_equal(
    err_three$option_errors[[1L]]$message,
    "Maximum number of levels is 2. Variable f_three has 3 levels."
  )

  # 4. Numeric & character level counting (ignores NA/NaN/Inf/-Inf)
  err_num_one <- tryCatch(
    jasp_run_analysis(an_two, data = ds, options = list(groupingVariable = "num_one")),
    jasp_validation_error = function(e) e
  )
  expect_equal(err_num_one$option_errors[[1L]]$code, "min_levels")
  expect_equal(
    err_num_one$option_errors[[1L]]$message,
    "Minimum number of levels is 2. Variable num_one has only 1 level."
  )
  res_chr <- jasp_run_analysis(an_two, data = ds, options = list(groupingVariable = "chr_two"))
  expect_equal(res_chr$document$status, "complete")

  # 5. min_numeric_levels & max_numeric_levels on factor and numeric columns
  an_num_lv <- make_an(jasp_options(
    num_min = opt_var(min_numeric_levels = 3L),
    num_max = opt_var(max_numeric_levels = 1L)
  ))
  err_nl <- tryCatch(
    jasp_run_analysis(an_num_lv, data = ds, options = list(numMin = "f_num2", numMax = "f_num2")),
    jasp_validation_error = function(e) e
  )
  expect_length(err_nl$option_errors, 2L)
  expect_equal(err_nl$option_errors[[1L]]$option, "numMin")
  expect_equal(err_nl$option_errors[[1L]]$code, "min_numeric_levels")
  expect_equal(
    err_nl$option_errors[[1L]]$message,
    "Minimum number of numeric values is 3. Variable f_num2 has only 2 different numeric values."
  )
  expect_equal(err_nl$option_errors[[2L]]$option, "numMax")
  expect_equal(err_nl$option_errors[[2L]]$code, "max_numeric_levels")
  expect_equal(
    err_nl$option_errors[[2L]]$message,
    "Maximum number of numeric values is 1. Variable f_num2 has 2 different numeric values."
  )

  # Numeric column with 3 finite distinct values (plus -Inf) passes min_numeric_levels = 3L, fails max_numeric_levels = 2L
  an_num_exact <- make_an(jasp_options(x = opt_var(min_numeric_levels = 3L, max_numeric_levels = 3L)))
  expect_equal(
    jasp_run_analysis(an_num_exact, data = ds, options = list(x = "num_three"))$document$status,
    "complete"
  )

  # 6. min_non_missing (finite for numeric, non-NA for factor/character)
  an_non_miss <- make_an(jasp_options(
    dep = opt_vars(min_non_missing = 2L)
  ))
  err_nm <- tryCatch(
    jasp_run_analysis(an_non_miss, data = ds, options = list(dep = c("num_one", "num_three", "f_all_na"))),
    jasp_validation_error = function(e) e
  )
  expect_length(err_nm$option_errors, 2L)
  expect_equal(vapply(err_nm$option_errors, `[[`, character(1L), "variable"), c("num_one", "f_all_na"))
  expect_equal(vapply(err_nm$option_errors, `[[`, character(1L), "code"), c("min_non_missing", "min_non_missing"))

  # 7. non_negative and positive
  an_sign <- make_an(jasp_options(
    weights = opt_vars(non_negative = TRUE),
    rates   = opt_vars(positive = TRUE)
  ))
  # 0 passes non_negative, fails positive; positive values and all-NA pass without warning
  expect_no_warning({
    res_sign_ok <- jasp_run_analysis(
      an_sign, data = ds,
      options = list(weights = c("num_zero", "num_pos", "num_all_na"), rates = c("num_pos", "num_all_na"))
    )
    expect_equal(res_sign_ok$document$status, "complete")
  })

  err_sign <- tryCatch(
    jasp_run_analysis(
      an_sign, data = ds,
      options = list(weights = c("num_neg", "num_zero"), rates = c("num_zero", "num_pos"))
    ),
    jasp_validation_error = function(e) e
  )
  expect_length(err_sign$option_errors, 2L)
  expect_equal(err_sign$option_errors[[1L]]$option, "weights")
  expect_equal(err_sign$option_errors[[1L]]$variable, "num_neg")
  expect_equal(err_sign$option_errors[[1L]]$code, "non_negative")
  expect_equal(err_sign$option_errors[[2L]]$option, "rates")
  expect_equal(err_sign$option_errors[[2L]]$variable, "num_zero")
  expect_equal(err_sign$option_errors[[2L]]$code, "positive")
})

test_that("empty slots and absent columns never fail, explicit alias overrides camelCase, and dataset_slot works", {
  td <- tempfile("jasp_col_slots_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  ds_left <- jasp_dataset_from_df(
    data.frame(g = factor(c("A", "B", "A")), x = c(-5, 1, 2)),
    file.path(td, "left.arrow"),
    dataset_id = "ds-1"
  )
  ds_right <- jasp_dataset_from_df(
    data.frame(g = factor(c("A", "B", "C")), y = c(10, 20, 30)),
    file.path(td, "right.arrow"),
    dataset_id = "ds-1"
  )

  # Empty slots & non-existent column names must never fail
  an_empty <- jasp_analysis(
    "EmptySlots",
    options = jasp_options(
      grouping_var = opt_var(alias = "splitBy", min_levels = 2L, max_levels = 2L),
      measures     = opt_vars(min_non_missing = 10L, positive = TRUE)
    )
  ) %jasp% function(data, opts) {
    rep <- jasp_report()
    rep$text("ok", "empty ok")
    rep
  }
  expect_equal(
    jasp_run_analysis(an_empty, data = ds_left, options = list())$document$status,
    "complete"
  )
  expect_equal(
    jasp_run_analysis(
      an_empty, data = ds_left,
      options = list(splitBy = "", measures = c("", "does_not_exist"))
    )$document$status,
    "complete"
  )

  # Multi-dataset slot routing + explicit alias option name
  an_multi <- jasp_analysis(
    "MultiSlot",
    options = jasp_options(
      left_group  = opt_var(min_levels = 2L, max_levels = 2L, dataset_slot = "left"),
      right_group = opt_var(alias = "rhsGroup", max_levels = 2L, dataset_slot = "right")
    ),
    input_mode = "multi"
  ) %jasp% function(datasets, opts) {
    rep <- jasp_report()
    rep$text("ok", "multi ok")
    rep
  }

  # left$g has 2 levels (passes), right$g has 3 levels (fails with alias "rhsGroup")
  err_multi <- tryCatch(
    jasp_run_analysis(
      an_multi,
      data = list(left = ds_left, right = ds_right),
      options = list(leftGroup = "g", rhsGroup = "g")
    ),
    jasp_validation_error = function(e) e
  )
  expect_s3_class(err_multi, "jasp_validation_error")
  expect_length(err_multi$option_errors, 1L)
  expect_equal(err_multi$option_errors[[1L]]$option, "rhsGroup")
  expect_equal(err_multi$option_errors[[1L]]$variable, "g")
  expect_equal(err_multi$option_errors[[1L]]$code, "max_levels")
})

test_that("D11 encoded tokens are decoded cleanly in declarative and manual option_errors and serialized as JSON array", {
  td <- tempfile("jasp_col_d11_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  df <- data.frame(
    `Treatment Group` = factor(c("Ctrl", "Drug A", "Drug B", "Ctrl"), levels = c("Ctrl", "Drug A", "Drug B")),
    `Sparse Factor`   = factor(c("Low", "High", "Low", NA), levels = c("Low", "Mid", "High", "Very High", "Extreme")),
    `Outcome Score`   = c(-2.0, 1.0, 3.0, 4.0),
    check.names = FALSE
  )
  enc <- jasp_make_encoded_dataset(df, file.path(td, "v3_ds"))
  d2t <- enc$display_to_token

  an_decl <- jasp_analysis(
    "EncodedDecl",
    options = jasp_options(
      grouping_variable = opt_var(min_levels = 2L, max_levels = 2L),
      dependent         = opt_vars(non_negative = TRUE)
    )
  ) %jasp% function(data, opts) {
    rep <- jasp_report()
    rep$text("ok", "ok")
    rep
  }

  an_manual <- jasp_analysis(
    "EncodedManual",
    options = jasp_options(group = opt_var())
  ) %jasp% function(data, opts) {
    # Deliberately pass raw D11 token in both message and variable to verify worker decoding!
    jasp_validation_error(
      sprintf("Custom check failed for %s.", opts$group),
      option = "group",
      variable = opts$group,
      code = "custom_check"
    )
  }

  an_plain_err <- jasp_analysis(
    "PlainErr",
    options = jasp_options()
  ) %jasp% function(data, opts) {
    jasp_validation_error("Generic error without option target.")
  }

  mod <- jasp_module(
    "D11Mod",
    version = "0.1.0",
    analyses = list(
      EncodedDecl = an_decl,
      EncodedManual = an_manual,
      PlainErr = an_plain_err
    )
  )

  # 5 declared levels with 2 observed levels passes on encoded jasp-table-v3 dataset!
  res_sparse <- jasp_run_analysis(
    an_decl,
    data = enc$dataset,
    options = list(groupingVariable = d2t[["Sparse Factor"]])
  )
  expect_equal(res_sparse$document$status, "complete")

  # Declarative single-error validation via execute_work_item -> JSON array of length 1, zero leaked tokens!
  work_single <- list(
    work_id = "w-d11-1",
    view_refs = list(list(dataset_id = "ds-1", path = enc$manifest_path)),
    payload = list(
      module = "D11Mod",
      analysis = "EncodedDecl",
      module_version = "0.1.0",
      options = list(groupingVariable = d2t[["Treatment Group"]])
    )
  )
  out1 <- execute_work_item(work_single, list(D11Mod = mod), use_cache = FALSE)
  expect_equal(out1$status, "validationError")
  expect_length(out1$option_errors, 1L)
  expect_equal(out1$option_errors[[1L]]$option, "groupingVariable")
  expect_equal(out1$option_errors[[1L]]$variable, "Treatment Group")
  expect_equal(out1$option_errors[[1L]]$code, "max_levels")
  expect_equal(
    out1$option_errors[[1L]]$message,
    "Maximum number of levels is 2. Variable Treatment Group has 3 levels."
  )

  # Verify wire JSON serialization emits `option_errors` as a JSON ARRAY `[...]` even for length 1!
  payload1 <- jaspNg:::.build_analysis_result_payload(out1)
  raw_json1 <- jasp_to_json(payload1)
  expect_false(grepl("jasp_enc_hex_", raw_json1, fixed = TRUE))
  expect_true(grepl('"option_errors":\\[\\{', raw_json1, perl = TRUE))
  unpacked1 <- unpack_frame(pack_frame(list(type = "result", status = out1$status, payload = payload1)))$msg
  expect_true(is.list(unpacked1$payload$option_errors))
  expect_null(names(unpacked1$payload$option_errors))
  expect_length(unpacked1$payload$option_errors, 1L)
  expect_equal(unpacked1$payload$option_errors[[1L]]$option, "groupingVariable")
  expect_equal(unpacked1$payload$option_errors[[1L]]$variable, "Treatment Group")

  # Manual jasp_validation_error with raw D11 token in message & variable is decoded by worker!
  work_manual <- list(
    work_id = "w-d11-2",
    view_refs = list(list(dataset_id = "ds-1", path = enc$manifest_path)),
    payload = list(
      module = "D11Mod",
      analysis = "EncodedManual",
      module_version = "0.1.0",
      options = list(group = d2t[["Treatment Group"]])
    )
  )
  out_man <- execute_work_item(work_manual, list(D11Mod = mod), use_cache = FALSE)
  expect_equal(out_man$status, "validationError")
  expect_length(out_man$option_errors, 1L)
  expect_equal(out_man$option_errors[[1L]]$option, "group")
  expect_equal(out_man$option_errors[[1L]]$variable, "Treatment Group")
  expect_equal(out_man$option_errors[[1L]]$message, "Custom check failed for Treatment Group.")
  expect_equal(out_man$option_errors[[1L]]$code, "custom_check")
  payload_man <- jaspNg:::.build_analysis_result_payload(out_man)
  raw_json_man <- jasp_to_json(payload_man)
  expect_false(grepl("jasp_enc_hex_", raw_json_man, fixed = TRUE))
  expect_true(grepl('"option_errors":\\[\\{', raw_json_man, perl = TRUE))

  # Plain jasp_validation_error without option_errors omits `option_errors` from wire payload
  work_plain <- list(
    work_id = "w-d11-3",
    view_refs = list(list(dataset_id = "ds-1", path = enc$manifest_path)),
    payload = list(
      module = "D11Mod",
      analysis = "PlainErr",
      module_version = "0.1.0",
      options = list()
    )
  )
  out_plain <- execute_work_item(work_plain, list(D11Mod = mod), use_cache = FALSE)
  expect_equal(out_plain$status, "validationError")
  expect_null(out_plain$option_errors)
  payload_plain <- jaspNg:::.build_analysis_result_payload(out_plain)
  expect_false("option_errors" %in% names(payload_plain))
})

test_that("run_worker emits option_errors as a JSON array on wire validationError over NNG", {
  skip_if_not_installed("nanonext")

  td <- tempfile("jasp_worker_opterr_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  ctrl_url <- paste0("ipc://", file.path(td, "ctrl.sock"))
  ch_url   <- paste0("ipc://", file.path(td, "ch.sock"))
  out_dir  <- file.path(td, "out")
  dir.create(out_dir)

  df <- data.frame(
    `Group Label` = factor(c("A", "B", "C", "A")),
    check.names = FALSE
  )
  enc <- jasp_make_encoded_dataset(df, file.path(td, "v3_ds"))
  d2t <- enc$display_to_token

  rep_sock <- nanonext::socket("rep", listen = ctrl_url)
  on.exit(try(nanonext::reap(rep_sock), silent = TRUE), add = TRUE)
  ch_sock <- nanonext::socket("poly", listen = ch_url)
  on.exit(try(nanonext::reap(ch_sock), silent = TRUE), add = TRUE)

  lib_paths <- .libPaths()
  pkg_root <- tryCatch(
    normalizePath(testthat::test_path("..", ".."), winslash = "/", mustWork = TRUE),
    error = function(e) ""
  )
  load_stmt <- if (nzchar(pkg_root) && file.exists(file.path(pkg_root, "DESCRIPTION")) &&
                   requireNamespace("pkgload", quietly = TRUE)) {
    sprintf("pkgload::load_all(%s, quiet = TRUE)", deparse(pkg_root))
  } else {
    "library(jaspNg)"
  }

  mod_script <- file.path(td, "run_opterr_worker.R")
  worker_code <- sprintf('
    .libPaths(%s)
    %s

    CheckOpts <- jasp_options(
      grouping_variable = opt_var(min_levels = 2L, max_levels = 2L)
    )
    check_an <- jasp_analysis("CheckTwo", options = CheckOpts) %%jasp%% function(data, opts) {
      rep <- jasp_report()
      rep$text("ok", "ok")
      rep
    }
    mod <- jasp_module("ErrMod", version = "0.1.0", analyses = list(CheckTwo = check_an))
    run_worker(control_url = %s, modules = list(ErrMod = mod), use_cache = FALSE)
  ', paste(deparse(lib_paths), collapse = ""), load_stmt, deparse(ctrl_url))
  writeLines(worker_code, mod_script)

  rscript <- file.path(R.home("bin"), "Rscript")
  system2(rscript, c("--vanilla", mod_script), wait = FALSE,
          stdout = file.path(td, "worker.out"), stderr = file.path(td, "worker.err"))

  reg_raw <- nanonext::recv(rep_sock, mode = "raw", block = 10000L)
  expect_false(jaspNg:::.is_nng_err(reg_raw))
  nanonext::send(rep_sock, pack_frame(list(
    v = 1L, type = "register_ack", ok = TRUE,
    runner_id = "w-opterr-1", channel_url = ch_url
  )), mode = "raw", block = 5000L)
  Sys.sleep(0.15)

  work_msg <- list(
    v = 1L,
    id = "w-err-1",
    type = "work",
    work_id = "job-err-1",
    output_dir = out_dir,
    view_refs = list(list(dataset_id = "ds-1", path = enc$manifest_path)),
    payload = list(
      module = "ErrMod",
      analysis = "CheckTwo",
      module_version = "0.1.0",
      options = list(groupingVariable = d2t[["Group Label"]])
    )
  )
  nanonext::send(ch_sock, pack_frame(work_msg), mode = "raw", block = 5000L)

  terminal_raw <- NULL
  terminal_msg <- NULL
  deadline <- proc.time()[["elapsed"]] + 10
  while (proc.time()[["elapsed"]] < deadline) {
    raw <- nanonext::recv(ch_sock, mode = "raw", block = 500L)
    if (jaspNg:::.is_nng_err(raw)) next
    msg <- unpack_frame(raw)$msg
    if (identical(msg$type, "result") && identical(msg$work_id, "job-err-1") && !identical(msg$status, "running")) {
      terminal_raw <- raw
      terminal_msg <- msg
      break
    }
  }

  nanonext::send(ch_sock, pack_frame(list(v = 1L, id = "sd-1", type = "shutdown")), mode = "raw", block = 5000L)

  expect_false(is.null(terminal_msg))
  expect_equal(terminal_msg$status, "validationError")

  # Inspect raw JSON bytes on the wire to prove length-1 option_errors is a JSON array `[...]`!
  json_len <- readBin(terminal_raw[1:4], what = "integer", n = 1L, size = 4L, endian = "big")
  json_txt <- rawToChar(terminal_raw[5:(4L + json_len)])
  expect_true(grepl('"option_errors":\\[\\{', json_txt, perl = TRUE))
  expect_false(grepl("jasp_enc_hex_", json_txt, fixed = TRUE))

  expect_null(names(terminal_msg$payload$option_errors))
  expect_length(terminal_msg$payload$option_errors, 1L)
  expect_equal(terminal_msg$payload$option_errors[[1L]]$option, "groupingVariable")
  expect_equal(terminal_msg$payload$option_errors[[1L]]$variable, "Group Label")
  expect_equal(terminal_msg$payload$option_errors[[1L]]$code, "max_levels")
  expect_equal(
    terminal_msg$payload$option_errors[[1L]]$message,
    "Maximum number of levels is 2. Variable Group Label has 3 levels."
  )
})
