test_that("run_worker speaks v1 NNG wire protocol end-to-end: register, streaming work, abort, multi-dataset, deregister", {
  skip_if_not_installed("nanonext")

  td <- tempfile("jasp_worker_e2e_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  mod_script <- file.path(td, "run_test_worker.R")
  ctrl_url <- paste0("ipc://", file.path(td, "ctrl.sock"))
  ch_url   <- paste0("ipc://", file.path(td, "ch.sock"))

  ds_left_path  <- file.path(td, "left.arrow")
  ds_right_path <- file.path(td, "right.arrow")
  arrow::write_feather(arrow::arrow_table(k = c(1L, 2L, 3L), v = c(10, 20, 30)), ds_left_path, compression = "uncompressed")
  arrow::write_feather(arrow::arrow_table(k = c(2L, 3L, 4L), w = c(200, 300, 400)), ds_right_path, compression = "uncompressed")

  out1 <- file.path(td, "out1")
  out2 <- file.path(td, "out2")
  dir.create(out1)
  dir.create(out2)

  # Spawn mock orchestrator sockets BEFORE launching worker subprocess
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
  worker_code <- sprintf('
    .libPaths(%s)
    %s

    FastOpts <- jasp_options(var = opt_var())
    fast_an <- jasp_analysis(name = "FastJoin", options = FastOpts, input_mode = "multi") %%jasp%% function(datasets, opts) {
      report <- jasp_report()
      pb <- jasp_progress("Reading slots", total = 2, min_interval_s = 0)
      pb$advance(1, "Merging slots")
      dl <- datasets$left$select(c("k", "v"))$to_data_frame()
      dr <- datasets$right$select(c("k", "w"))$to_data_frame()
      m <- merge(dl, dr, by = "k")
      report$table("joined", "Joined",
        columns = list(jasp_col("k", "K", "int"), jasp_col("v", "V", "number"), jasp_col("w", "W", "number")),
        rows = lapply(seq_len(nrow(m)), function(i) list(k = m$k[i], v = m$v[i], w = m$w[i]))
      )
      pb$finish("Done")
      report
    }

    SlowOpts <- jasp_options()
    slow_an <- jasp_analysis(name = "SlowAbortable", options = SlowOpts, input_mode = "none") %%jasp%% function(opts) {
      report <- jasp_report()
      # Deliberately wrap inside user tryCatch(error = ...) to prove jasp_cancelled is NOT swallowed!
      tryCatch({
        for (i in seq_len(300L)) {
          jasp_check_cancelled()
          Sys.sleep(0.01)
        }
      }, error = function(e) {
        report$text("swallowed", "BUG: cancellation was swallowed as error")
      })
      report
    }

    mod <- jasp_module("TestMod", version = "0.1.0", analyses = list(FastJoin = fast_an, SlowAbortable = slow_an))
    run_worker(control_url = %s, modules = list(TestMod = mod), use_cache = FALSE)
  ', paste(deparse(lib_paths), collapse = ""), load_stmt, deparse(ctrl_url))
  writeLines(worker_code, mod_script)

  rscript <- file.path(R.home("bin"), "Rscript")
  system2(rscript, c("--vanilla", mod_script), wait = FALSE,
          stdout = file.path(td, "worker.out"), stderr = file.path(td, "worker.err"))

  # 1. Receive `register` on control REP socket and reply `register_ack`
  reg_raw <- nanonext::recv(rep_sock, mode = "raw", block = 10000L)
  if (jaspNg:::.is_nng_err(reg_raw)) {
    err_txt <- if (file.exists(file.path(td, "worker.err"))) paste(readLines(file.path(td, "worker.err")), collapse = "\n") else ""
    fail(paste("Worker failed to register:", err_txt))
  }
  reg_msg <- unpack_frame(reg_raw)$msg
  expect_equal(reg_msg$type, "register")
  expect_equal(reg_msg$capabilities[[1L]]$kind, "analysis_ng")
  expect_equal(reg_msg$capabilities[[1L]]$name, "TestMod")
  expect_equal(reg_msg$environment$runtime, "r-ng")
  expect_equal(reg_msg$environment$view_formats, list("jasp-table-v3"))

  nanonext::send(rep_sock, pack_frame(list(
    v = 1L,
    type = "register_ack",
    ok = TRUE,
    runner_id = "w-test-1",
    channel_url = ch_url
  )), mode = "raw", block = 5000L)

  Sys.sleep(0.15)

  # 2. Send Work 1 (FastJoin with multi-dataset slots + same dataset_id self-join style view_refs)
  work1 <- list(
    v = 1L,
    id = "w1",
    type = "work",
    work_id = "job-fast-1",
    output_dir = out1,
    dataset_slots = list(left = "ds-1", right = "ds-1"),
    view_refs = list(
      list(dataset_id = "ds-1", slot = "left", path = ds_left_path),
      list(dataset_id = "ds-1", slot = "right", path = ds_right_path)
    ),
    payload = list(module = "TestMod", analysis = "FastJoin", module_version = "0.1.0", options = list())
  )
  nanonext::send(ch_sock, pack_frame(work1), mode = "raw", block = 5000L)

  saw_progress <- FALSE
  saw_partial <- FALSE
  terminal1 <- NULL
  deadline <- proc.time()[["elapsed"]] + 10
  while (proc.time()[["elapsed"]] < deadline) {
    raw <- nanonext::recv(ch_sock, mode = "raw", block = 500L)
    if (jaspNg:::.is_nng_err(raw)) next
    msg <- unpack_frame(raw)$msg
    if (identical(msg$type, "result") && identical(msg$work_id, "job-fast-1")) {
      if (identical(msg$status, "running")) {
        if (is.null(msg$payload$results)) saw_progress <- TRUE
        else saw_partial <- TRUE
      } else {
        terminal1 <- msg
        break
      }
    }
  }
  expect_true(saw_progress)
  expect_true(saw_partial)
  expect_false(is.null(terminal1))
  expect_equal(terminal1$status, "complete")
  expect_equal(terminal1$payload$results$schemaVersion, "neo-v2")
  expect_equal(length(terminal1$payload$results$nodes[[1L]]$rows), 2L) # keys 2 and 3 matched!
  expect_true(file.exists(file.path(out1, "results.json")))

  # 3. Send Work 2 (SlowAbortable), then immediately send abort -> must finish with status="aborted" quickly!
  work2 <- list(
    v = 1L,
    id = "w2",
    type = "work",
    work_id = "job-slow-2",
    output_dir = out2,
    payload = list(module = "TestMod", analysis = "SlowAbortable", module_version = "0.1.0", options = list())
  )
  nanonext::send(ch_sock, pack_frame(work2), mode = "raw", block = 5000L)
  Sys.sleep(0.08)
  t_abort <- proc.time()[["elapsed"]]
  nanonext::send(ch_sock, pack_frame(list(v = 1L, id = "ab-2", type = "abort", work_id = "job-slow-2")), mode = "raw", block = 5000L)

  terminal2 <- NULL
  deadline2 <- proc.time()[["elapsed"]] + 5
  while (proc.time()[["elapsed"]] < deadline2) {
    raw <- nanonext::recv(ch_sock, mode = "raw", block = 500L)
    if (jaspNg:::.is_nng_err(raw)) next
    msg <- unpack_frame(raw)$msg
    if (identical(msg$type, "result") && identical(msg$work_id, "job-slow-2") && !identical(msg$status, "running")) {
      terminal2 <- msg
      break
    }
  }
  abort_elapsed <- proc.time()[["elapsed"]] - t_abort
  expect_false(is.null(terminal2))
  expect_equal(terminal2$status, "aborted")
  expect_lt(abort_elapsed, 1.0)

  # 4. Send shutdown -> worker sends deregister on channel socket and exits cleanly
  nanonext::send(ch_sock, pack_frame(list(v = 1L, id = "sd-1", type = "shutdown")), mode = "raw", block = 5000L)
  dereg_msg <- NULL
  deadline3 <- proc.time()[["elapsed"]] + 5
  while (proc.time()[["elapsed"]] < deadline3) {
    raw <- nanonext::recv(ch_sock, mode = "raw", block = 500L)
    if (jaspNg:::.is_nng_err(raw)) next
    msg <- unpack_frame(raw)$msg
    if (identical(msg$type, "deregister")) {
      dereg_msg <- msg
      break
    }
  }
  expect_false(is.null(dereg_msg))
  expect_equal(dereg_msg$runner_id, "w-test-1")
})
