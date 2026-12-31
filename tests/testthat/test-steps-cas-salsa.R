test_that("%jasp% and functional jasp_step preserve formals, missing(), NULL defaults, lexical defaults, and avoid parameter collisions", {
  OFFSET <- 10L

  # Parameters deliberately include names like nm, val, fmls, fn, meta, args
  fn_infix <- jasp_step(name = "collision_test", cache = "auto") %jasp%
    function(nm, val = NULL, fmls = length(nm) + OFFSET, meta = 1L) {
      list(
        nm = nm,
        val_is_null = is.null(val),
        val_missing = missing(val),
        fmls = fmls,
        meta = meta
      )
    }

  # Dual-mode functional style
  fn_direct <- jasp_step(function(a, b = 2L) a + b, name = "direct_add")

  expect_equal(names(formals(fn_infix)), c("nm", "val", "fmls", "meta"))
  expect_equal(names(formals(fn_direct)), c("a", "b"))

  r1 <- fn_infix(c(1, 2, 3))
  expect_true(r1$val_is_null)
  expect_true(r1$val_missing)
  expect_equal(r1$fmls, 13L)
  expect_equal(r1$meta, 1L)

  r2 <- fn_infix(c(1, 2), val = NULL, meta = 99L)
  expect_true(r2$val_is_null)
  expect_false(r2$val_missing)
  expect_equal(r2$fmls, 12L)
  expect_equal(r2$meta, 99L)

  expect_equal(fn_direct(3L), 5L)
  expect_equal(fn_direct(3L, 4L), 7L)
})

test_that("direct CAS + O(1) STEP_REF provenance hits cache across runs and invalidates on upstream changes", {
  td <- tempfile("jasp_cas_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  cas <- jasp_local_disk_cas(file.path(td, "cas"))
  calls <- new.env(parent = emptyenv())
  calls$fit <- 0L
  calls$summary <- 0L

  fit_step <- jasp_step(name = "fit_linear", cache = "always") %jasp% function(view, center = FALSE) {
    calls$fit <- calls$fit + 1L
    df <- view$to_data_frame()
    x <- df[[1L]]
    if (isTRUE(center)) x <- x - mean(x)
    list(mean_val = mean(x), values = x)
  }

  summary_step <- jasp_step(name = "summarize_fit", cache = "always") %jasp% function(fit_obj, scale = 1.0) {
    calls$summary <- calls$summary + 1L
    list(scaled = fit_obj$mean_val * scale, n = length(fit_obj$values))
  }

  MyOpts <- jasp_options(
    col = opt_var(),
    center = opt_bool(default = FALSE),
    scale = opt_number(default = 1.0)
  )

  my_analysis <- jasp_analysis(name = "CasDemo", options = MyOpts) %jasp% function(data, opts) {
    report <- jasp_report()
    v <- data$select(opts$col)
    fit <- fit_step(v, center = opts$center)
    res <- summary_step(fit, scale = opts$scale)
    report$table(id = "out", title = "Out",
                 columns = list(jasp_col("scaled", "Scaled", "number")),
                 rows = list(list(scaled = res$scaled)))
    report
  }

  df <- data.frame(x = c(10, 20, 30), y = c(1, 2, 3))
  ds <- jasp_dataset_from_df(df, file.path(td, "d1.arrow"))

  # Run 1: cold miss on both steps
  r1 <- jasp_run_analysis(my_analysis, ds, list(col = "x", center = FALSE, scale = 2.0), cache = cas)
  expect_equal(calls$fit, 1L)
  expect_equal(calls$summary, 1L)
  expect_equal(r1$stats$misses_persisted, 2L)
  expect_equal(r1$stats$hits, 0L)

  # Run 2: identical options -> BOTH steps hit CAS (zero recompute)
  r2 <- jasp_run_analysis(my_analysis, ds, list(col = "x", center = FALSE, scale = 2.0), cache = cas)
  expect_equal(calls$fit, 1L)
  expect_equal(calls$summary, 1L)
  expect_equal(r2$stats$hits, 2L)

  # Run 3: only downstream `scale` changes -> `fit_step` HITS, `summary_step` MISSES
  r3 <- jasp_run_analysis(my_analysis, ds, list(col = "x", center = FALSE, scale = 5.0), cache = cas)
  expect_equal(calls$fit, 1L)
  expect_equal(calls$summary, 2L)
  expect_equal(r3$stats$hits, 1L)
  expect_equal(r3$stats$misses_persisted, 1L)

  # Run 4: column `y` modified in dataset, `x` unchanged -> BOTH hit!
  df2 <- data.frame(x = c(10, 20, 30), y = c(999, 999, 999))
  ds2 <- jasp_dataset_from_df(df2, file.path(td, "d2.arrow"))
  r4 <- jasp_run_analysis(my_analysis, ds2, list(col = "x", center = FALSE, scale = 5.0), cache = cas)
  expect_equal(calls$fit, 1L)
  expect_equal(calls$summary, 2L)
  expect_equal(r4$stats$hits, 2L)

  # Run 5: upstream `center` changes -> both miss & recompute
  r5 <- jasp_run_analysis(my_analysis, ds2, list(col = "x", center = TRUE, scale = 5.0), cache = cas)
  expect_equal(calls$fit, 2L)
  expect_equal(calls$summary, 3L)
})

test_that("Salsa dynamic read-tracking caches steps passed whole `opts` and whole `data` soundly", {
  td <- tempfile("jasp_salsa_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  cas <- jasp_local_disk_cas(file.path(td, "cas"))
  calls <- new.env(parent = emptyenv())
  calls$heavy <- 0L
  calls$branched <- 0L
  calls$tainted <- 0L

  # Step passed the FULL `data` and FULL `opts` (Mode B Salsa style!)
  heavy_step <- jasp_step(name = "salsa_heavy", cache = "always") %jasp% function(data, opts) {
    calls$heavy <- calls$heavy + 1L
    df <- data$select(opts$var)$to_data_frame()
    mean(df[[1L]]) * opts$mult
  }

  # Branched step: only reads `opts$extra` when `opts$mode == "B"`
  branched_step <- jasp_step(name = "salsa_branched", cache = "always") %jasp% function(opts) {
    calls$branched <- calls$branched + 1L
    if (identical(opts$mode, "A")) {
      100
    } else {
      200 + opts$extra
    }
  }

  # Tainted step: calls `as.list(opts)` -> must conservatively invalidate on ANY option change!
  tainted_step <- jasp_step(name = "salsa_tainted", cache = "always") %jasp% function(opts) {
    calls$tainted <- calls$tainted + 1L
    length(as.list(opts))
  }

  SalsaOpts <- jasp_options(
    var = opt_var(),
    mult = opt_number(default = 1.0),
    unrelated_plot_flag = opt_bool(default = FALSE),
    mode = opt_enum(c("A", "B"), default = "A"),
    extra = opt_number(default = 5.0)
  )

  salsa_analysis <- jasp_analysis(name = "SalsaDemo", options = SalsaOpts) %jasp% function(data, opts) {
    report <- jasp_report()
    m <- heavy_step(data, opts)
    b <- branched_step(opts)
    t_cnt <- tainted_step(opts)
    report$table(id = "res", title = "Salsa",
                 columns = list(jasp_col("m", "M", "number"), jasp_col("b", "B", "number"), jasp_col("t", "T", "int")),
                 rows = list(list(m = m, b = b, t = t_cnt)))
    report
  }

  df1 <- data.frame(x = c(2, 4, 6), unused = c(1, 2, 3))
  ds1 <- jasp_dataset_from_df(df1, file.path(td, "d1.arrow"))

  # Run 1: cold miss on all 3
  r1 <- jasp_run_analysis(salsa_analysis, ds1, list(var = "x", mult = 2.0, unrelated_plot_flag = FALSE, mode = "A", extra = 5), cache = cas)
  expect_equal(calls$heavy, 1L)
  expect_equal(calls$branched, 1L)
  expect_equal(calls$tainted, 1L)
  expect_equal(r1$document$nodes[[1L]]$rows[[1L]]$m, 8)
  expect_equal(r1$document$nodes[[1L]]$rows[[1L]]$b, 100)

  # Run 2: toggle `unrelated_plot_flag` AND `extra` (not read in mode "A") -> heavy & branched MUST HIT! tainted MUST MISS!
  r2 <- jasp_run_analysis(salsa_analysis, ds1, list(var = "x", mult = 2.0, unrelated_plot_flag = TRUE, mode = "A", extra = 99), cache = cas)
  expect_equal(calls$heavy, 1L)
  expect_equal(calls$branched, 1L)
  expect_equal(calls$tainted, 2L)
  expect_gte(r2$stats$salsa_hits, 2L)

  # Run 3: edit `unused` column in dataset (not selected by heavy_step) -> heavy & branched STILL HIT!
  df2 <- data.frame(x = c(2, 4, 6), unused = c(777, 888, 999))
  ds2 <- jasp_dataset_from_df(df2, file.path(td, "d2.arrow"))
  r3 <- jasp_run_analysis(salsa_analysis, ds2, list(var = "x", mult = 2.0, unrelated_plot_flag = TRUE, mode = "A", extra = 99), cache = cas)
  expect_equal(calls$heavy, 1L)
  expect_equal(calls$branched, 1L)
  expect_equal(calls$tainted, 2L)

  # Run 4: switch `mode = "B"` -> branched MUST MISS and record new trace including `extra`; heavy STILL HITS!
  r4 <- jasp_run_analysis(salsa_analysis, ds2, list(var = "x", mult = 2.0, unrelated_plot_flag = TRUE, mode = "B", extra = 10), cache = cas)
  expect_equal(calls$heavy, 1L)
  expect_equal(calls$branched, 2L)
  expect_equal(r4$document$nodes[[1L]]$rows[[1L]]$b, 210)

  # Run 5: in mode "B", change `extra = 25` -> branched MUST MISS (trace depends on `extra`)!
  r5 <- jasp_run_analysis(salsa_analysis, ds2, list(var = "x", mult = 2.0, unrelated_plot_flag = TRUE, mode = "B", extra = 25), cache = cas)
  expect_equal(calls$heavy, 1L)
  expect_equal(calls$branched, 3L)
  expect_equal(r5$document$nodes[[1L]]$rows[[1L]]$b, 225)

  # Run 6: switch back to `mode = "A"` -> multi-branch index STILL remembers the mode "A" trace and HITS!
  r6 <- jasp_run_analysis(salsa_analysis, ds2, list(var = "x", mult = 2.0, unrelated_plot_flag = FALSE, mode = "A", extra = 999), cache = cas)
  expect_equal(calls$heavy, 1L)
  expect_equal(calls$branched, 3L)
  expect_equal(r6$document$nodes[[1L]]$rows[[1L]]$b, 100)
})

test_that("nested Salsa steps propagate reads to parent step and externalptr/size guards work safely", {
  td <- tempfile("jasp_nested_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  cas <- jasp_local_disk_cas(file.path(td, "cas"))
  outer_calls <- 0L
  inner_calls <- 0L

  inner <- jasp_step(name = "inner_read", cache = "always") %jasp% function(opts) {
    inner_calls <<- inner_calls + 1L
    opts$secret_k * 2
  }
  outer <- jasp_step(name = "outer_wrap", cache = "always") %jasp% function(opts) {
    outer_calls <<- outer_calls + 1L
    inner(opts) + 1
  }

  Opts <- jasp_options(secret_k = opt_number(default = 3), noise = opt_bool(default = FALSE))
  an <- jasp_analysis(name = "NestedSalsa", options = Opts, input_mode = "none") %jasp% function(opts) {
    report <- jasp_report()
    v <- outer(opts)
    report$text("val", as.character(v))
    report
  }

  r1 <- jasp_run_analysis(an, NULL, list(secret_k = 3, noise = FALSE), cache = cas)
  expect_equal(outer_calls, 1L)
  expect_equal(inner_calls, 1L)

  # Toggling `noise` hits outer directly without even entering inner
  r2 <- jasp_run_analysis(an, NULL, list(secret_k = 3, noise = TRUE), cache = cas)
  expect_equal(outer_calls, 1L)
  expect_equal(inner_calls, 1L)

  # Changing `secret_k` (only read by inner!) MUST invalidate outer too!
  r3 <- jasp_run_analysis(an, NULL, list(secret_k = 10, noise = TRUE), cache = cas)
  expect_equal(outer_calls, 2L)
  expect_equal(inner_calls, 2L)
  expect_equal(r3$document$nodes[[1L]]$content, "21")

  # External pointer step skips disk persistence safely with a warning (no crash)
  ext_step <- jasp_step(name = "returns_arrow", cache = "always") %jasp% function(n) arrow::arrow_table(x = seq_len(n))
  an_ext <- jasp_analysis(name = "ExtDemo", input_mode = "none") %jasp% function(opts) {
    report <- jasp_report()
    tbl <- ext_step(3L)
    report$text("n", as.character(tbl$num_rows))
    report
  }
  expect_warning(
    r_ext <- jasp_run_analysis(an_ext, NULL, list(), cache = cas),
    regexp = "external pointer"
  )
  expect_equal(r_ext$document$nodes[[1L]]$content, "3")
})

test_that("LocalDiskCas enforces max_total_bytes LRU eviction", {
  td <- tempfile("jasp_lru_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  cas <- jasp_local_disk_cas(td, max_total_bytes = 2500L)
  payload <- as.raw(rep(65L, 1000L))
  cas$put("aaaa", payload)
  Sys.sleep(0.05)
  cas$put("bbbb", payload)
  Sys.sleep(0.05)
  cas$put("cccc", payload) # triggers eviction of oldest ("aaaa")

  expect_null(cas$get("aaaa"))
  expect_false(is.null(cas$get("cccc")))
})

test_that("character vector hashing preserves element boundaries, NA vs empty, encoding, and stays fast at 30k", {
  k <- function(x) hash_step_key("m", "f", 1L, list(x = x))

  expect_false(identical(k(c("ab", "c")), k(c("a", "bc"))))
  expect_false(identical(k(c("a", NA_character_)), k(c("a", ""))))

  s_utf8 <- "caf\u00e9"
  s_lat1 <- iconv(s_utf8, from = "UTF-8", to = "latin1")
  expect_identical(k(s_utf8), k(s_lat1))

  big_chr <- paste0("row_", seq_len(30000L))
  t0 <- proc.time()[["elapsed"]]
  kb <- k(big_chr)
  dt_ms <- (proc.time()[["elapsed"]] - t0) * 1000
  expect_true(nzchar(kb))
  expect_lt(dt_ms, 50)
  expect_false(identical(kb, k(c(big_chr[-30000L], "row_other"))))
})

test_that("plain named lists hash order-independently and stay distinct from S3-classed lists", {
  k <- function(x) hash_step_key("m", "f", 1L, list(x = x))

  expect_identical(k(list(b = 1, a = 2)), k(list(a = 2, b = 1)))
  expect_false(identical(
    k(list(a = 2, b = 1)),
    k(structure(list(a = 2, b = 1), class = "my_cls"))
  ))
})

test_that("CAS default caps are 512/128 MiB and disk-only skip tombstones prevent re-encoding across fresh instances", {
  expect_equal(DEFAULT_MAX_CAS_BYTES, 512 * 1024 * 1024)
  expect_equal(DEFAULT_MAX_CACHE_BYTES, 128 * 1024 * 1024)

  # Tombstone decode guard + atomic overwrite by real blob
  tomb_e <- .make_skip_tombstone("E")
  expect_identical(.skip_tombstone_reason(tomb_e), "E")
  expect_error(jasp_decode_value(tomb_e), regexp = "tombstone")

  td <- tempfile("jasp_tomb_")
  dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  cas_rep <- jasp_local_disk_cas(file.path(td, "rep"))
  rep_key <- paste(rep("a", 64), collapse = "")
  cas_rep$put(rep_key, tomb_e)
  expect_identical(.skip_tombstone_reason(cas_rep$get(rep_key)), "E")
  real_enc <- jasp_encode_value(list(ok = 123L))
  cas_rep$put(rep_key, real_enc$blob)
  expect_equal(jasp_decode_value(cas_rep$get(rep_key)), list(ok = 123L))

  # 1. Mode A too-large tombstone ("L") skips re-encoding on fresh CAS handle
  enc_calls <- 0L
  orig_enc <- jasp_encode_value
  large_dir <- file.path(td, "large_a")

  large_step <- jasp_step(name = "large_a", cache = "auto", max_cache_bytes = 256L) %jasp% function(n) {
    Sys.sleep(0.02)
    seq_len(n) + 0.5
  }
  an_large <- jasp_analysis(name = "LargeA", input_mode = "none") %jasp% function(opts) {
    v <- large_step(500L)
    r <- jasp_report()
    r$text("len", as.character(length(v)))
    r
  }

  testthat::local_mocked_bindings(
    jasp_encode_value = function(val) {
      enc_calls <<- enc_calls + 1L
      orig_enc(val)
    },
    .package = "jaspNg"
  )

  expect_warning(
    r1 <- jasp_run_analysis(an_large, NULL, list(), cache = jasp_local_disk_cas(large_dir), cas_threshold_ms = 15),
    regexp = "exceeding max_cache_bytes"
  )
  expect_equal(r1$stats$misses_skipped_large, 1L)
  expect_equal(enc_calls, 1L)

  r2 <- jasp_run_analysis(an_large, NULL, list(), cache = jasp_local_disk_cas(large_dir), cas_threshold_ms = 15)
  expect_equal(r2$stats$misses_skipped_large, 1L)
  expect_equal(r2$stats$hits, 0L)
  expect_equal(enc_calls, 1L)

  # 2. Mode B (Salsa) slow-encode tombstone ("E") skips re-encoding on fresh CAS handle
  enc_calls_s <- 0L
  salsa_dir <- file.path(td, "slow_salsa")
  Opts <- jasp_options(x = opt_int(default = 5L), noise = opt_bool(default = FALSE))
  slow_salsa_step <- jasp_step(name = "slow_salsa", cache = "auto") %jasp% function(opts) {
    Sys.sleep(0.02)
    opts$x * 3L
  }
  an_salsa <- jasp_analysis(name = "SlowSalsa", options = Opts, input_mode = "none") %jasp% function(opts) {
    v <- slow_salsa_step(opts)
    r <- jasp_report()
    r$text("v", as.character(v))
    r
  }

  testthat::local_mocked_bindings(
    jasp_encode_value = function(val) {
      enc_calls_s <<- enc_calls_s + 1L
      if (is.numeric(val) || is.integer(val)) Sys.sleep(0.03)
      orig_enc(val)
    },
    .package = "jaspNg"
  )

  s1 <- jasp_run_analysis(an_salsa, NULL, list(x = 5L, noise = FALSE), cache = jasp_local_disk_cas(salsa_dir), cas_threshold_ms = 15)
  expect_equal(s1$stats$misses_skipped_slow_encode, 1L)
  expect_equal(enc_calls_s, 2L) # 1 step payload + 1 Salsa index

  s2 <- jasp_run_analysis(an_salsa, NULL, list(x = 5L, noise = TRUE), cache = jasp_local_disk_cas(salsa_dir), cas_threshold_ms = 15)
  expect_equal(s2$stats$misses_skipped_slow_encode, 1L)
  expect_equal(enc_calls_s, 2L) # no re-encode on fresh handle!
})
