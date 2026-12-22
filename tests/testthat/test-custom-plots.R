test_that("SVG and PNG custom plot recipes persist JSON + Arrow sidecars and re-render with CAS caching", {
  td <- tempfile("jasp_ng_cplot_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  svg_rec <- jaspNg::jasp_plot_recipe(
    "test_r_svg_diag",
    format = "svg",
    resizable = TRUE,
    params = list(
      jaspNg::jasp_plot_param("layout", "Layout", choices = c("horizontal", "tree"), default = "horizontal"),
      jaspNg::jasp_plot_param("show_weights", "Show weights", default = TRUE),
      jaspNg::jasp_plot_param("accent_color", "Accent color", default = "#1D4ED8", color = TRUE)
    )
  ) %jasp% function(args, data, ctx) {
    sprintf(
      '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d"><rect fill="%s"/><text>%s:%s:%d:%dx%d</text></svg>',
      ctx$width, ctx$height, ctx$background,
      as.character(args$label %||% "Demo"),
      as.character(ctx$params$layout %||% "horizontal"),
      as.integer(isTRUE(ctx$params$show_weights)),
      ctx$width, ctx$height
    )
  }

  png_rec <- jaspNg::jasp_plot_recipe(
    "test_r_png_pts",
    format = "png",
    resizable = TRUE,
    params = list(
      jaspNg::jasp_plot_param("pch", "Point shape", default = 19L, min = 1L, max = 25L, step = 1L)
    )
  ) %jasp% function(args, data, ctx) {
    pts <- data$points
    stopifnot(is.data.frame(pts), nrow(pts) > 0L)
    tmp <- tempfile(fileext = ".png")
    on.exit(unlink(tmp), add = TRUE)
    if (requireNamespace("ragg", quietly = TRUE)) {
      ragg::agg_png(tmp, width = ctx$pixel_width, height = ctx$pixel_height, units = "px", res = ctx$dpi, background = ctx$background)
    } else {
      grDevices::png(tmp, width = ctx$pixel_width, height = ctx$pixel_height, units = "px", res = ctx$dpi, bg = ctx$background)
    }
    graphics::par(mar = c(2, 2, 1.5, 1))
    graphics::plot(pts$x, pts$y, pch = as.integer(ctx$params$pch %||% 19L), main = args$title)
    grDevices::dev.off()
    readBin(tmp, what = "raw", n = file.info(tmp)$size)
  }

  fixed_rec <- jaspNg::jasp_plot_recipe("test_r_fixed_badge", format = "svg", resizable = FALSE) %jasp%
    function(args, data, ctx) {
      sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d"/>', ctx$width, ctx$height)
    }

  an <- jaspNg::jasp_analysis("CustomPlotTest", input_mode = "none") %jasp% function(opts) {
    rep <- jaspNg::jasp_report()
    rep$custom_plot("diag", "Diagram", recipe = svg_rec, args = list(label = "ModelR"), width = 480L, height = 320L)
    rep$custom_plot(
      "scatter",
      "Scatter PNG",
      recipe = png_rec,
      args = list(title = "Arrow Points"),
      data = list(points = data.frame(x = c(1, 2, 3, 4), y = c(2, 4, 3, 5))),
      width = 240L,
      height = 160L
    )
    rep$custom_plot("badge", "Fixed Badge", recipe = fixed_rec, args = list(), width = 200L, height = 80L)
    rep
  }

  out <- jaspNg::jasp_run_analysis(an, data = NULL, options = list(), output_dir = td)
  jaspNg::expect_valid_document(out$document)
  nodes <- stats::setNames(out$document$nodes, vapply(out$document$nodes, `[[`, character(1L), "id"))

  expect_equal(nodes$diag$format, "svg")
  expect_equal(nodes$diag$defaultDpi, 96L)
  expect_true(isTRUE(nodes$diag$recipe$resizable))
  expect_true(file.exists(file.path(td, nodes$diag$asset)))
  expect_true(file.exists(file.path(td, nodes$diag$recipe$argsRef)))
  svg_txt <- paste(readLines(file.path(td, nodes$diag$asset), warn = FALSE), collapse = "\n")
  expect_true(grepl("ModelR:horizontal:1:480x320", svg_txt, fixed = TRUE))

  expect_equal(nodes$scatter$format, "png")
  expect_equal(nodes$scatter$defaultDpi, 192L)
  expect_true(isTRUE(nodes$scatter$recipe$resizable))
  expect_true(file.exists(file.path(td, nodes$scatter$recipe$dataRefs$points)))
  init_raw <- readBin(file.path(td, nodes$scatter$asset), "raw", n = 24L)
  expect_equal(init_raw[1:8], as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
  init_w <- readBin(init_raw[17:20], "integer", size = 4L, endian = "big")
  init_h <- readBin(init_raw[21:24], "integer", size = 4L, endian = "big")
  expect_equal(init_w, 480L)
  expect_equal(init_h, 320L)

  expect_false(isTRUE(nodes$badge$recipe$resizable))

  # Worker execute_plot_render_item re-renders PNG at 400x300 @ 300 DPI + CAS cache hit!
  mod <- jaspNg::jasp_module(
    name         = "jaspTestCustomNg",
    version      = "0.1.0",
    analyses     = list(CustomPlotTest = an),
    plot_recipes = list(test_r_svg_diag = svg_rec, test_r_png_pts = png_rec, test_r_fixed_badge = fixed_rec)
  )
  pr_work <- list(
    kind       = "plot_render",
    output_dir = td,
    payload    = list(
      module         = "jaspTestCustomNg",
      module_version = "0.1.0",
      owner_work_id  = "a0",
      owner_revision = 0L,
      node_id        = "scatter",
      recipe         = "test_r_png_pts",
      recipe_key     = nodes$scatter$recipe$key,
      args_ref       = nodes$scatter$recipe$argsRef,
      data_refs      = nodes$scatter$recipe$dataRefs,
      format         = "png",
      width          = 400L,
      height         = 300L,
      dpi            = 300L,
      theme          = list(mode = "dark"),
      params         = list(pch = 17L)
    )
  )
  pr_res <- jaspNg::execute_plot_render_item(pr_work, list(jaspTestCustomNg = mod))
  expect_equal(pr_res$status, "complete")
  expect_true(startsWith(pr_res$payload$asset, "renders/"))
  hi_raw <- readBin(file.path(td, pr_res$payload$asset), "raw", n = 24L)
  expect_equal(hi_raw[1:8], as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a)))
  hi_w <- readBin(hi_raw[17:20], "integer", size = 4L, endian = "big")
  hi_h <- readBin(hi_raw[21:24], "integer", size = 4L, endian = "big")
  expect_equal(hi_w, as.integer(round(400 * 300 / 96)))
  expect_equal(hi_h, as.integer(round(300 * 300 / 96)))

  # Repeat render hits CAS cache directly
  cached <- jaspNg::jasp_render_saved_plot_recipe(
    png_rec,
    output_dir = td,
    recipe_key = nodes$scatter$recipe$key,
    args_ref   = nodes$scatter$recipe$argsRef,
    data_refs  = nodes$scatter$recipe$dataRefs,
    format     = "png",
    width      = 400L,
    height     = 300L,
    dpi        = 300L,
    theme      = list(mode = "dark"),
    params     = list(pch = 17L)
  )
  expect_true(isTRUE(cached$cache_hit))
  expect_equal(cached$asset, pr_res$payload$asset)
})

test_that("custom plot recipes reject closures, data.frames in args, and path traversal", {
  td <- tempfile("jasp_ng_cplot_err_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  rec <- jaspNg::jasp_plot_recipe("test_r_err_svg", format = "svg") %jasp%
    function(args, data, ctx) "<svg/>"

  rep <- jaspNg::jasp_report()
  expect_error(
    rep$custom_plot("bad1", "Bad", recipe = rec, args = list(fn = function(x) x), output_dir = td),
    "closure-free"
  )
  expect_error(
    rep$custom_plot("bad2", "Bad", recipe = rec, args = list(df = data.frame(a = 1:3)), output_dir = td),
    "Arrow IPC sidecar"
  )

  mod <- jaspNg::jasp_module(
    name         = "jaspTestErrNg",
    version      = "0.1.0",
    analyses     = list(Dummy = function(opts) jaspNg::jasp_report()),
    plot_recipes = list(test_r_err_svg = rec)
  )
  bad_pr <- jaspNg::execute_plot_render_item(
    list(
      kind = "plot_render",
      output_dir = td,
      payload = list(
        module = "jaspTestErrNg",
        module_version = "0.1.0",
        node_id = "bad",
        recipe = "test_r_err_svg",
        recipe_key = "k",
        args_ref = "../escape.json",
        format = "svg",
        width = 480L,
        height = 320L,
        dpi = 96L
      )
    ),
    list(jaspTestErrNg = mod)
  )
  expect_equal(bad_pr$status, "fatalError")
  expect_true(grepl("Unsafe|escapes", bad_pr$payload$error))
})
