test_that("jasp_blake3 matches official BLAKE3 test vectors and Python blake3", {
  # Official BLAKE3 empty-input vector
  expect_equal(
    jasp_blake3(raw(0)),
    "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262"
  )
  # Official BLAKE3 "abc" vector
  expect_equal(
    jasp_blake3("abc"),
    "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85"
  )
  # Multi-chunk equivalence: streaming chunks must equal concatenated bytes
  big <- charToRaw(paste(rep("jasp-ng-sdk-blake3-chunk-", 200L), collapse = ""))
  c1 <- big[1:1234]
  c2 <- big[1235:3000]
  c3 <- big[3001:length(big)]
  expect_equal(jasp_blake3(big), jasp_blake3_chunks(list(c1, c2, c3)))

  # Mixed character + raw chunks
  expect_equal(
    jasp_blake3_chunks(list("jasp-data-v1", as.raw(0L), "ds-1")),
    jasp_blake3(c(charToRaw("jasp-data-v1"), as.raw(0L), charToRaw("ds-1")))
  )

  # Cross-check exact Python blake3 if python3 + blake3 is available
  py <- Sys.which("python3")
  if (nzchar(py)) {
    py_script <- "import blake3; h=blake3.blake3(b'jasp-data-v1\\x00ds-1\\x00row\\x00\\x00a=123\\x00'); print(h.hexdigest())"
    py_out <- tryCatch(
      suppressWarnings(system2(py, c("-c", shQuote(py_script)), stdout = TRUE, stderr = FALSE)),
      error = function(e) character(0)
    )
    if (length(py_out) == 1L && nchar(py_out) == 64L) {
      r_hex <- jasp_blake3_chunks(list("jasp-data-v1", as.raw(0L), "ds-1", as.raw(0L), "row", as.raw(0L), "", as.raw(0L), "a=123", as.raw(0L)))
      expect_equal(r_hex, py_out)
    }
  }
})

test_that("jasp_sexp_addr tracks SEXP identity in O(1)", {
  x <- list(a = 1:5)
  y <- x
  z <- list(a = 1:5)
  expect_type(jasp_sexp_addr(x), "character")
  expect_true(grepl("^0x[0-9a-f]+$", jasp_sexp_addr(x)))
  expect_equal(jasp_sexp_addr(x), jasp_sexp_addr(y))
  expect_false(identical(jasp_sexp_addr(x), jasp_sexp_addr(z)))
})

test_that("jasp_has_externalptr detects external pointers, weakrefs, connections, and survives cycles", {
  expect_false(jasp_has_externalptr(NULL))
  expect_false(jasp_has_externalptr(1:10))
  expect_false(jasp_has_externalptr(data.frame(x = 1:3, g = factor(c("a", "b", "a")))))
  expect_false(jasp_has_externalptr(stats::lm(mpg ~ wt, data = datasets::mtcars)))

  # Arrow Table holds C++ externalptr inside its R6 environment
  tbl <- arrow::arrow_table(x = 1:3)
  expect_true(jasp_has_externalptr(tbl))
  expect_true(jasp_has_externalptr(list(ok = 1, wrapped = list(tbl = tbl))))

  # Attribute holding an externalptr must be detected too
  v <- 1:5
  attr(v, "arrow_ref") <- tbl
  expect_true(jasp_has_externalptr(v))

  # Connection object must be detected
  con <- textConnection("hello")
  on.exit(close(con), add = TRUE)
  expect_true(jasp_has_externalptr(con))

  # Cyclic environments must terminate cleanly without infinite recursion
  e1 <- new.env(parent = emptyenv())
  e2 <- new.env(parent = emptyenv())
  e1$other <- e2
  e2$other <- e1
  expect_false(jasp_has_externalptr(e1))
  e2$ptr <- tbl
  expect_true(jasp_has_externalptr(e1))
})

test_that("jasp_with_seed is deterministic and restores .Random.seed", {
  set.seed(42)
  before <- .Random.seed
  a <- jasp_with_seed(12345L, stats::rnorm(5))
  after <- .Random.seed
  b <- jasp_with_seed(12345L, stats::rnorm(5))
  expect_equal(a, b)
  expect_identical(before, after)
})

test_that("jasp_strip_srcref handles required formals, NULL defaults, empty indexing args, and dev_mode code hashing", {
  # Function with required arg (empty symbol in formals), NULL default, and empty index `m[, 1]`
  f1 <- eval(parse(text = "function(view, y = NULL) {\n  # comment A\n  m <- matrix(1:4, 2, 2)\n  m[, 1]\n}", keep.source = TRUE))
  f2 <- eval(parse(text = "function(view, y = NULL) { m <- matrix(1:4, 2, 2); m[, 1] }", keep.source = TRUE))
  f3 <- eval(parse(text = "function(view, y = NULL) { m <- matrix(1:4, 2, 2); m[, 2] }", keep.source = TRUE))

  s1 <- jasp_strip_srcref(f1)
  s2 <- jasp_strip_srcref(f2)
  s3 <- jasp_strip_srcref(f3)
  expect_null(attr(s1, "srcref"))
  expect_equal(jasp_blake3(serialize(list(body(s1), formals(s1)), NULL)),
               jasp_blake3(serialize(list(body(s2), formals(s2)), NULL)))
  expect_false(identical(jasp_blake3(serialize(list(body(s1), formals(s1)), NULL)),
                         jasp_blake3(serialize(list(body(s3), formals(s3)), NULL))))
})

test_that("jasp_strip_model_env strips heavy formula/terms environments while preserving predict()", {
  fit <- stats::lm(mpg ~ wt + hp, data = datasets::mtcars)
  heavy_env <- new.env(parent = globalenv())
  heavy_env$huge <- numeric(10000)
  environment(fit$terms) <- heavy_env
  stripped <- jasp_strip_model_env(fit)
  expect_identical(environment(stripped$terms), baseenv())
  expect_equal(stats::predict(stripped, newdata = datasets::mtcars[1:3, ]),
               stats::predict(fit, newdata = datasets::mtcars[1:3, ]))
})
