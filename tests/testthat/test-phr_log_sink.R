test_that("log sink receives errors, warnings and returned try failures", {
  events <- list()
  old <- phr_set_log_sink(function(level, origin, message, hint, source) {
    events[[length(events) + 1L]] <<- list(level = level, origin = origin, message = message, source = source)
  })
  on.exit(phr_set_log_sink(old), add = TRUE)

  suppressMessages(phr_warning("careful", origin = "Mod: A"))
  expect_equal(events[[1]]$level, "warning")
  expect_equal(events[[1]]$origin, "Mod: A")
  expect_match(events[[1]]$message, "careful")

  expect_error(phr_error("boom", origin = "Mod: B"))
  expect_equal(events[[2]]$level, "error")

  n <- length(events)
  res <- phr_try_step(stop("bad"), step = "Step 1")
  expect_false(res$success)
  expect_length(events, n + 1L)
  expect_equal(events[[n + 1L]]$source, "try_return")
  expect_equal(events[[n + 1L]]$origin, "Step 1")
})

test_that("phr_try with on_error = 'warn' logs exactly once", {
  n <- 0L
  old <- phr_set_log_sink(function(...) n <<- n + 1L)
  on.exit(phr_set_log_sink(old), add = TRUE)
  suppressMessages(phr_try(stop("x"), on_error = "warn", origin = "Mod: C"))
  expect_equal(n, 1L)
})

test_that("a failing sink never breaks error handling and can be cleared", {
  old <- phr_set_log_sink(function(...) stop("sink failure"))
  on.exit(phr_set_log_sink(old), add = TRUE)
  expect_no_error(suppressMessages(phr_warning("still works")))
  phr_set_log_sink(NULL)
  expect_null(.phr_env$log_sink)
  expect_error(phr_set_log_sink("not a function"))
})
