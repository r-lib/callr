test_that("create and run r_process", {
  options <- r_process_options(func = function() 1 + 1)
  x <- r_process$new(options)
  x$wait()
  expect_equal(x$get_result(), 2)
  rm(x)
  gc()
})

test_that("cleanup can close pipes on a finished process", {
  proc <- r_bg(
    function() cat("child output"),
    stdin = "|",
    stdout = "|",
    stderr = "|"
  )
  withr::defer(proc$kill())
  proc$wait(timeout = 10000L)
  expect_false(proc$is_alive())

  connections <- list(
    proc$get_input_connection(),
    proc$get_output_connection(),
    proc$get_error_connection(),
    proc$get_poll_connection()
  )
  descriptors <- function() {
    vapply(connections, processx::conn_get_fileno, integer(1))
  }
  expect_identical(proc$cleanup(), 0L)
  expect_identical(proc$read_all_output(), "child output")

  expect_identical(proc$cleanup(close_connections = TRUE), 0L)
  expect_identical(descriptors(), rep(-1L, length(connections)))
  expect_identical(proc$cleanup(close_connections = TRUE), 0L)
})
