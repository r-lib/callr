test_that("rcmd works", {
  expect_equal(rcmd("config", "CC")$status, 0)
  expect_match(rcmd("config", "CC")$stdout, ".")
  gc()
})

test_that("rcmd show works", {
  expect_output(rcmd("config", "CC", show = TRUE), ".")
  gc()
})

test_that("rcmd echo works", {
  skip_if_not_installed("withr")
  withr::local_options(width = 500)
  expect_output(rcmd("config", "CC", echo = TRUE), "config\\s+CC")
  gc()
})

test_that("rcmd_safe", {
  expect_equal(rcmd_safe("config", "CC")$status, 0)
  gc()
})

test_that("wd argument", {
  tmp <- tempfile(fileext = ".R")
  tmpout <- paste0(tmp, "out")
  cat("print(getwd())", file = tmp)

  mywd <- getwd()

  rcmd("BATCH", c(tmp, tmpout), wd = tempdir())

  expect_equal(mywd, getwd())
  expect_match(
    paste(readLines(tmpout), collapse = "\n"),
    basename(tempdir())
  )
  gc()
})

test_that("fail_on_status", {
  skip_if_not_installed("withr")
  rand <- tempfile()
  expect_error(
    withr::with_dir(
      tempdir(),
      rcmd("BATCH", rand, fail_on_status = TRUE)
    ),
    "System command .* failed|System command error",
    class = "system_command_status_error"
  )
  expect_silent(
    out <- withr::with_dir(
      tempdir(),
      rcmd("BATCH", rand, fail_on_status = FALSE)
    )
  )
  expect_true(out$status != 0)
  gc()
})

test_that("command is included in result", {
  res <- rcmd_safe("config", "CC")
  expect_false(is.null(res$command))
  expect_true(is.character(res$command))
  gc()
})

test_that("stderr -> stdout", {
  lib <- test_temp_dir()
  pkg <- test_temp_dir()
  file.copy(test_path("fixtures/D1"), file.path(pkg, "DESCRIPTION"))
  out <- rcmd("INSTALL", c("-l", lib, pkg))
  expect_match(out$stdout, "No man pages found", useBytes = TRUE)
  expect_match(out$stderr, "installing help indices")

  out2 <- rcmd("INSTALL", c("-l", lib, pkg), stderr = "2>&1")
  expect_equal(out2$status, 0L)
  expect_match(
    out2$stdout,
    "installing.*No man pages found.*testing if installed package"
  )
  expect_null(out2$stderr)

  out3 <- test_temp_file(create = FALSE)
  rcmd("INSTALL", c("-l", lib, pkg), stdout = out3, stderr = out3)
  expect_match(
    readChar(out3, nchars = file.info(out3)$size),
    "installing.*No man pages found.*testing if installed package"
  )
  gc()
})

test_that("cleans up temp files", {
  skip_on_cran()

  rc <- function() {
    library(callr)
    scriptfile <- tempfile(fileext = ".R")

    old <- dir(tempdir(), pattern = "^callr-")

    result <- callr::rcmd("config", "CC")

    new <- setdiff(dir(tempdir(), "^callr-"), old)

    list(result = result, new = new)
  }

  out <- r(rc)
  expect_identical(out$result$status, 0L)
  expect_identical(out$new, character())
})

test_that("R processes started by an R CMD command keep R_LIBS", {
  # R CMD build and check give R processes they start, e.g. while building
  # vignettes, a temporary library via R_LIBS. callr's startup profiles
  # must not reach those processes and reset .libPaths().
  skip_on_cran()
  lib <- tempfile("grandchild-lib")
  dir.create(lib)
  script <- tempfile(fileext = ".R")
  out <- tempfile()
  on.exit(unlink(c(lib, script, out), recursive = TRUE), add = TRUE)
  code <- substitute(
    {
      Sys.setenv(R_LIBS = lib)
      writeLines(
        system2(
          file.path(R.home("bin"), "Rscript"),
          c("-e", shQuote("writeLines(normalizePath(.libPaths(), '/'))")),
          stdout = TRUE
        ),
        out
      )
    },
    list(lib = lib, out = out)
  )
  writeLines(deparse(code), script)

  rcmd("BATCH", c(script, tempfile()))

  expect_true(normalizePath(lib, "/") %in% readLines(out))
})

test_that("rcmd()'s startup code adds nothing to the output", {
  skip_on_cran()
  res <- rcmd("Rscript", c("-e", "cat('hello')"))
  expect_equal(res$stdout, "hello")
})
