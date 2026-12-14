test_that("RStudio job scripts preserve literal paths and ports", {
  path <- "C:\\Users\\O'Brien\\My files\\fred_explorer"
  start_explorer_job(path, 3912L, run_job = function(path, name, importEnv, exportEnv) {
    on.exit(unlink(path))
    script <- parse(file = path)[[1]]
    expect_identical(script[[3]]$appDir, "C:\\Users\\O'Brien\\My files\\fred_explorer")
    expect_identical(script[[3]]$port, 3912L)
    expect_false(importEnv)
    expect_identical(exportEnv, "")
  })
})

test_that("a failed job reports the cause and only launches in the console", {
  old <- Sys.getenv("SHINY_FRED_AUTOCLOSE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("SHINY_FRED_AUTOCLOSE") else Sys.setenv(SHINY_FRED_AUTOCLOSE = old))
  local_mocked_bindings(check_rstudio = function() TRUE,
                        start_explorer_job = function(...) stop("job submission failed"))
  local_mocked_bindings(runApp = function(...) "console", .package = "shiny")
  expect_message(result <- run_explorer(in_background = TRUE, port = NULL,
                                        auto_close = FALSE), "job submission failed")
  expect_identical(result, "console")
})

test_that("missing app files stop before either launch path", {
  old <- Sys.getenv("SHINY_FRED_AUTOCLOSE", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("SHINY_FRED_AUTOCLOSE") else Sys.setenv(SHINY_FRED_AUTOCLOSE = old))
  local_mocked_bindings(check_rstudio = function() TRUE,
                        start_explorer_job = function(...) fail("Job submitted"))
  for (background in c(TRUE, FALSE)) {
    expect_error(run_app(app = "missing-app", port = NULL, in_background = background),
                 "Could not find the app directory")
  }
})
