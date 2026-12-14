test_that("offline read_fred and load_fred_data preserve test statistics and numeric p-values", {
  skip_on_cran()
  old_offline <- Sys.getenv("FRED_OFFLINE", unset = NA)
  on.exit({
    if (is.na(old_offline)) Sys.unsetenv("FRED_OFFLINE") else Sys.setenv(FRED_OFFLINE = old_offline)
  }, add = TRUE)
  use_FReD_offline(TRUE)

  d_char <- read_fred(retain_es_as_character = TRUE)
  expect_true(is.numeric(d_char$pval_value_o) && is.numeric(d_char$pval_value_r))
  expect_true(is.character(d_char$es_value_o) && is.character(d_char$es_value_r))
  expect_true(is.numeric(read_fred(retain_es_as_character = FALSE)$es_value_o))

  fred <- suppressWarnings(suppressMessages(load_fred_data()))
  expect_gt(sum(!is.na(fred$es_o)), 1100)
  expect_gt(sum(!is.na(fred$es_r)), 1100)
})

test_that("clean_variables and coerce_to_numeric handle scientific notation, factors, and missing id_var", {
  df <- data.frame(
    n_o = factor(c("100", "50")),
    n_r = c("120", "bad"),
    pval_value_o = c("4.02E-22", "0.05"),
    pval_value_r = c("5.66E-15", "0.12"),
    url_r = c(NA_character_, NA_character_),
    ref_o = c("Smith (2020)", "Jones (2019)"),
    stringsAsFactors = FALSE
  )

  expect_warning(coerced <- coerce_to_numeric(df, c("n_o", "n_r"), id_var = NULL, verbose = TRUE), "has issues in IDs: 2")
  expect_equal(coerced$n_o, c(100, 50))
  expect_equal(coerced$n_r, c(120, NA_real_))

  cleaned <- clean_variables(df)
  expect_true(is.numeric(cleaned$pval_value_o) && cleaned$pval_value_o[1] < 0.05)
})

test_that("update_offline_data reports failure on unreadable files without overwriting snapshots", {
  old_offline <- Sys.getenv("FRED_OFFLINE", unset = NA)
  on.exit({
    if (is.na(old_offline)) Sys.unsetenv("FRED_OFFLINE") else Sys.setenv(FRED_OFFLINE = old_offline)
  }, add = TRUE)
  use_FReD_offline(TRUE)

  bad_file <- tempfile(fileext = ".xlsx")
  writeLines("not a valid xlsx file", bad_file)
  on.exit(unlink(bad_file), add = TRUE)

  snap_path <- system.file("extdata", "snapshot", "data.RDS", package = "FReD")
  mtime_before <- file.info(snap_path)$mtime

  res <- suppressWarnings(suppressMessages(update_offline_data(data_file = bad_file, items = "data")))
  expect_equal(res$failed, "data")
  expect_equal(file.info(snap_path)$mtime, mtime_before)
  expect_true(get_param("FRED_OFFLINE"))
})

test_that("read_fred_file reads Zenodo-style CSV and detects xlsx by content", {
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  # Zenodo's fred.csv: UTF-8 with BOM, all fields quoted, CRLF line endings, empty cells for missing
  lines <- c(
    '"effect_uid","ref_o","es_value_o","es_type_o","n_o","es_value_r","es_type_r","n_r","notes"',
    '"fe00001","Smith & Jones (2020)","t(48) = 2.1","test statistic","50","0.3","r","120",""'
  )
  con <- file(csv, "wb")
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  writeBin(charToRaw(paste0(paste(lines, collapse = "\r\n"), "\r\n")), con)
  close(con)

  d <- read_fred_file(csv)
  expect_equal(names(d)[1], "effect_uid")
  expect_equal(d$ref_o, "Smith & Jones (2020)")
  expect_equal(d$es_value_o, "t(48) = 2.1")
  expect_true(is.na(d$notes))
  expect_false(is_xlsx_file(csv))

  xlsx_no_ext <- tempfile()
  on.exit(unlink(xlsx_no_ext), add = TRUE)
  openxlsx::write.xlsx(d, xlsx_no_ext)
  expect_true(is_xlsx_file(xlsx_no_ext))
  expect_equal(read_fred_file(xlsx_no_ext)$ref_o, "Smith & Jones (2020)")

  bad <- tempfile(fileext = ".csv")
  on.exit(unlink(bad), add = TRUE)
  writeLines(c("a,b", "1,2"), bad)
  expect_error(read_fred_file(bad), "lacks the columns")
})

test_that("Zenodo creators are formatted as APA names", {
  expect_equal(format_creator("Deressa, Teshome Kebede"), "Deressa, T. K.")
  expect_equal(format_creator("Lach, Radoslaw P."), "Lach, R. P.")
  expect_equal(format_creator("Doe, Jean-Paul"), "Doe, J.-P.")
  expect_equal(format_creator("FORRT"), "FORRT")
})

test_that("the codebook comes from the Zenodo version of FRED_DATA_URL", {
  old_url <- Sys.getenv("FRED_DATA_URL", unset = NA)
  on.exit(if (is.na(old_url)) Sys.unsetenv("FRED_DATA_URL") else Sys.setenv(FRED_DATA_URL = old_url), add = TRUE)
  Sys.setenv(FRED_DATA_URL = "https://zenodo.org/api/records/24462293/files/fred.csv/content")
  expect_equal(fred_codebook_url(), "https://zenodo.org/api/records/24462293/files/fred_codebook.csv/content")
})

test_that("update_offline_data reports failed online fetches instead of re-saving the snapshot", {
  old_offline <- Sys.getenv("FRED_OFFLINE", unset = NA)
  on.exit({
    if (is.na(old_offline)) Sys.unsetenv("FRED_OFFLINE") else Sys.setenv(FRED_OFFLINE = old_offline)
  }, add = TRUE)
  use_FReD_offline(TRUE)
  local_mocked_bindings(zenodo_latest_record = function(...) stop("Zenodo unreachable"))
  rm(list = intersect(c("changelog", "citation"), ls(.cache)), envir = .cache)

  paths <- vapply(c("data_changelog", "citation"), function(item) {
    system.file("extdata", "snapshot", paste0(item, ".RDS"), package = "FReD")
  }, character(1))
  mtimes_before <- file.info(paths)$mtime

  res <- suppressMessages(update_offline_data(items = c("data_changelog", "citation")))
  expect_equal(res$failed, c("data_changelog", "citation"))
  expect_equal(file.info(paths)$mtime, mtimes_before)
})

test_that("codebooks are cached by URL", {
  write_codebook <- function(variable) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(Variable = variable, Description = "test"), path, row.names = FALSE)
    path
  }
  cb1 <- write_codebook("first_var")
  cb2 <- write_codebook("second_var")
  on.exit(unlink(c(cb1, cb2)), add = TRUE)
  on.exit(rm(list = intersect(c("codebook", "codebook_url"), ls(.cache)), envir = .cache), add = TRUE)

  expect_equal(fetch_codebook(paste0("file://", cb1))$Variable[1], "first_var")
  expect_equal(fetch_codebook(paste0("file://", cb2))$Variable[1], "second_var")
})

test_that("safe_read_fred warns before falling back to the URL", {
  bad <- tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), bad)
  good <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(es_value_o = "0.3", es_type_o = "r", n_o = 50,
                              es_value_r = "0.2", es_type_r = "r", n_r = 100), good, row.names = FALSE)
  on.exit(unlink(c(bad, good)), add = TRUE)

  expect_warning(d <- safe_read_fred(bad, paste0("file://", good)), "Could not read the FReD data")
  expect_equal(nrow(d), 1)
})

test_that("citations and downloads follow the selected Zenodo version", {
  old <- Sys.getenv(c("FRED_DATA_URL", "FRED_DATA_FILE", "FRED_OFFLINE"), unset = NA)
  on.exit({
    Sys.unsetenv(names(old))
    do.call(Sys.setenv, as.list(old[!is.na(old)]))
  }, add = TRUE)
  calls <- character()
  local_mocked_bindings(
    .cache = new.env(parent = emptyenv()),
    download.file = function(url, destfile, ...) writeLines(url, destfile),
    zenodo_get_json = function(url) {
      calls <<- c(calls, url)
      id <- basename(url)
      if (id == "999") stop("unreachable")
      list(id = as.integer(id), doi = paste0("10.5281/zenodo.", id),
           metadata = list(creators = list(list(name = "FORRT")), title = "FReD",
                           publication_date = "2026-11-23"))
    }
  )
  pin <- function(id) {
    Sys.setenv(FRED_DATA_URL = paste0("https://zenodo.org/api/records/", id, "/files/fred.csv/content"))
  }
  Sys.setenv(FRED_OFFLINE = "FALSE", FRED_DATA_FILE = "")
  pin(24462293)
  first <- get_param("FRED_DATA_FILE")
  on.exit(unlink(first), add = TRUE)
  cit <- create_citation(cache = FALSE)
  expect_match(cit, "10.5281/zenodo.24462293", fixed = TRUE)
  expect_identical(attr(cit, "publication_date"), "2026-11-23")
  expect_identical(create_citation(), cit)
  expect_identical(calls, "https://zenodo.org/api/records/24462293")

  Sys.setenv(FRED_DATA_URL = "https://zenodo.org/records/24462293/files/fred.csv?download=1")
  expect_identical(create_citation(), cit)
  expect_identical(calls, "https://zenodo.org/api/records/24462293")
  expect_identical(create_citation(cache = FALSE), cit)
  expect_length(calls, 2L)
  expect_identical(fred_codebook_url(), "https://zenodo.org/api/records/24462293/files/fred_codebook.csv/content")
  Sys.setenv(FRED_DATA_URL = "https://example.org/records/24462293/files/fred.csv?download=1")
  expect_null(fred_record_id())

  pin(24475962)
  second <- get_param("FRED_DATA_FILE")
  on.exit(unlink(second), add = TRUE)
  expect_identical(readLines(second), Sys.getenv("FRED_DATA_URL"))
  expect_match(create_citation(), "10.5281/zenodo.24475962", fixed = TRUE)
  invalidate_fred_download()
  expect_identical(Sys.getenv("FRED_DATA_FILE"), "")
  Sys.setenv(FRED_DATA_FILE = first)
  invalidate_fred_download()
  expect_identical(get_param("FRED_DATA_FILE"), first)
  expect_true(file.exists(first))
  pin(999)
  expect_match(create_citation(), "Citation unavailable")
  expect_false(grepl("doi.org", create_citation()))
  Sys.setenv(FRED_OFFLINE = "TRUE")
  expect_identical(create_citation(), return_inbuilt("citation"))
})
