testthat::test_that("No NA values are present in data frame created by import_ORFID", {
  test_data <- import_ORFID(testthat::test_path("testdata/tab_data.txt"), delim = "\t", verbose = FALSE)
  testthat::expect_true(sum(is.na(test_data)) == 0)
})

testthat::test_that("Only S and I data are retained when compiling data using import_ORFID", {
  test_data <- import_ORFID(testthat::test_path("testdata/tab_data.txt"), delim = "\t", verbose = FALSE)
  res <- unique(test_data$DTY)
  testthat::expect_true(all(res %in% c("I", "S")))
})

testthat::test_that("import_ORFID column classes of common columns are correct", {
  test_data <- import_ORFID(testthat::test_path("testdata/tab_data.txt"), delim = "\t", verbose = FALSE)
  test_data_select <- dplyr::select(test_data, DTY, ARR, DUR, TAG, SCD, NCD)
  res <- unname(unlist(lapply(test_data_select, class)))
  testthat::expect_equal(res,
                         c("character", "POSIXct", "POSIXt", "hms", "difftime", "character", "factor", "numeric"))
})

testthat::test_that("import_ORFID parses both colon and hms DUR formats", {
  lines <- readLines(testthat::test_path("testdata/tab_data.txt"), warn = FALSE)[1:27]
  standard_file <- tempfile(fileext = ".txt")
  hms_file <- tempfile(fileext = ".txt")
  mixed_file <- tempfile(fileext = ".txt")
  on.exit(unlink(c(standard_file, hms_file, mixed_file)), add = TRUE)

  writeLines(lines, standard_file)
  to_hms_dur <- function(line) {
    parts <- strsplit(line, "\t", fixed = TRUE)[[1]]
    if (length(parts) >= 4 && grepl("^[0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?$", parts[4])) {
      parts[4] <- sub("^([0-9]{2}):([0-9]{2}):([0-9]{2}(\\.[0-9]+)?)$", "\\1h\\2m\\3s", parts[4])
    }
    paste(parts, collapse = "\t")
  }
  hms_lines <- vapply(lines, to_hms_dur, character(1), USE.NAMES = FALSE)
  writeLines(hms_lines, hms_file)

  mixed_lines <- lines
  mixed_lines[18:22] <- vapply(lines[18:22], to_hms_dur, character(1), USE.NAMES = FALSE)
  writeLines(mixed_lines, mixed_file)

  expected_data <- import_ORFID(standard_file, delim = "\t", verbose = FALSE)
  hms_data <- testthat::expect_silent(import_ORFID(hms_file, delim = "\t", verbose = FALSE))
  mixed_data <- testthat::expect_silent(import_ORFID(mixed_file, delim = "\t", verbose = FALSE))

  testthat::expect_equal(hms_data$DUR, expected_data$DUR)
  testthat::expect_equal(mixed_data$DUR, expected_data$DUR)
  testthat::expect_false(anyNA(hms_data$DUR))
})

# Errors ----------------------------------------------------------------

testthat::test_that("import_ORFID produces an error with space delimited data", {
  testthat::expect_error(import_ORFID(testthat::test_path("testdata/space_data.txt"), delim = "\t", verbose = FALSE))
})

testthat::test_that("import_ORFID produces a warning when column TAG is not included", {
  testthat::expect_warning(import_ORFID(testthat::test_path("testdata/missing_tag_data.txt"), delim = "\t", verbose = FALSE))
})

testthat::test_that("import_ORFID produces a warning when column SCD is not included", {
  testthat::expect_warning(import_ORFID(testthat::test_path("testdata/missing_scd_data.txt"), delim = "\t", verbose = FALSE))
})