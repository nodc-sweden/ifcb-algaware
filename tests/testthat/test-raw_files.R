# Lay out raw files the way iRfcb::ifcb_download_dashboard_data() does
write_raw_file <- function(raw_dir, sample_id, ext = "roi", subdir = NULL) {
  folder <- file.path(raw_dir, if (is.null(subdir)) substr(sample_id, 1, 9)
                      else subdir)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(folder, paste0(sample_id, ".", ext))
  writeBin(as.raw(1:10), path)
  path
}

test_that("find_raw_files finds files in the dashboard download layout", {
  raw_dir <- withr::local_tempdir()
  a <- write_raw_file(raw_dir, "D20220101T000000_IFCB134")
  b <- write_raw_file(raw_dir, "D20220102T000000_IFCB134")

  result <- find_raw_files(raw_dir, c("D20220102T000000_IFCB134",
                                      "D20220101T000000_IFCB134"))

  expect_equal(unname(result), c(b, a))
  expect_named(result, c("D20220102T000000_IFCB134",
                         "D20220101T000000_IFCB134"))
})

test_that("find_raw_files does not list the folder when every file is found", {
  raw_dir <- withr::local_tempdir()
  write_raw_file(raw_dir, "D20220101T000000_IFCB134")
  mockery::stub(find_raw_files, "list.files",
                function(...) stop("the raw folder was listed"))

  expect_no_error(find_raw_files(raw_dir, "D20220101T000000_IFCB134"))
})

test_that("find_raw_files falls back to a search for other layouts", {
  raw_dir <- withr::local_tempdir()
  nested <- write_raw_file(raw_dir, "D20220101T000000_IFCB134",
                           subdir = file.path("2022", "january"))
  flat <- write_raw_file(raw_dir, "D20220102T000000_IFCB134", subdir = ".")

  result <- find_raw_files(raw_dir, c("D20220101T000000_IFCB134",
                                      "D20220102T000000_IFCB134"))

  expect_equal(normalizePath(unname(result)), normalizePath(c(nested, flat)))
})

test_that("find_raw_files returns NA for samples without a file", {
  raw_dir <- withr::local_tempdir()
  write_raw_file(raw_dir, "D20220101T000000_IFCB134")
  # A longer sample name must not match on its ending
  write_raw_file(raw_dir, "XD20220103T000000_IFCB134", subdir = "other")

  result <- find_raw_files(raw_dir, c("D20220101T000000_IFCB134",
                                      "D20220103T000000_IFCB134"))

  expect_false(is.na(result[[1]]))
  expect_true(is.na(result[[2]]))
  expect_length(find_raw_files(raw_dir, character(0)), 0)
})

test_that("find_raw_files looks for the requested extension", {
  raw_dir <- withr::local_tempdir()
  write_raw_file(raw_dir, "D20220101T000000_IFCB134", ext = "roi")
  hdr <- write_raw_file(raw_dir, "D20220101T000000_IFCB134", ext = "hdr")

  expect_equal(unname(find_raw_files(raw_dir, "D20220101T000000_IFCB134",
                                     "hdr")), hdr)
  expect_true(is.na(find_raw_files(raw_dir, "D20220101T000000_IFCB134",
                                   "adc")))
})

test_that("find_roi_file returns a single unnamed path", {
  raw_dir <- withr::local_tempdir()
  roi <- write_raw_file(raw_dir, "D20220101T000000_IFCB134")

  expect_equal(find_roi_file(raw_dir, "D20220101T000000_IFCB134"), roi)
  expect_true(is.na(find_roi_file(raw_dir, "D20220102T000000_IFCB134")))
})

test_that("build_sample_table reports .roi file sizes", {
  raw_dir <- withr::local_tempdir()
  write_raw_file(raw_dir, "D20220101T000000_IFCB134")
  metadata <- data.frame(
    pid = c("D20220101T000000_IFCB134", "D20220102T000000_IFCB134"),
    STATION_NAME = "ANHOLT E", STATION_NAME_SHORT = "AnE", COAST = "WEST",
    sample_time = as.POSIXct(c("2022-01-01", "2022-01-02"), tz = "UTC"),
    stringsAsFactors = FALSE
  )

  tbl <- build_sample_table(metadata, character(0), raw_dir)

  expect_equal(tbl$ROI_MB[1], 10 / 1024^2)
  expect_true(is.na(tbl$ROI_MB[2]))
})
