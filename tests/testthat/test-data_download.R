test_that("filter_metadata by cruise", {
  metadata <- data.frame(
    pid = c("s1", "s2", "s3"),
    cruise = c("C001", "C001", "C002"),
    sample_time = as.POSIXct(c("2022-01-01", "2022-01-02", "2022-01-03")),
    stringsAsFactors = FALSE
  )

  result <- filter_metadata(metadata, cruise = "C001")
  expect_equal(nrow(result), 2)
  expect_true(all(result$cruise == "C001"))
})

test_that("filter_metadata by date range", {
  metadata <- data.frame(
    pid = c("s1", "s2", "s3"),
    sample_time = as.POSIXct(c("2022-01-01", "2022-01-15", "2022-02-01")),
    stringsAsFactors = FALSE
  )

  result <- filter_metadata(metadata, date_from = "2022-01-10",
                             date_to = "2022-01-20")
  expect_equal(nrow(result), 1)
  expect_equal(result$pid, "s2")
})

test_that("filter_metadata returns all when no filters", {
  metadata <- data.frame(
    pid = c("s1", "s2"),
    sample_time = as.POSIXct(c("2022-01-01", "2022-01-02")),
    stringsAsFactors = FALSE
  )

  result <- filter_metadata(metadata)
  expect_equal(nrow(result), 2)
})

test_that("filter_metadata handles empty cruise string", {
  metadata <- data.frame(
    pid = c("s1", "s2"),
    cruise = c("C001", "C002"),
    sample_time = as.POSIXct(c("2022-01-01", "2022-01-02")),
    stringsAsFactors = FALSE
  )

  result <- filter_metadata(metadata, cruise = "")
  expect_equal(nrow(result), 2)
})

test_that("read_h5_classifications returns empty df for empty dir", {
  tmp_dir <- file.path(tempdir(), paste0("h5_empty_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- read_h5_classifications(tmp_dir)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0)
  expect_equal(names(result), c("sample_name", "roi_number", "class_name",
                                "class_auto", "score"))
})

test_that("download_raw_data creates dest_dir", {
  tmp_dir <- file.path(tempdir(), paste0("raw_test_", Sys.getpid()))
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  mockery::stub(download_raw_data, "iRfcb::ifcb_download_dashboard_data", NULL)

  download_raw_data("https://example.com",
                    c("D20220101T000000_IFCB134"), tmp_dir)
  expect_true(dir.exists(tmp_dir))
})

test_that("download_raw_data skips existing files", {
  tmp_dir <- file.path(tempdir(), paste0("raw_skip_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Create a complete existing file set (.roi/.adc/.hdr)
  for (ext in c("roi", "adc", "hdr")) {
    writeLines("", file.path(tmp_dir,
                             paste0("D20220101T000000_IFCB134.", ext)))
  }

  callback_called <- FALSE
  callback <- function(current, total, msg) {
    callback_called <<- TRUE
  }

  download_raw_data("https://example.com",
                    c("D20220101T000000_IFCB134"), tmp_dir,
                    progress_callback = callback)
  expect_true(callback_called)
})

test_that("download_raw_data rejects invalid sample IDs", {
  tmp_dir <- file.path(tempdir(), paste0("raw_invalid_", Sys.getpid()))
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  expect_error(
    download_raw_data("https://example.com", c("../evil"), tmp_dir),
    "Invalid IFCB sample IDs"
  )
})

test_that("download_features skips existing files", {
  tmp_dir <- file.path(tempdir(), paste0("feat_skip_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  writeLines("", file.path(tmp_dir, "D20220101T000000_IFCB134.csv"))

  callback_msgs <- character(0)
  callback <- function(current, total, msg) {
    callback_msgs <<- c(callback_msgs, msg)
  }

  download_features("https://example.com",
                    c("D20220101T000000_IFCB134"), tmp_dir,
                    progress_callback = callback)
  expect_true(any(grepl("already downloaded", callback_msgs)))
})

test_that("copy_classification_files skips existing files", {
  tmp_src <- file.path(tempdir(), paste0("class_src_", Sys.getpid()))
  tmp_dest <- file.path(tempdir(), paste0("class_dest_", Sys.getpid()))
  dir.create(tmp_dest, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(c(tmp_src, tmp_dest), recursive = TRUE), add = TRUE)

  writeLines("", file.path(tmp_dest, "D20220101T000000_IFCB134_class.h5"))

  callback_msgs <- character(0)
  callback <- function(current, total, msg) {
    callback_msgs <<- c(callback_msgs, msg)
  }

  copy_classification_files(
    tmp_src,
    c("D20220101T000000_IFCB134"),
    tmp_dest,
    progress_callback = callback
  )
  expect_true(any(grepl("already copied", callback_msgs)))
})

test_that("validate_sample_ids accepts valid IDs", {
  expect_invisible(algaware:::validate_sample_ids(
    c("D20220101T000000_IFCB134", "D20231215T123456_IFCB123")
  ))
})

test_that("validate_sample_ids rejects invalid IDs", {
  expect_error(
    algaware:::validate_sample_ids(c("bad_id")),
    "Invalid IFCB sample IDs"
  )
})

test_that("validate_sample_ids accepts empty input", {
  expect_invisible(algaware:::validate_sample_ids(character(0)))
})

test_that("read_classifier_name returns NULL for empty dir", {
  tmp_dir <- file.path(tempdir(), paste0("h5_class_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- read_classifier_name(tmp_dir)
  expect_null(result)
})

test_that("download_features creates dest_dir", {
  tmp_dir <- file.path(tempdir(), paste0("feat_test_", Sys.getpid()))
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  mockery::stub(download_features, "iRfcb::ifcb_download_dashboard_data", NULL)

  download_features("https://example.com",
                     c("D20220101T000000_IFCB134"), tmp_dir)
  expect_true(dir.exists(tmp_dir))
})

test_that("download_raw_data calls progress for all-skipped", {
  tmp_dir <- file.path(tempdir(), paste0("raw_allskip_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # A sample only counts as downloaded when .roi, .adc AND .hdr are present
  for (pid in c("D20220101T000000_IFCB134", "D20220101T000001_IFCB134")) {
    for (ext in c("roi", "adc", "hdr")) {
      writeLines("", file.path(tmp_dir, paste0(pid, ".", ext)))
    }
  }

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  download_raw_data("https://example.com",
                    c("D20220101T000000_IFCB134", "D20220101T000001_IFCB134"),
                    tmp_dir, progress_callback = callback)
  expect_true(any(grepl("already downloaded", msgs)))
})

test_that("download_raw_data retries samples with incomplete file sets", {
  tmp_dir <- file.path(tempdir(), paste0("raw_partial_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Regression: .roi present but .hdr/.adc missing (interrupted download)
  # used to be treated as complete, so ml_analyzed stayed unavailable.
  writeLines("", file.path(tmp_dir, "D20220101T000000_IFCB134.roi"))

  requested <- NULL
  mockery::stub(download_raw_data, "iRfcb::ifcb_download_dashboard_data",
                function(dashboard_url, samples, ...) requested <<- samples)

  download_raw_data("https://example.com",
                    c("D20220101T000000_IFCB134"), tmp_dir)
  expect_equal(requested, "D20220101T000000_IFCB134")
})

test_that("download_features recognises suffixed feature files as downloaded", {
  tmp_dir <- file.path(tempdir(), paste0("feat_suffix_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Regression: the "_features"/"_fea_vN" suffix meant the existing-file
  # check never matched the bare sample IDs, re-downloading every reload.
  writeLines("", file.path(tmp_dir, "D20220101T000000_IFCB134_features.csv"))
  writeLines("", file.path(tmp_dir, "D20220101T000001_IFCB134_fea_v2.csv"))

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  download_features("https://example.com",
                    c("D20220101T000000_IFCB134", "D20220101T000001_IFCB134"),
                    tmp_dir, progress_callback = callback)
  expect_true(any(grepl("already downloaded", msgs)))
})

test_that("download_features calls progress for all-skipped", {
  tmp_dir <- file.path(tempdir(), paste0("feat_allskip_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  writeLines("", file.path(tmp_dir, "D20220101T000000_IFCB134.csv"))

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  download_features("https://example.com",
                    c("D20220101T000000_IFCB134"),
                    tmp_dir, progress_callback = callback)
  expect_true(any(grepl("already downloaded", msgs)))
})

test_that("copy_classification_files returns empty for all-skipped", {
  tmp_dir <- file.path(tempdir(), paste0("class_allskip_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  writeLines("", file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  result <- copy_classification_files(
    "/some/src", c("D20220101T000000_IFCB134"), tmp_dir,
    progress_callback = callback
  )
  expect_true(any(grepl("already copied", msgs)))
})

test_that("copy_classification_files handles missing source file", {
  tmp_src <- file.path(tempdir(), paste0("class_missing_", Sys.getpid()))
  tmp_dest <- file.path(tempdir(), paste0("class_dest_m_", Sys.getpid()))
  dir.create(tmp_src, recursive = TRUE, showWarnings = FALSE)
  dir.create(tmp_dest, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(c(tmp_src, tmp_dest), recursive = TRUE), add = TRUE)

  result <- copy_classification_files(
    tmp_src, c("D20220101T000000_IFCB134"), tmp_dest
  )
  # No h5 file found, so nothing copied
  expect_false(file.exists(
    file.path(tmp_dest, "D20220101T000000_IFCB134_class.h5")
  ))
})

test_that("copy_classification_files finds files in yearly subdirs", {
  tmp_src <- file.path(tempdir(), paste0("class_src2_", Sys.getpid()))
  tmp_dest <- file.path(tempdir(), paste0("class_dest2_", Sys.getpid()))
  year_dir <- file.path(tmp_src, "class2022_v3")
  dir.create(year_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(tmp_dest, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(c(tmp_src, tmp_dest), recursive = TRUE), add = TRUE)

  h5_file <- file.path(year_dir, "D20220101T000000_IFCB134_class.h5")
  writeLines("fake h5", h5_file)

  result <- copy_classification_files(
    tmp_src,
    c("D20220101T000000_IFCB134"),
    tmp_dest
  )

  expect_true(file.exists(
    file.path(tmp_dest, "D20220101T000000_IFCB134_class.h5")
  ))
})

test_that("resolve_classification_path returns normalized existing dir", {
  tmp <- tempdir()
  result <- algaware:::resolve_classification_path(tmp)
  expect_true(dir.exists(result))
})

test_that("resolve_classification_path returns input for non-existent path", {
  result <- algaware:::resolve_classification_path("/nonexistent/path/xyz")
  expect_type(result, "character")
  expect_true(nzchar(result))
})

test_that("resolve_classification_path returns empty string for empty input", {
  result <- algaware:::resolve_classification_path("")
  expect_equal(result, "")
})

test_that("resolve_classification_path converts backslashes to forward slashes", {
  tmp <- tempdir()
  # Build a path with backslashes pointing to the same real dir
  backslash_path <- gsub("/", "\\\\", tmp)
  result <- algaware:::resolve_classification_path(backslash_path)
  expect_false(grepl("\\\\", result))
})

test_that("resolve_classification_path strips trailing slash", {
  tmp <- tempdir()
  result <- algaware:::resolve_classification_path(paste0(tmp, "/"))
  expect_false(endsWith(result, "/"))
})

test_that("resolve_classification_path strips leading/trailing whitespace", {
  tmp <- tempdir()
  result <- algaware:::resolve_classification_path(paste0("  ", tmp, "  "))
  expect_true(dir.exists(result))
})

test_that("download_raw_data triggers progress callbacks for new download", {
  tmp_dir <- file.path(tempdir(), paste0("raw_progress_", Sys.getpid()))
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  mockery::stub(download_raw_data, "iRfcb::ifcb_download_dashboard_data", NULL)

  download_raw_data("https://example.com",
                    c("D20220101T000000_IFCB134"), tmp_dir,
                    progress_callback = callback)
  expect_true(any(grepl("Downloading", msgs)))
  expect_true(any(grepl("downloaded", msgs)))
})

test_that("download_features triggers progress callbacks for new download", {
  tmp_dir <- file.path(tempdir(), paste0("feat_progress_", Sys.getpid()))
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  mockery::stub(download_features, "iRfcb::ifcb_download_dashboard_data", NULL)

  download_features("https://example.com",
                    c("D20220101T000000_IFCB134"), tmp_dir,
                    progress_callback = callback)
  expect_true(any(grepl("Downloading", msgs)))
  expect_true(any(grepl("downloaded", msgs)))
})

test_that("copy_classification_files triggers progress callbacks when copying", {
  tmp_src <- file.path(tempdir(), paste0("ccp_src_", Sys.getpid()))
  tmp_dest <- file.path(tempdir(), paste0("ccp_dest_", Sys.getpid()))
  year_dir <- file.path(tmp_src, "class2022_v3")
  dir.create(year_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(tmp_dest, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(c(tmp_src, tmp_dest), recursive = TRUE), add = TRUE)
  writeLines("fake h5", file.path(year_dir, "D20220101T000000_IFCB134_class.h5"))

  msgs <- character(0)
  callback <- function(current, total, msg) msgs <<- c(msgs, msg)

  copy_classification_files(
    tmp_src, c("D20220101T000000_IFCB134"), tmp_dest,
    progress_callback = callback
  )
  expect_true(any(grepl("Copying|ready", msgs)))
})

test_that("read_h5_classifications reads real H5 file correctly", {
  h5_path <- testthat::test_path("test_data",
                                  "D20250714T110535_IFCB134_class.h5")
  skip_if_not(file.exists(h5_path), "Test H5 file not available")
  skip_if_not_installed("hdf5r")

  tmp_dir <- file.path(tempdir(), paste0("h5_real_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  file.copy(h5_path, tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- read_h5_classifications(tmp_dir)
  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) > 0)
  expect_equal(names(result), c("sample_name", "roi_number", "class_name",
                                "class_auto", "score"))
  expect_equal(unique(result$sample_name), "D20250714T110535_IFCB134")
  expect_type(result$roi_number, "integer")
  expect_type(result$score, "double")
})

test_that("read_h5_classifications filters by sample_ids", {
  h5_path <- testthat::test_path("test_data",
                                  "D20250714T110535_IFCB134_class.h5")
  skip_if_not(file.exists(h5_path), "Test H5 file not available")
  skip_if_not_installed("hdf5r")

  tmp_dir <- file.path(tempdir(), paste0("h5_filter_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  file.copy(h5_path, tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result_all <- read_h5_classifications(tmp_dir)
  result_filtered <- read_h5_classifications(tmp_dir,
                                              sample_ids = "D20250714T110535_IFCB134")
  result_none <- read_h5_classifications(tmp_dir,
                                          sample_ids = "D99991231T999999_IFCB999")

  expect_equal(nrow(result_all), nrow(result_filtered))
  expect_equal(nrow(result_none), 0)
})

test_that("read_classifier_name reads classifier name from H5 file", {
  h5_path <- testthat::test_path("test_data",
                                  "D20250714T110535_IFCB134_class.h5")
  skip_if_not(file.exists(h5_path), "Test H5 file not available")
  skip_if_not_installed("hdf5r")

  tmp_dir <- file.path(tempdir(), paste0("h5_clf_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  file.copy(h5_path, tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- read_classifier_name(tmp_dir)
  expect_type(result, "character")
  expect_true(nzchar(result))
  expect_match(result, "ResNet50|SMHI", ignore.case = TRUE)
})

test_that("read_h5_classifications warns and skips invalid h5 files", {
  tmp_dir <- file.path(tempdir(), paste0("h5_bad_", Sys.getpid()))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  # Create a fake .h5 file that is not a valid HDF5 file
  writeLines("not a real h5 file", file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))

  expect_warning(
    result <- read_h5_classifications(tmp_dir),
    "Failed to read H5"
  )
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0)
})

test_that("copy_classification_files works when root is already a year dir", {
  tmp_src <- file.path(tempdir(), paste0("class_src_yearroot_", Sys.getpid()))
  tmp_dest <- file.path(tempdir(), paste0("class_dest_yearroot_", Sys.getpid()))
  dir.create(tmp_src, recursive = TRUE, showWarnings = FALSE)
  dir.create(tmp_dest, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(c(tmp_src, tmp_dest), recursive = TRUE), add = TRUE)

  # Simulate user selecting "class2026_v3" directly in settings.
  year_root <- file.path(tmp_src, "class2026_v3")
  dir.create(year_root, recursive = TRUE, showWarnings = FALSE)
  writeLines("fake h5",
             file.path(year_root, "D20260107T222955_IFCB134_class.h5"))

  copy_classification_files(
    year_root,
    c("D20260107T222955_IFCB134"),
    tmp_dest
  )

  expect_true(file.exists(
    file.path(tmp_dest, "D20260107T222955_IFCB134_class.h5")
  ))
})

test_that("filter_metadata errors when cruise column is missing", {
  # Regression: a requested cruise against metadata without a cruise column
  # silently returned the entire unfiltered dataset.
  metadata <- data.frame(pid = c("a", "b"), stringsAsFactors = FALSE)
  expect_error(filter_metadata(metadata, cruise = "C001"), "no cruise column")
})

test_that("filter_metadata drops NA cruise and NA date rows", {
  metadata <- data.frame(
    pid = c("a", "b", "c"),
    cruise = c("C001", NA, "C002"),
    sample_time = as.POSIXct(c("2022-01-05 10:00", NA, "2022-01-20 10:00"),
                             tz = "UTC"),
    stringsAsFactors = FALSE
  )
  by_cruise <- filter_metadata(metadata, cruise = "C001")
  expect_equal(by_cruise$pid, "a")

  by_date <- filter_metadata(metadata, date_from = "2022-01-01",
                             date_to = "2022-01-31")
  expect_equal(by_date$pid, c("a", "c"))
})

# -- download tuning ----------------------------------------------------------

test_that("download_tuning defaults and honours options", {
  withr::with_options(list(algaware.download_parallel = NULL,
                           algaware.download_sleep = NULL), {
    tuning <- algaware:::download_tuning()
    expect_equal(tuning$parallel, 10)
    expect_equal(tuning$sleep, 0.2)
  })
  withr::with_options(list(algaware.download_parallel = 3,
                           algaware.download_sleep = 2), {
    tuning <- algaware:::download_tuning()
    expect_equal(tuning$parallel, 3)
    expect_equal(tuning$sleep, 2)
  })
})

test_that("download functions pass tuning to iRfcb", {
  dir <- withr::local_tempdir()
  seen <- list()
  fake_download <- function(...) {
    seen <<- list(...)
    NULL
  }

  mockery::stub(download_raw_data, "iRfcb::ifcb_download_dashboard_data",
                fake_download)
  download_raw_data("https://ifcb.example.com",
                    "D20250714T110535_IFCB134", dir)
  expect_equal(seen$parallel_downloads, 10)
  expect_equal(seen$sleep_time, 0.2)

  seen <- list()
  mockery::stub(download_features, "iRfcb::ifcb_download_dashboard_data",
                fake_download)
  withr::with_options(list(algaware.download_sleep = 1.5), {
    download_features("https://ifcb.example.com",
                      "D20250714T110535_IFCB134", dir)
  })
  expect_equal(seen$sleep_time, 1.5)
})

# ---- Class thresholds ----

test_that("read_h5_classifications reads class_auto from the H5 file", {
  tmp_dir <- copy_h5_fixture("h5_auto_")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- read_h5_classifications(tmp_dir)
  expect_type(result$class_auto, "character")
  expect_false(anyNA(result$class_auto))
  # class_name is either the auto class or "unclassified"
  expect_true(all(result$class_name == result$class_auto |
                    result$class_name == "unclassified"))
})

test_that("read_h5_classifications derives class_auto from scores if absent", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- file.path(tempdir(), paste0("h5_noauto_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"),
                class_name_auto = NULL)

  result <- read_h5_classifications(tmp_dir)
  expect_equal(result$class_auto, c("A", "B", "A"))
})

test_that("read_h5_classifications sets class_auto to NA without labels", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- file.path(tempdir(), paste0("h5_nolabels_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"),
                class_labels = NULL, thresholds = NULL,
                class_name_auto = NULL)

  result <- read_h5_classifications(tmp_dir)
  expect_equal(nrow(result), 3)
  expect_true(all(is.na(result$class_auto)))
})

test_that("read_thresholds returns a named vector of trained thresholds", {
  tmp_dir <- copy_h5_fixture("h5_thr_")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  result <- read_thresholds(tmp_dir)
  expect_type(result, "double")
  expect_true(length(result) > 0)
  expect_false(is.null(names(result)))
  expect_true(all(result >= 0 & result <= 1))
})

test_that("trained thresholds reproduce the stored class labels", {
  # The core guarantee of the threshold feature: recomputing every class
  # from class_auto + score at its trained threshold changes nothing.
  tmp_dir <- copy_h5_fixture("h5_thr_repro_")
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  cls <- read_h5_classifications(tmp_dir)
  trained <- read_thresholds(tmp_dir)
  recomputed <- apply_thresholds(cls, trained)
  expect_equal(recomputed$class_name, cls$class_name)
})

test_that("read_thresholds returns NULL when a file lacks thresholds", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- file.path(tempdir(), paste0("h5_nothr_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  write_test_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"),
                thresholds = NULL)

  expect_null(read_thresholds(tmp_dir))
})

test_that("read_thresholds returns NULL with a warning when files disagree", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- file.path(tempdir(), paste0("h5_thrdiff_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  write_test_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"),
                thresholds = c(0.5, 0.7))

  expect_warning(result <- read_thresholds(tmp_dir), "differ between")
  expect_null(result)
})

test_that("read_thresholds only reads the requested samples", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- file.path(tempdir(), paste0("h5_thrsel_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  write_test_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"),
                thresholds = c(0.5, 0.7))

  result <- read_thresholds(tmp_dir, sample_ids = "D20220101T000000_IFCB134")
  expect_equal(result, c(A = 0.5, B = 0.5))
})

test_that("read_thresholds returns NULL for an empty directory", {
  tmp_dir <- file.path(tempdir(), paste0("h5_thrempty_", Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  expect_null(read_thresholds(tmp_dir))
})

test_that("read_h5_classifications skips empty H5 files without warning", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  write_empty_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"))

  expect_no_warning(result <- read_h5_classifications(tmp_dir))
  expect_equal(unique(result$sample_name), "D20220101T000000_IFCB134")
  expect_equal(nrow(result), 3)
})

test_that("read_h5_classifications reads files with a single ROI", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  write_single_roi_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))

  expect_no_warning(result <- read_h5_classifications(tmp_dir))
  expect_equal(result$roi_number, 7L)
  expect_equal(result$class_name, "B")
  expect_equal(result$class_auto, "B")
  expect_equal(result$score, 0.7)
})

test_that("read_auto_classes handles a single ROI without class_name_auto", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  path <- file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5")
  write_single_roi_h5(path)
  h5 <- hdf5r::H5File$new(path, "r+")
  h5$link_delete("class_name_auto")
  h5$close_all()

  result <- read_h5_classifications(tmp_dir)
  expect_equal(result$class_auto, "B")
})

test_that("read_thresholds ignores empty H5 files", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  write_empty_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"))

  expect_equal(read_thresholds(tmp_dir), c(A = 0.5, B = 0.5))
})

test_that("read_thresholds returns NULL when only empty files exist", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  write_empty_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))

  expect_null(read_thresholds(tmp_dir))
})

test_that("read_classifier_name skips files without a classifier name", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  write_empty_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  path <- write_test_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"))
  h5 <- hdf5r::H5File$new(path, "r+")
  h5[["classifier_name"]] <- "Model-V7"
  h5$close_all()

  expect_equal(read_classifier_name(tmp_dir), "Model-V7")
})

test_that("read_classifier_name only reads the requested samples", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  for (spec in list(c("D20220101T000000_IFCB134", "Model-V6"),
                    c("D20220102T000000_IFCB134", "Model-V7"))) {
    path <- write_test_h5(file.path(tmp_dir, paste0(spec[1], "_class.h5")))
    h5 <- hdf5r::H5File$new(path, "r+")
    h5[["classifier_name"]] <- spec[2]
    h5$close_all()
  }

  expect_equal(read_classifier_name(tmp_dir, "D20220102T000000_IFCB134"),
               "Model-V7")
})

test_that("classification_cache_dir keeps the legacy folder without a source", {
  expect_equal(classification_cache_dir("store", ""),
               file.path("store", "classified"))
})

test_that("classification_cache_dir separates different source folders", {
  v6 <- classification_cache_dir("store", "Z:/ifcb/V6")
  v7 <- classification_cache_dir("store", "Z:/ifcb/V7")
  expect_false(identical(v6, v7))
  expect_equal(dirname(v7), file.path("store", "classified_sources"))
  expect_match(basename(v7), "^[A-Za-z0-9._-]+$")
  expect_match(basename(v7), "V7$")
})

test_that("classification_cache_dir ignores slash style and trailing slash", {
  expect_equal(classification_cache_dir("store", "Z:\\ifcb\\V7\\"),
               classification_cache_dir("store", "Z:/ifcb/V7"))
})

test_that("source folders are not read when no classification path is set", {
  # H5 files are listed recursively, so per-source copies must not live
  # inside the folder used without a configured source
  skip_if_not_installed("hdf5r")
  storage <- withr::local_tempdir()
  sample_id <- "D20220101T000000_IFCB134"
  for (src in c("Z:/ifcb/V6", "Z:/ifcb/V7")) {
    dir <- classification_cache_dir(storage, src)
    dir.create(dir, recursive = TRUE)
    write_test_h5(file.path(dir, paste0(sample_id, "_class.h5")))
  }
  local_dir <- classification_cache_dir(storage, "")
  dir.create(local_dir)

  expect_equal(nrow(read_h5_classifications(local_dir, sample_id)), 0)
})

# ---- Image counts from fetched metadata ----

image_count_metadata <- function() {
  data.frame(
    pid = paste0("D2022010", 1:5, "T000000_IFCB134"),
    sample_time = as.POSIXct(paste0("2022-01-0", 1:5, " 12:00:00"),
                             tz = "UTC"),
    latitude = c(56, 57, NA, 0, 58), longitude = c(12, 11, 12, 0, 11),
    n_images = c(100L, 200L, 300L, 400L, 500L),
    ml_analyzed = c(5, 4.5, 5, 5, 4),
    cruise = "C1", stringsAsFactors = FALSE
  )
}

test_that("image_counts_from_metadata keeps the period and valid positions", {
  result <- image_counts_from_metadata(image_count_metadata(),
                                       "2022-01-01", "2022-01-04")

  expect_named(result, c("pid", "sample_time", "latitude", "longitude",
                         "n_images", "ml_analyzed"))
  # Day 5 is outside the period; days 3 and 4 lack a valid position
  expect_equal(result$pid, paste0("D2022010", 1:2, "T000000_IFCB134"))
  expect_equal(result$n_images, c(100L, 200L))
})

test_that("image_counts_from_metadata includes the whole last day", {
  metadata <- image_count_metadata()
  metadata$sample_time[2] <- as.POSIXct("2022-01-02 23:59:00", tz = "UTC")

  result <- image_counts_from_metadata(metadata, "2022-01-02", "2022-01-02")

  expect_equal(result$n_images, 200L)
})

test_that("image_counts_from_metadata returns NULL when columns are missing", {
  metadata <- image_count_metadata()

  expect_null(image_counts_from_metadata(NULL, "2022-01-01", "2022-01-02"))
  expect_null(image_counts_from_metadata(
    metadata[, setdiff(names(metadata), "n_images")],
    "2022-01-01", "2022-01-02"
  ))
  expect_null(image_counts_from_metadata(
    metadata[, setdiff(names(metadata), "sample_time")],
    "2022-01-01", "2022-01-02"
  ))
})

test_that("cruise_image_counts does not ask the dashboard again", {
  local_mocked_bindings(
    fetch_image_counts = function(...) stop("the dashboard was requested")
  )
  times <- as.POSIXct(c("2022-01-02 08:00", "2022-01-01 09:00"), tz = "UTC")

  result <- cruise_image_counts(image_count_metadata(), "https://x.se",
                                "ds", times)

  expect_equal(result$n_images, c(100L, 200L))
})

test_that("cruise_image_counts falls back to the dashboard", {
  requested <- NULL
  local_mocked_bindings(
    fetch_image_counts = function(dashboard_url, dataset_name, start_date,
                                  end_date) {
      requested <<- c(as.character(start_date), as.character(end_date))
      data.frame(pid = "x")
    }
  )
  times <- as.POSIXct(c("2022-01-02 08:00", "2022-01-01 09:00"), tz = "UTC")
  metadata <- image_count_metadata()
  metadata$ml_analyzed <- NULL

  result <- cruise_image_counts(metadata, "https://x.se", "ds", times)

  expect_equal(result$pid, "x")
  expect_equal(requested, c("2022-01-01", "2022-01-02"))
})

test_that("copy_classification_files looks up the year folders once per year", {
  src <- withr::local_tempdir()
  dest <- withr::local_tempdir()
  samples <- c(paste0("D2022010", 1:4, "T000000_IFCB134"),
               "D20230101T000000_IFCB134")
  for (year in c("2022", "2023")) {
    dir.create(file.path(src, paste0("class", year, "_v3")))
  }
  for (samp in samples) {
    writeBin(raw(1), file.path(src, paste0("class", substr(samp, 2, 5), "_v3"),
                               paste0(samp, "_class.h5")))
  }
  globs <- 0L
  mockery::stub(copy_classification_files, "Sys.glob", function(...) {
    globs <<- globs + 1L
    base::Sys.glob(...)
  })

  copied <- copy_classification_files(src, samples, dest)

  expect_equal(globs, 2L)
  expect_setequal(basename(copied), paste0(samples, "_class.h5"))
  expect_true(all(file.exists(file.path(dest, paste0(samples, "_class.h5")))))
})
