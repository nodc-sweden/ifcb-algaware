test_that("read_h5_bundle matches the separate readers", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  path <- write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  h5 <- hdf5r::H5File$new(path, "r+")
  h5[["classifier_name"]] <- "Model-V7"
  h5$close_all()
  write_single_roi_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"))
  write_empty_h5(file.path(tmp_dir, "D20220103T000000_IFCB134_class.h5"))

  bundle <- read_h5_bundle(tmp_dir)

  expect_equal(bundle$classifications, read_h5_classifications(tmp_dir))
  expect_equal(bundle$thresholds, read_thresholds(tmp_dir))
  expect_equal(bundle$classifier_name, read_classifier_name(tmp_dir))
  expect_equal(nrow(bundle$classifications), 4)
  expect_equal(bundle$thresholds, c(A = 0.5, B = 0.5))
  expect_equal(bundle$classifier_name, "Model-V7")
})

test_that("read_h5_bundle restricts all parts to the requested samples", {
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  write_test_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"),
                thresholds = c(0.5, 0.7))

  bundle <- read_h5_bundle(tmp_dir, "D20220102T000000_IFCB134")

  expect_equal(unique(bundle$classifications$sample_name),
               "D20220102T000000_IFCB134")
  expect_equal(bundle$thresholds, c(A = 0.5, B = 0.7))
  expect_null(bundle$classifier_name)
})

test_that("read_h5_bundle returns empty results for a folder without files", {
  bundle <- read_h5_bundle(withr::local_tempdir())

  expect_equal(nrow(bundle$classifications), 0)
  expect_named(bundle$classifications, names(empty_classifications()))
  expect_null(bundle$thresholds)
  expect_null(bundle$classifier_name)
})

test_that("read_h5_file reads only the requested parts", {
  skip_if_not_installed("hdf5r")
  path <- write_test_h5(file.path(withr::local_tempdir(),
                                  "D20220101T000000_IFCB134_class.h5"))

  only_thresholds <- read_h5_file(path, parts = "thresholds")

  expect_null(only_thresholds$classifications)
  expect_equal(only_thresholds$thresholds, c(A = 0.5, B = 0.5))
  expect_null(only_thresholds$error)
  expect_false(only_thresholds$empty)
})

test_that("read_h5_file reports an unreadable file instead of failing", {
  skip_if_not_installed("hdf5r")
  path <- file.path(withr::local_tempdir(), "D20220101T000000_IFCB134_class.h5")
  writeLines("not an HDF5 file", path)

  result <- read_h5_file(path)

  expect_type(result$error, "character")
  expect_null(result$classifications)
  expect_null(result$thresholds)
})

test_that("read_h5_file reports a file without classification datasets", {
  skip_if_not_installed("hdf5r")
  path <- file.path(withr::local_tempdir(), "D20220101T000000_IFCB134_class.h5")
  h5 <- hdf5r::H5File$new(path, "w")
  h5[["class_labels"]] <- c("A", "B")
  h5[["thresholds"]] <- c(0.5, 0.5)
  h5$close_all()

  result <- read_h5_file(path)

  expect_type(result$error, "character")
  expect_null(result$classifications)
  # The parts that are present are still returned
  expect_equal(result$thresholds, c(A = 0.5, B = 0.5))
})

test_that("H5 files are read without a garbage collection per file", {
  # hdf5r's close_all() starts with a full gc(), which dominated the time of
  # loading a cruise. A dataset left open would bring it back.
  skip_if_not_installed("hdf5r")
  tmp_dir <- withr::local_tempdir()
  path <- write_test_h5(file.path(tmp_dir, "D20220101T000000_IFCB134_class.h5"))
  h5 <- hdf5r::H5File$new(path, "r+")
  h5[["classifier_name"]] <- "Model-V7"
  h5$close_all()
  write_single_roi_h5(file.path(tmp_dir, "D20220102T000000_IFCB134_class.h5"))
  write_empty_h5(file.path(tmp_dir, "D20220103T000000_IFCB134_class.h5"))

  open_at_close <- integer(0)
  local_mocked_bindings(close_h5_file = function(h5) {
    open_at_close <<- c(open_at_close, length(h5$get_obj_ids()))
    h5$close_all()
  })
  read_h5_bundle(tmp_dir)

  # Only the file itself is still open when each file is closed
  expect_equal(open_at_close, c(1L, 1L, 1L))
})

test_that("close_h5_file releases the file", {
  skip_if_not_installed("hdf5r")
  path <- write_test_h5(file.path(withr::local_tempdir(),
                                  "D20220101T000000_IFCB134_class.h5"))
  h5 <- hdf5r::H5File$new(path, "r")
  dataset <- h5[["roi_numbers"]]

  # A dataset left open falls back to close_all()
  close_h5_file(h5)
  expect_false(h5$is_valid)
  expect_false(dataset$is_valid)

  h5 <- hdf5r::H5File$new(path, "r")
  close_h5_file(h5)
  expect_false(h5$is_valid)
})

test_that("top_class_index matches which.max per column", {
  set.seed(1)
  scores <- matrix(runif(60), nrow = 6)
  scores[2, 3] <- scores[5, 3] <- 2   # tie: the first class wins
  expect_equal(top_class_index(scores), apply(scores, 2, which.max))
  expect_equal(scores[cbind(top_class_index(scores), seq_len(ncol(scores)))],
               apply(scores, 2, max))

  single <- matrix(c(0.3, 0.7), nrow = 2)
  expect_equal(top_class_index(single), 2L)

  with_na <- scores
  with_na[1, 1] <- NA
  expect_equal(top_class_index(with_na), apply(with_na, 2, which.max))
  all_na <- matrix(NA_real_, nrow = 2, ncol = 2)
  expect_equal(top_class_index(all_na), c(NA_integer_, NA_integer_))
})
