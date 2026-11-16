# Fixtures for H5 classification files, shared by the H5 reader tests.

# Copy the real H5 fixture into a fresh temp dir; skips when unavailable.
copy_h5_fixture <- function(prefix) {
  h5_path <- testthat::test_path("test_data",
                                  "D20250714T110535_IFCB134_class.h5")
  skip_if_not(file.exists(h5_path), "Test H5 file not available")
  skip_if_not_installed("hdf5r")
  tmp_dir <- file.path(tempdir(), paste0(prefix, Sys.getpid()))
  dir.create(tmp_dir, showWarnings = FALSE)
  file.copy(h5_path, tmp_dir)
  tmp_dir
}

# Write a minimal synthetic H5 classification file. Datasets set to NULL
# are left out.
write_test_h5 <- function(path, class_labels = c("A", "B"),
                          thresholds = c(0.5, 0.5),
                          class_name_auto = c("A", "B", "A")) {
  scores <- matrix(c(0.9, 0.1, 0.2, 0.8, 0.6, 0.4), nrow = 2)
  h5 <- hdf5r::H5File$new(path, "w")
  on.exit(h5$close_all(), add = TRUE)
  h5[["roi_numbers"]] <- 1:3
  h5[["class_name"]] <- c("A", "B", "A")
  h5[["output_scores"]] <- scores
  if (!is.null(class_labels)) h5[["class_labels"]] <- class_labels
  if (!is.null(thresholds)) h5[["thresholds"]] <- thresholds
  if (!is.null(class_name_auto)) h5[["class_name_auto"]] <- class_name_auto
  invisible(path)
}

# ifcb-classify writes an H5 file without any datasets for a bin with no
# images, and a 1 x n_classes score matrix for a bin with a single image.
write_empty_h5 <- function(path) {
  h5 <- hdf5r::H5File$new(path, "w")
  h5$close_all()
  invisible(path)
}

write_single_roi_h5 <- function(path) {
  h5 <- hdf5r::H5File$new(path, "w")
  on.exit(h5$close_all(), add = TRUE)
  h5[["roi_numbers"]] <- 7L
  h5[["class_name"]] <- "B"
  h5[["class_name_auto"]] <- "B"
  h5[["class_labels"]] <- c("A", "B")
  h5[["thresholds"]] <- c(0.5, 0.5)
  h5[["output_scores"]] <- matrix(c(0.3, 0.7), nrow = 2)
  invisible(path)
}
