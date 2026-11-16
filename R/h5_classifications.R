#' Reading H5 classification files
#'
#' Every reader in this file goes through \code{read_h5_file()}, which opens a
#' file once, closes each dataset as soon as it has been read and then closes
#' the file with \code{close()}. \code{hdf5r}'s \code{close_all()} starts with
#' a full garbage collection, which costs a noticeable fraction of a second
#' per file in a session holding a cruise worth of data; with one
#' \code{close_all()} per file and two passes over the files (classifications,
#' then thresholds) that made up most of the time of loading a cruise.
#'
#' @name h5-classifications
#' @keywords internal
NULL

#' List H5 classification files, optionally restricted to given samples
#'
#' @param h5_dir Directory containing .h5 files (searched recursively).
#' @param sample_ids Optional character vector of sample PIDs to keep.
#' @return Character vector of full file paths.
#' @keywords internal
list_h5_files <- function(h5_dir, sample_ids = NULL) {
  h5_files <- list.files(h5_dir, pattern = "_class.*\\.h5$",
                         full.names = TRUE, recursive = TRUE)
  if (!is.null(sample_ids)) {
    h5_files <- h5_files[h5_sample_name(h5_files) %in% sample_ids]
  }
  h5_files
}

#' Sample ID of an H5 classification file
#'
#' @param h5_files Character vector of file paths or names.
#' @return Character vector of sample IDs.
#' @keywords internal
h5_sample_name <- function(h5_files) {
  sub("_class.*\\.h5$", "", basename(h5_files))
}

#' Empty classification data.frame with the standard columns
#'
#' @return A zero-row data.frame as returned by
#'   \code{read_h5_classifications()}.
#' @keywords internal
empty_classifications <- function() {
  data.frame(
    sample_name = character(0),
    roi_number = integer(0),
    class_name = character(0),
    class_auto = character(0),
    score = numeric(0),
    stringsAsFactors = FALSE
  )
}

#' Close an H5 file without forcing a garbage collection
#'
#' \code{close()} is enough when every dataset has already been closed.
#' \code{close_all()} is kept as the fallback for anything still open (e.g.
#' after an error halfway through a read).
#'
#' @param h5 An open \code{hdf5r::H5File}.
#' @return Invisible NULL.
#' @keywords internal
close_h5_file <- function(h5) {
  if (length(h5$get_obj_ids()) > 1) h5$close_all() else h5$close()
  invisible(NULL)
}

#' Read one dataset from an open H5 file and close it again
#'
#' @param h5 An open \code{hdf5r::H5File}.
#' @param name Name of the dataset.
#' @param ... Passed to the dataset's \code{read()} method.
#' @return The contents of the dataset.
#' @keywords internal
read_h5_dataset <- function(h5, name, ...) {
  dataset <- h5[[name]]
  on.exit(dataset$close(), add = TRUE)
  dataset$read(...)
}

#' Check whether an H5 classification file holds no datasets
#'
#' ifcb-classify writes such a file for a bin without any images.
#'
#' @param h5 An open \code{hdf5r::H5File}.
#' @return Logical scalar.
#' @keywords internal
h5_is_empty <- function(h5) {
  nrow(h5$ls()) == 0
}

#' Read the top-scoring class per ROI, before thresholding, from an H5 file
#'
#' Uses \code{class_name_auto} when present. Older files without it fall back
#' to the highest-scoring entry of \code{class_labels}; files without either
#' give \code{NA}.
#'
#' @param h5 An open \code{hdf5r::H5File}.
#' @param output_scores Score matrix (classes x ROIs) already read from
#'   \code{h5}.
#' @return Character vector with one class per ROI.
#' @keywords internal
read_auto_classes <- function(h5, output_scores) {
  if (h5$exists("class_name_auto")) {
    return(as.character(read_h5_dataset(h5, "class_name_auto")))
  }
  if (h5$exists("class_labels")) {
    class_labels <- read_h5_dataset(h5, "class_labels")
    return(class_labels[top_class_index(output_scores)])
  }
  rep(NA_character_, ncol(output_scores))
}

#' Row of the highest score in each column of a score matrix
#'
#' Vectorised replacement for \code{apply(scores, 2, which.max)}, which
#' calls an R function per ROI. Ties go to the first class, like
#' \code{which.max()}. Matrices with missing scores take the slow path so
#' the result stays the same.
#'
#' @param scores Numeric matrix (classes x ROIs).
#' @return Integer vector with one row index per column.
#' @keywords internal
top_class_index <- function(scores) {
  if (anyNA(scores)) {
    return(vapply(seq_len(ncol(scores)), function(j) {
      top <- which.max(scores[, j])
      if (length(top) == 0) NA_integer_ else top
    }, integer(1)))
  }
  max.col(t(scores), ties.method = "first")
}

#' Read the per-ROI classifications of an open H5 file
#'
#' @param h5 An open, non-empty \code{hdf5r::H5File}.
#' @param sample_name Sample ID to store in the result.
#' @return A data.frame with the columns of \code{empty_classifications()}.
#' @keywords internal
read_h5_rois <- function(h5, sample_name) {
  roi_numbers <- read_h5_dataset(h5, "roi_numbers")
  class_names <- read_h5_dataset(h5, "class_name")
  # drop = FALSE keeps the classes x ROIs shape for single-ROI files
  output_scores <- read_h5_dataset(h5, "output_scores", drop = FALSE)

  top <- top_class_index(output_scores)

  data.frame(
    sample_name = sample_name,
    roi_number = as.integer(roi_numbers),
    class_name = class_names,
    class_auto = read_auto_classes(h5, output_scores),
    # The confidence of an ROI is its highest class score
    score = output_scores[cbind(top, seq_along(top))],
    stringsAsFactors = FALSE
  )
}

#' Read the trained thresholds of an open H5 file
#'
#' @param h5 An open, non-empty \code{hdf5r::H5File}.
#' @return A named numeric vector, or \code{NULL} if the file lacks
#'   \code{class_labels}/\code{thresholds} or they do not line up.
#' @keywords internal
read_h5_thresholds <- function(h5) {
  if (!h5$exists("class_labels") || !h5$exists("thresholds")) return(NULL)
  class_labels <- read_h5_dataset(h5, "class_labels")
  thresholds <- as.numeric(read_h5_dataset(h5, "thresholds"))
  if (length(class_labels) != length(thresholds)) return(NULL)
  stats::setNames(thresholds, class_labels)
}

#' Read the classifier name of an open H5 file
#'
#' @param h5 An open \code{hdf5r::H5File}.
#' @return Character string, or \code{NULL} without a \code{classifier_name}
#'   dataset.
#' @keywords internal
read_h5_classifier_name <- function(h5) {
  if (!h5$exists("classifier_name")) return(NULL)
  read_h5_dataset(h5, "classifier_name")
}

#' Read one H5 classification file in a single pass
#'
#' @param h5_path Path to an H5 classification file.
#' @param parts Which parts to read: any of \code{"classifications"},
#'   \code{"thresholds"} and \code{"classifier_name"}.
#' @return A list with \code{empty} (the file holds no datasets, as written
#'   for a bin without images), \code{classifications} (data.frame or
#'   \code{NULL}), \code{thresholds} (named numeric vector, zero-length for an
#'   empty file, \code{NULL} when unavailable), \code{classifier_name}
#'   (string or \code{NULL}) and \code{error} (message when the file or its
#'   classifications could not be read, otherwise \code{NULL}).
#' @keywords internal
read_h5_file <- function(h5_path,
                         parts = c("classifications", "thresholds",
                                   "classifier_name")) {
  failed <- function(message) {
    list(empty = FALSE, classifications = NULL, thresholds = NULL,
         classifier_name = NULL, error = message)
  }

  h5 <- tryCatch(hdf5r::H5File$new(h5_path, "r"), error = function(e) e)
  if (inherits(h5, "error")) return(failed(conditionMessage(h5)))
  on.exit(close_h5_file(h5), add = TRUE)

  empty <- tryCatch(h5_is_empty(h5), error = function(e) e)
  if (inherits(empty, "error")) return(failed(conditionMessage(empty)))
  if (empty) {
    return(list(empty = TRUE, classifications = NULL,
                thresholds = stats::setNames(numeric(0), character(0)),
                classifier_name = NULL, error = NULL))
  }

  rois <- if ("classifications" %in% parts) {
    tryCatch(read_h5_rois(h5, h5_sample_name(h5_path)), error = function(e) e)
  }
  list(
    empty = FALSE,
    classifications = if (inherits(rois, "error")) NULL else rois,
    thresholds = if ("thresholds" %in% parts) {
      tryCatch(read_h5_thresholds(h5), error = function(e) NULL)
    },
    classifier_name = if ("classifier_name" %in% parts) {
      tryCatch(read_h5_classifier_name(h5), error = function(e) NULL)
    },
    error = if (inherits(rois, "error")) conditionMessage(rois)
  )
}

#' Combine the classifications of several H5 files
#'
#' Files that could not be read are reported with a warning and skipped.
#'
#' @param contents List of \code{read_h5_file()} results.
#' @param h5_files The files they were read from.
#' @return A data.frame with the columns of \code{empty_classifications()}.
#' @keywords internal
combine_h5_classifications <- function(contents, h5_files) {
  for (i in seq_along(contents)) {
    if (!is.null(contents[[i]]$error)) {
      warning("Failed to read H5 file: ", basename(h5_files[i]), " - ",
              contents[[i]]$error, call. = FALSE)
    }
  }
  tables <- Filter(Negate(is.null), lapply(contents, `[[`, "classifications"))
  if (length(tables) == 0) return(empty_classifications())
  do.call(rbind, tables)
}

#' Combine the trained thresholds of several H5 files
#'
#' All files must carry identical thresholds (the same classifier), since the
#' threshold adjustment feature works on one threshold per class. Empty files
#' (bins without images) carry no thresholds and are ignored.
#'
#' @param contents List of \code{read_h5_file()} results.
#' @return A named numeric vector, or \code{NULL} when there are no non-empty
#'   files, any of them lacks the thresholds, or they disagree (with a
#'   warning in that last case).
#' @keywords internal
combine_h5_thresholds <- function(contents) {
  if (length(contents) == 0) return(NULL)
  per_file <- lapply(contents, `[[`, "thresholds")
  if (any(vapply(per_file, is.null, logical(1)))) return(NULL)
  per_file <- Filter(length, per_file)
  if (length(per_file) == 0) return(NULL)

  reference <- per_file[[1]]
  same <- vapply(per_file, identical, logical(1), reference)
  if (!all(same)) {
    warning("Class thresholds differ between H5 files (mixed classifiers?); ",
            "threshold adjustment is disabled.", call. = FALSE)
    return(NULL)
  }
  reference
}

#' Read classifications, thresholds and classifier name in one pass
#'
#' Used when loading a cruise: each H5 file is opened once instead of once
#' per piece of information.
#'
#' @param h5_dir Directory containing .h5 files.
#' @param sample_ids Optional character vector of sample PIDs to read.
#' @return A list with \code{classifications} (see
#'   \code{read_h5_classifications()}), \code{thresholds} (see
#'   \code{read_thresholds()}) and \code{classifier_name} (see
#'   \code{read_classifier_name()}).
#' @keywords internal
read_h5_bundle <- function(h5_dir, sample_ids = NULL) {
  h5_files <- list_h5_files(h5_dir, sample_ids)
  contents <- lapply(h5_files, read_h5_file)
  names_found <- Filter(Negate(is.null),
                        lapply(contents, `[[`, "classifier_name"))
  list(
    classifications = combine_h5_classifications(contents, h5_files),
    thresholds = combine_h5_thresholds(contents),
    classifier_name = if (length(names_found) > 0) names_found[[1]]
  )
}

#' Read classifications from H5 files
#'
#' Reads thresholded class assignments from H5 classification files produced
#' by the IFCB neural network classifier. Each H5 file contains:
#' \itemize{
#'   \item \code{roi_numbers}: integer vector of ROI (Region of Interest) IDs
#'   \item \code{class_name}: character vector of predicted class per ROI
#'     after applying the per-class thresholds (\code{"unclassified"} when the
#'     top score is below the threshold of the top class)
#'   \item \code{class_name_auto}: the top-scoring class per ROI, before
#'     thresholding
#'   \item \code{output_scores}: matrix of class probabilities (classes x ROIs);
#'     the maximum score per ROI is used as the confidence value
#' }
#'
#' @param h5_dir Directory containing .h5 files.
#' @param sample_ids Optional character vector of sample PIDs to read.
#'   If NULL, reads all .h5 files in the directory.
#' @return A data.frame with columns: sample_name, roi_number, class_name,
#'   class_auto (top-scoring class before thresholding, \code{NA} when the
#'   file does not provide it), score.
#' @export
read_h5_classifications <- function(h5_dir, sample_ids = NULL) {
  h5_files <- list_h5_files(h5_dir, sample_ids)
  contents <- lapply(h5_files, read_h5_file, parts = "classifications")
  combine_h5_classifications(contents, h5_files)
}

#' Read the trained per-class thresholds from H5 classification files
#'
#' Reads \code{class_labels} and \code{thresholds} from each H5 file. All
#' files must carry identical thresholds (the same classifier), since the
#' threshold adjustment feature works on one threshold per class.
#'
#' Empty files (bins without images) carry no thresholds and are ignored.
#'
#' @param h5_dir Directory containing .h5 files.
#' @param sample_ids Optional character vector of sample PIDs to read.
#'   If NULL, reads all .h5 files in the directory.
#' @return A named numeric vector (class name -> trained threshold), or
#'   \code{NULL} when there are no non-empty files, any of them lacks the
#'   thresholds, or they disagree (with a warning in that last case).
#' @export
read_thresholds <- function(h5_dir, sample_ids = NULL) {
  h5_files <- list_h5_files(h5_dir, sample_ids)
  combine_h5_thresholds(lapply(h5_files, read_h5_file, parts = "thresholds"))
}

#' Read classifier name from an H5 classification file
#'
#' Extracts the \code{classifier_name} dataset from the first H5 file in a
#' directory that has one (empty files from bins without images do not).
#'
#' @param h5_dir Directory containing .h5 files.
#' @param sample_ids Optional character vector of sample PIDs to consider.
#'   If NULL, considers all .h5 files in the directory.
#' @return Character string with the classifier name, or NULL if unavailable.
#' @export
read_classifier_name <- function(h5_dir, sample_ids = NULL) {
  for (h5_path in list_h5_files(h5_dir, sample_ids)) {
    name <- read_h5_file(h5_path, parts = "classifier_name")$classifier_name
    if (!is.null(name)) return(name)
  }
  NULL
}
