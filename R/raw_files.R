#' Locate downloaded raw IFCB files
#'
#' \code{iRfcb::ifcb_download_dashboard_data()} stores raw files as
#' \code{<raw_dir>/DYYYYMMDD/<sample>.<ext>}, so the path of a sample's file
#' can be built directly. The gallery, the mosaics and the samples table used
#' to list the whole raw folder recursively for every sample they needed --
#' once per sample on a gallery page, once per taxon and sample for the
#' mosaics -- which grows with every cruise kept in local storage and is slow
#' on network drives. The recursive listing is kept as a fallback for files
#' stored in another layout, and then runs once for all samples.
#'
#' @param raw_dir Raw data directory.
#' @param sample_ids Character vector of sample IDs.
#' @param ext File extension without the dot (\code{"roi"}, \code{"adc"} or
#'   \code{"hdr"}).
#' @return Character vector of file paths, one per sample ID and named by it;
#'   \code{NA} where no file was found.
#' @keywords internal
find_raw_files <- function(raw_dir, sample_ids, ext = "roi") {
  sample_ids <- as.character(sample_ids)
  file_names <- paste0(sample_ids, ".", ext)
  paths <- file.path(raw_dir, substr(sample_ids, 1, 9), file_names)
  found <- file.exists(paths)

  if (!all(found)) {
    listed <- list.files(raw_dir, pattern = paste0("\\.", ext, "$"),
                         recursive = TRUE, full.names = TRUE)
    paths[!found] <- listed[match(file_names[!found], basename(listed))]
  }
  stats::setNames(paths, sample_ids)
}

#' Locate the .roi file of one sample
#'
#' @param raw_dir Raw data directory.
#' @param sample_id Sample ID.
#' @return File path, or \code{NA} when the sample has no .roi file.
#' @keywords internal
find_roi_file <- function(raw_dir, sample_id) {
  unname(find_raw_files(raw_dir, sample_id, "roi"))
}
