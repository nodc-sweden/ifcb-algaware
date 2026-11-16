#' Validate IFCB sample IDs
#'
#' Checks that sample IDs match the expected IFCB format
#' (e.g. \code{D20221023T000155_IFCB134}).
#'
#' @param sample_ids Character vector of sample IDs.
#' @return Invisible TRUE if all valid; stops with an error otherwise.
#' @keywords internal
validate_sample_ids <- function(sample_ids) {
  if (length(sample_ids) == 0) return(invisible(TRUE))
  valid <- grepl("^D\\d{8}T\\d{6}_IFCB\\d+$", sample_ids)
  if (!all(valid)) {
    bad <- sample_ids[!valid]
    stop("Invalid IFCB sample IDs: ",
         paste(utils::head(bad, 5), collapse = ", "),
         if (length(bad) > 5) "...",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Resolve classification source path across OS conventions
#'
#' Converts backslashes to forward slashes and, on non-Windows systems,
#' attempts to map Windows drive-letter paths (e.g. \code{Z:/...}) to
#' \code{/mnt/z/...} when that mount exists.
#'
#' @param path Character path as configured by the user.
#' @return A normalized path candidate.
#' @keywords internal
resolve_classification_path <- function(path) {
  if (!nzchar(path)) return(path)
  p <- trimws(path)
  p <- gsub("\\\\", "/", p)
  p <- sub("/+$", "", p)

  p_norm <- tryCatch(
    normalizePath(p, winslash = "/", mustWork = FALSE),
    error = function(e) p
  )
  p_norm <- gsub("\\\\", "/", p_norm)
  p_norm <- sub("/+$", "", p_norm)

  if (dir.exists(p_norm)) return(p_norm)
  if (dir.exists(p)) return(p)

  # WSL/non-Windows convenience: "Z:/foo" -> "/mnt/z/foo"
  if (.Platform$OS.type != "windows" && grepl("^[A-Za-z]:/", p)) {
    drive <- tolower(substr(p, 1, 1))
    rest <- substr(p, 4, nchar(p))
    mapped <- file.path("/mnt", drive, rest)
    mapped <- gsub("//+", "/", mapped)
    if (dir.exists(mapped)) return(mapped)
  }

  p
}

#' Local folder for H5 files copied from a classification source
#'
#' Each classification source (e.g. one folder per classifier version) gets
#' its own subfolder of \code{<storage>/classified_sources}, named after the
#' resolved source path. Copied files are never overwritten, so a shared
#' folder would keep serving results from a previously configured source
#' after the classification path is switched to another classifier. Without
#' a configured source, files are read from \code{<storage>/classified}; the
#' per-source folders live outside it because H5 files are searched
#' recursively.
#'
#' @param storage Local storage directory.
#' @param classification_path Classification source path as configured.
#' @return Path to the local folder.
#' @keywords internal
classification_cache_dir <- function(storage, classification_path) {
  if (!nzchar(trimws(classification_path))) {
    return(file.path(storage, "classified"))
  }

  key <- gsub("[^A-Za-z0-9._-]+", "_",
              resolve_classification_path(classification_path))
  # Keep the most specific end of very long paths
  key <- substring(key, max(1, nchar(key) - 99))
  file.path(storage, "classified_sources", gsub("^[_.]+", "", key))
}

#' Fetch metadata from the IFCB Dashboard
#'
#' Wraps \code{iRfcb::ifcb_download_dashboard_metadata()} and extracts
#' available cruise numbers. When \code{cache_dir} is given, the download is
#' cached there as an RDS file and subsequent fetches only download bins
#' sampled on or after the newest cached day (see \code{R/metadata_cache.R}),
#' which makes refetching a large archive a matter of seconds.
#'
#' @param dashboard_url Dashboard base URL.
#' @param dataset_name Dataset name (e.g. "RV_Svea").
#' @param cache_dir Optional local storage directory for the metadata cache.
#'   NULL (default) disables caching and always downloads the full export.
#' @param force_full If TRUE, ignore any cache and download the full export
#'   (the cache is still refreshed afterwards).
#' @return A list with \code{metadata} (data.frame), \code{cruise_numbers}
#'   (character vector, possibly empty if no cruise column exists),
#'   \code{incremental} (logical; TRUE when a cached fetch was updated
#'   incrementally), and \code{n_new} (number of bins added or refreshed).
#' @export
fetch_dashboard_metadata <- function(dashboard_url, dataset_name = NULL,
                                     cache_dir = NULL, force_full = FALSE) {
  use_cache <- !is.null(cache_dir) && nzchar(cache_dir)
  cache_file <- if (use_cache) metadata_cache_path(cache_dir) else NULL

  cached <- NULL
  if (use_cache && !force_full) {
    cached <- load_metadata_cache(cache_file, dashboard_url, dataset_name)
    # Incremental fetching needs a time column to define the window; fall
    # back to a full download when the cached export has none.
    if (!is.null(cached) && is.null(metadata_time_col(cached))) cached <- NULL
  }

  incremental <- FALSE
  if (is.null(cached)) {
    metadata <- iRfcb::ifcb_download_dashboard_metadata(
      dashboard_url,
      dataset_name = dataset_name,
      quiet = TRUE
    )
    n_new <- nrow(metadata)
  } else {
    time_col <- metadata_time_col(cached)
    last_date <- suppressWarnings(
      max(as.Date(cached[[time_col]]), na.rm = TRUE)
    )
    if (is.finite(last_date)) {
      fresh <- fetch_metadata_window(dashboard_url, dataset_name,
                                     start_date = last_date)
      metadata <- merge_metadata_increment(cached, fresh, last_date)
      n_new <- nrow(fresh)
      incremental <- TRUE
    } else {
      metadata <- iRfcb::ifcb_download_dashboard_metadata(
        dashboard_url,
        dataset_name = dataset_name,
        quiet = TRUE
      )
      n_new <- nrow(metadata)
    }
  }

  if (use_cache) {
    save_metadata_cache(cache_file, dashboard_url, dataset_name, metadata)
  }

  cruise_numbers <- character(0)
  if ("cruise" %in% names(metadata)) {
    cruise_numbers <- unique(as.character(metadata$cruise))
    cruise_numbers <- cruise_numbers[!is.na(cruise_numbers) & nzchar(cruise_numbers)]
  }

  list(metadata = metadata, cruise_numbers = cruise_numbers,
       incremental = incremental, n_new = n_new)
}

#' Filter metadata by cruise number or date range
#'
#' @param metadata Dashboard metadata data.frame.
#' @param cruise Optional cruise number to filter on.
#' @param date_from Optional start date (Date or character yyyy-mm-dd).
#' @param date_to Optional end date.
#' @return Filtered metadata data.frame.
#' @export
filter_metadata <- function(metadata, cruise = NULL, date_from = NULL, date_to = NULL) {
  if (!is.null(cruise) && nzchar(cruise)) {
    # A requested cruise against metadata without a cruise column used to
    # fall through and return the ENTIRE unfiltered dataset, downloading
    # the whole archive instead of one cruise. Fail loudly instead.
    if (!"cruise" %in% names(metadata)) {
      stop("Cruise '", cruise, "' requested, but the dashboard metadata ",
           "has no cruise column. Use a date range instead.", call. = FALSE)
    }
    # %in% (unlike ==) is NA-safe: rows with a missing cruise are dropped
    # rather than injected as phantom all-NA rows.
    return(metadata[metadata$cruise %in% cruise, ])
  }

  if (!is.null(date_from) && !is.null(date_to)) {
    # Parse sample_time or timestamp column
    time_col <- if ("sample_time" %in% names(metadata)) "sample_time" else "timestamp"
    sample_dates <- as.Date(metadata[[time_col]])
    date_from <- as.Date(date_from)
    date_to <- as.Date(date_to)
    keep <- !is.na(sample_dates) &
      sample_dates >= date_from & sample_dates <= date_to
    return(metadata[keep, ])
  }

  metadata
}

#' Fetch image count metadata from the IFCB Dashboard
#'
#' Retrieves per-sample metadata including image counts and coordinates
#' from the dashboard's export_metadata API endpoint. This is a lightweight
#' call that does not download any raw data files.
#'
#' @param dashboard_url Dashboard base URL (e.g. "https://ifcb.example.com").
#' @param dataset_name Dataset name (e.g. "RV_Svea").
#' @param start_date Start date (Date or character yyyy-mm-dd).
#' @param end_date End date (Date or character yyyy-mm-dd).
#' @return A data.frame with columns: pid, sample_time, latitude, longitude,
#'   n_images, ml_analyzed. Returns empty data.frame on failure.
#' @export
fetch_image_counts <- function(dashboard_url, dataset_name,
                               start_date, end_date) {
  base_url <- paste0(
    sub("/$", "", dashboard_url),
    "/api/export_metadata/",
    utils::URLencode(dataset_name, reserved = TRUE)
  )

  tryCatch({
    resp <- httr2::request(base_url) |>
      httr2::req_url_query(
        start_date = as.character(start_date),
        end_date = as.character(end_date)
      ) |>
      httr2::req_timeout(30) |>
      httr2::req_perform()

    # Decode the response as UTF-8 deterministically (don't depend on the
    # server's Content-Type charset, which may be missing).
    raw_text <- httr2::resp_body_string(resp, encoding = "UTF-8")
    df <- utils::read.csv(textConnection(raw_text), stringsAsFactors = FALSE,
                          encoding = "UTF-8")

    # Keep only rows with valid coordinates
    df <- df[!is.na(df$latitude) & !is.na(df$longitude) &
               df$latitude != 0 & df$longitude != 0, ]

    df[, c("pid", "sample_time", "latitude", "longitude",
           "n_images", "ml_analyzed")]
  }, error = function(e) {
    warning("Failed to fetch image counts: ", e$message, call. = FALSE)
    data.frame(
      pid = character(0), sample_time = character(0),
      latitude = numeric(0), longitude = numeric(0),
      n_images = integer(0), ml_analyzed = numeric(0),
      stringsAsFactors = FALSE
    )
  })
}

#' Image counts for a period from already fetched dashboard metadata
#'
#' The metadata fetched with "Fetch Metadata" is the same
#' \code{export_metadata} table that \code{fetch_image_counts()} requests
#' for a date window, so the cruise-wide image counts can be taken from it
#' without another request to the dashboard.
#'
#' @param metadata Dashboard metadata data.frame (from
#'   \code{fetch_dashboard_metadata()}).
#' @param start_date,end_date First and last day to include (Date or
#'   character yyyy-mm-dd).
#' @return A data.frame with the columns of \code{fetch_image_counts()}
#'   (rows without valid coordinates are dropped), or \code{NULL} when the
#'   metadata lacks a column needed for it.
#' @keywords internal
image_counts_from_metadata <- function(metadata, start_date, end_date) {
  time_col <- if (is.null(metadata)) NULL else metadata_time_col(metadata)
  needed <- c("pid", "latitude", "longitude", "n_images", "ml_analyzed")
  if (is.null(time_col) || !all(needed %in% names(metadata))) return(NULL)

  sample_dates <- as.Date(metadata[[time_col]])
  keep <- !is.na(sample_dates) &
    sample_dates >= as.Date(start_date) & sample_dates <= as.Date(end_date) &
    !is.na(metadata$latitude) & !is.na(metadata$longitude) &
    metadata$latitude != 0 & metadata$longitude != 0

  counts <- data.frame(
    pid = as.character(metadata$pid[keep]),
    sample_time = metadata[[time_col]][keep],
    latitude = as.numeric(metadata$latitude[keep]),
    longitude = as.numeric(metadata$longitude[keep]),
    n_images = metadata$n_images[keep],
    ml_analyzed = as.numeric(metadata$ml_analyzed[keep]),
    stringsAsFactors = FALSE
  )
  rownames(counts) <- NULL
  counts
}

#' Image counts of every sample taken during a cruise
#'
#' Taken from the metadata already in memory when possible; the dashboard is
#' only asked again when that metadata cannot provide them.
#'
#' @param metadata Dashboard metadata data.frame, or \code{NULL}.
#' @param dashboard_url Dashboard base URL.
#' @param dataset_name Dataset name.
#' @param sample_times Sample times of the station-matched samples; their
#'   first and last day define the cruise period.
#' @return A data.frame as returned by \code{fetch_image_counts()}.
#' @keywords internal
cruise_image_counts <- function(metadata, dashboard_url, dataset_name,
                                sample_times) {
  sample_dates <- as.Date(sample_times)
  start_date <- min(sample_dates, na.rm = TRUE)
  end_date <- max(sample_dates, na.rm = TRUE)

  counts <- image_counts_from_metadata(metadata, start_date, end_date)
  if (!is.null(counts)) return(counts)
  fetch_image_counts(dashboard_url, dataset_name, start_date, end_date)
}

#' Download tuning parameters
#'
#' \code{iRfcb::ifcb_download_dashboard_data()} downloads in parallel chunks
#' and sleeps unconditionally after every chunk (its defaults: 5 files per
#' chunk, 2 s sleep). With the 4 small files a sample needs, that idle time
#' dominates a first-time cruise load, so algaware defaults to larger chunks
#' and a much shorter politeness delay. Override for slow or third-party
#' dashboards via \code{options(algaware.download_parallel = ,
#' algaware.download_sleep = )}.
#'
#' @return A list with \code{parallel} and \code{sleep} values.
#' @keywords internal
download_tuning <- function() {
  list(
    parallel = getOption("algaware.download_parallel", 10),
    sleep = getOption("algaware.download_sleep", 0.2)
  )
}

#' Download raw IFCB files for selected bins
#'
#' Downloads .roi, .adc, and .hdr files to local storage. Skips files that
#' already exist. Chunk size and inter-chunk delay are tunable via
#' \code{options()} (see \code{download_tuning()}).
#'
#' @param dashboard_url Dashboard base URL.
#' @param sample_ids Character vector of sample PIDs.
#' @param dest_dir Destination directory.
#' @param progress_callback Optional function(current, total, message) for
#'   progress updates.
#' @return Invisible NULL.
#' @export
download_raw_data <- function(dashboard_url, sample_ids, dest_dir,
                              progress_callback = NULL) {
  validate_sample_ids(sample_ids)
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

  # Check which samples already exist. A sample counts as downloaded only
  # when all three files (.roi, .adc, .hdr) are present: an interrupted
  # download could leave .roi without .hdr, and judging by .roi alone never
  # retried, leaving ml_analyzed unavailable and silently inflating the
  # per-litre concentrations for that visit.
  files_sans_ext <- function(ext) {
    sub(paste0("\\.", ext, "$"), "",
        basename(list.files(dest_dir, pattern = paste0("\\.", ext, "$"),
                            recursive = TRUE)))
  }
  existing <- Reduce(intersect,
                     lapply(c("roi", "adc", "hdr"), files_sans_ext))
  needed <- setdiff(sample_ids, existing)

  if (length(needed) == 0) {
    if (!is.null(progress_callback)) {
      progress_callback(length(sample_ids), length(sample_ids),
                        "Raw data already downloaded")
    }
    return(invisible(NULL))
  }

  if (!is.null(progress_callback)) {
    progress_callback(0, length(needed), "Downloading raw data...")
  }

  tuning <- download_tuning()
  ok <- tryCatch({
    iRfcb::ifcb_download_dashboard_data(
      dashboard_url = dashboard_url,
      samples = needed,
      file_types = c("roi", "adc", "hdr"),
      dest_dir = dest_dir,
      parallel_downloads = tuning$parallel,
      sleep_time = tuning$sleep,
      quiet = TRUE
    )
    TRUE
  }, error = function(e) {
    warning("Failed to download raw data: ", e$message, call. = FALSE)
    FALSE
  })

  if (!is.null(progress_callback)) {
    progress_callback(length(needed), length(needed),
                      if (ok) "Raw data downloaded"
                      else "Raw data download failed (see warnings)")
  }

  invisible(NULL)
}

#' Download feature files for selected bins
#'
#' @param dashboard_url Dashboard base URL (must include dataset path for
#'   features).
#' @param sample_ids Character vector of sample PIDs.
#' @param dest_dir Destination directory.
#' @param progress_callback Optional progress callback.
#' @return Invisible NULL.
#' @export
download_features <- function(dashboard_url, sample_ids, dest_dir,
                              progress_callback = NULL) {
  validate_sample_ids(sample_ids)
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

  # Feature files are written as <pid>_features.csv (or <pid>_fea_vN.csv),
  # so the "_features"/"_fea_vN" suffix must be stripped before comparing to
  # the bare sample IDs; comparing on the full basename never matched, and
  # every reload re-downloaded all feature files.
  existing <- unique(sub("_(features|fea)(_v\\w+)?$", "",
                         tools::file_path_sans_ext(basename(
                           list.files(dest_dir, pattern = "\\.csv$",
                                      recursive = TRUE)
                         ))))
  needed <- setdiff(sample_ids, existing)

  if (length(needed) == 0) {
    if (!is.null(progress_callback)) {
      progress_callback(length(sample_ids), length(sample_ids),
                        "Features already downloaded")
    }
    return(invisible(NULL))
  }

  if (!is.null(progress_callback)) {
    progress_callback(0, length(needed), "Downloading features...")
  }

  tuning <- download_tuning()
  tryCatch(
    iRfcb::ifcb_download_dashboard_data(
      dashboard_url = dashboard_url,
      samples = needed,
      file_types = "features",
      dest_dir = dest_dir,
      parallel_downloads = tuning$parallel,
      sleep_time = tuning$sleep,
      quiet = TRUE
    ),
    error = function(e) {
      warning("Failed to download features: ", e$message, call. = FALSE)
    }
  )

  if (!is.null(progress_callback)) {
    progress_callback(length(needed), length(needed), "Features downloaded")
  }

  invisible(NULL)
}

#' Copy classification H5 files for selected bins
#'
#' Locates \code{*_class.h5} files by constructing direct paths from sample
#' IDs rather than listing the full directory tree. The classification path
#' is expected to contain yearly subfolders (e.g. \code{class2024_v3}).
#' Only the subfolder matching each sample's year is searched.
#'
#' @param classification_path Source directory containing yearly subfolders
#'   with .h5 files.
#' @param sample_ids Character vector of sample PIDs (e.g.
#'   \code{"D20221023T000155_IFCB134"}).
#' @param dest_dir Destination directory.
#' @param progress_callback Optional progress callback.
#' @return Invisible character vector of copied file paths.
#' @export
copy_classification_files <- function(classification_path, sample_ids,
                                      dest_dir, progress_callback = NULL) {
  validate_sample_ids(sample_ids)
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  classification_path <- resolve_classification_path(classification_path)

  # Skip samples already copied locally
  existing_h5 <- list.files(dest_dir, pattern = "\\.h5$")
  existing_samples <- sub("_class.*\\.h5$", "", existing_h5)
  needed <- setdiff(sample_ids, existing_samples)

  if (length(needed) == 0) {
    if (!is.null(progress_callback)) {
      progress_callback(length(sample_ids), length(sample_ids),
                        "Classification files already copied")
    }
    return(invisible(character(0)))
  }

  # Extract year from sample ID (format: D20221023T...)
  sample_years <- substr(needed, 2, 5)
  root_name <- basename(normalizePath(classification_path, winslash = "/",
                                      mustWork = FALSE))
  root_is_year_dir <- grepl("^class\\d{4}(_|$)", root_name, ignore.case = TRUE)

  if (!is.null(progress_callback)) {
    progress_callback(0, length(needed),
                      paste0("Copying ", length(needed),
                             " classification files..."))
  }

  # Find the yearly folder(s) of each year once, using direct top-level
  # globbing instead of list.dirs(). This is typically more reliable on
  # network drives and still avoids traversing large directory trees. A
  # cruise covers one or two years, so this is one or two lookups on the
  # (often remote) source instead of one per sample.
  years <- unique(sample_years)
  year_dirs_by_year <- stats::setNames(lapply(years, function(year) {
    year_dirs <- Sys.glob(file.path(
      classification_path,
      paste0("[Cc][Ll][Aa][Ss][Ss]", year, "*")
    ))
    if (root_is_year_dir &&
        grepl(paste0("^class", year, "(_|$)"), root_name, ignore.case = TRUE)) {
      year_dirs <- unique(c(classification_path, year_dirs))
    }
    year_dirs
  }), years)

  copied <- vapply(seq_along(needed), function(i) {
    sid <- needed[i]
    h5_name <- paste0(sid, "_class.h5")
    dest <- file.path(dest_dir, h5_name)

    # Direct-path lookup only: exact expected file name in expected year dirs.
    src <- NULL
    for (yd in year_dirs_by_year[[sample_years[i]]]) {
      candidate <- file.path(yd, h5_name)
      if (file.exists(candidate)) {
        src <- candidate
        break
      }
    }

    if (!is.null(src)) {
      file.copy(src, dest, overwrite = FALSE)
      dest
    } else {
      NA_character_
    }
  }, character(1))
  copied <- copied[!is.na(copied)]

  if (!is.null(progress_callback)) {
    progress_callback(length(sample_ids), length(sample_ids),
                      "Classification files ready")
  }

  invisible(copied)
}
