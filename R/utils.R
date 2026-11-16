#' Null coalescing operator
#'
#' Base R only ships \code{\%||\%} from 4.4.0, while this package supports
#' R >= 4.1. It must also be exported (not just defined internally): the
#' Shiny app in \code{inst/app/} resolves names through the attached
#' namespace, so an internal definition would leave \code{server.R} without
#' it on older R versions.
#'
#' @param x,y Any objects.
#' @return \code{x} unless it is \code{NULL}, in which case \code{y}.
#' @name null-coalesce
#' @keywords internal
#' @export
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Get the configuration directory for algaware
#'
#' @return Path to the configuration directory
#' @keywords internal
get_config_dir <- function() {
  config_dir <- tools::R_user_dir("algaware", "config")
  if (!dir.exists(config_dir)) {
    dir.create(config_dir, recursive = TRUE, showWarnings = FALSE)
  }
  config_dir
}

#' Get path to settings file
#'
#' @return Path to the settings JSON file
#' @keywords internal
get_settings_path <- function() {
  file.path(get_config_dir(), "settings.json")
}

#' Default settings for algaware
#'
#' @return A named list of default settings
#' @keywords internal
default_settings <- function() {
  list(
    dashboard_url = "",
    dashboard_dataset = "",
    classification_path = "",
    ferrybox_path = "",
    local_storage_path = file.path(getwd(), "algaware_data"),
    db_folder = "",
    non_biological_classes = paste0("detritus,Air_bubbles,Beads,Debris,mix,",
                                    "mixed,Mixed,Faecal_pellet"),
    annotator = "",
    report_dnr = "",
    extra_stations = list(),
    pixels_per_micron = 2.77,  # IFCB optical calibration (pixels per micron)
    n_mosaic_taxa = 5L,       # Number of top taxa to show in report mosaics
    n_mosaic_images = 32L,    # Max images per mosaic panel
    include_class_mosaics = FALSE,  # Include per-class mosaics in report
    ctd_cnv_folder = "",            # Path to folder with .cnv CTD files
    ctd_lims_path = "",             # Path to LIMS data.txt file
    settings_version = 2L           # Bumped when saved settings need migrating
  )
}

#' Normalise character columns of a data frame to UTF-8
#'
#' After reading a text file with an explicit \code{encoding}, this re-encodes
#' every character column to UTF-8 so downstream joins, matches and report
#' output behave identically regardless of the R session's native locale
#' (e.g. a non-UTF-8 Windows Server, where Å/Ä/Ö would otherwise be mangled
#' and silently drop rows). Strings already in UTF-8 are left unchanged.
#'
#' @param df A data.frame.
#' @return The data.frame with all character columns marked/encoded as UTF-8.
#' @keywords internal
as_utf8_columns <- function(df) {
  char_cols <- vapply(df, is.character, logical(1))
  df[char_cols] <- lapply(df[char_cols], enc2utf8)
  df
}

# The SHARK station register read during this R session. It ships inside
# SHARK4R and does not change while the app runs, but reading its ~10 000
# rows takes a noticeable moment and happened on every summary update,
# station match and microscopy upload.
.station_cache <- new.env(parent = emptyenv())

#' Load SHARK station bundle (internal wrapper)
#'
#' Wraps the internal \code{SHARK4R:::load_station_bundle()} call to
#' centralise the dependency and provide a fallback. The register is read
#' once per R session; a failed read is not cached, so it is tried again on
#' the next call.
#'
#' @param verbose Passed to \code{load_station_bundle}.
#' @return A data.frame of SHARK stations, or an empty data.frame on failure.
#' @keywords internal
load_shark_stations <- function(verbose = FALSE) {
  if (!is.null(.station_cache$stations)) return(.station_cache$stations)

  stations <- tryCatch(
    read_shark_station_bundle(verbose = verbose),
    error = function(e) {
      warning("Failed to load SHARK station bundle: ", e$message,
              call. = FALSE)
      NULL
    }
  )
  if (is.null(stations)) return(data.frame(STATION_NAME = character(0)))

  .station_cache$stations <- stations
  stations
}

#' Read the SHARK station register from SHARK4R
#'
#' @param verbose Passed to \code{load_station_bundle}.
#' @return A data.frame of SHARK stations.
#' @keywords internal
read_shark_station_bundle <- function(verbose = FALSE) {
  SHARK4R:::load_station_bundle(verbose = verbose)
}

#' Load persistent settings
#'
#' @return A named list of settings
#' @export
load_settings <- function() {
  defaults <- default_settings()
  path <- get_settings_path()

  if (!file.exists(path)) {
    return(defaults)
  }

  tryCatch({
    # simplifyDataFrame = FALSE keeps `extra_stations` (saved as a JSON array
    # of objects) a list of per-station lists. The default simplification
    # turned it into a data.frame, which every consumer (station loading,
    # the Settings tab) then crashed on with "$ operator is invalid for
    # atomic vectors" -- permanently, since the Settings tab could no longer
    # open to remove the station.
    saved <- jsonlite::fromJSON(path, simplifyVector = TRUE,
                                simplifyDataFrame = FALSE)
    # Merge saved over defaults (saved values win)
    for (key in names(saved)) {
      defaults[[key]] <- saved[[key]]
    }
    defaults$extra_stations <- normalize_extra_stations(defaults$extra_stations)
    migrate_settings(defaults, saved$settings_version %||% 1L)
  }, error = function(e) {
    warning("Failed to load settings: ", e$message, call. = FALSE)
    default_settings()
  })
}

#' Bring settings saved by an older algaware version up to date
#'
#' Each step runs once: the migrated settings carry the current
#' \code{settings_version}, which is persisted on the next save, so later
#' user edits (e.g. removing a class again) are kept.
#'
#' @param settings Settings list with saved values merged over the defaults.
#' @param saved_version \code{settings_version} of the saved file (1 for
#'   files written before the field existed).
#' @return The migrated settings list.
#' @keywords internal
migrate_settings <- function(settings, saved_version) {
  if (saved_version < 2) {
    # The V7 classifier renamed "mixed" to "Mixed" and added Faecal_pellet
    settings$non_biological_classes <- add_non_bio_classes(
      settings$non_biological_classes, c("Mixed", "Faecal_pellet")
    )
  }
  settings$settings_version <- default_settings()$settings_version
  settings
}

#' Append classes to a comma-separated non-biological class string
#'
#' @param class_string Comma-separated class names.
#' @param classes Class names to add when not already listed.
#' @return The extended comma-separated string.
#' @keywords internal
add_non_bio_classes <- function(class_string, classes) {
  missing <- setdiff(classes, parse_non_bio_classes(class_string))
  if (length(missing) == 0) return(class_string)
  if (!nzchar(trimws(class_string))) return(paste(missing, collapse = ","))
  paste(c(sub("[,[:space:]]+$", "", class_string), missing), collapse = ",")
}

#' Normalise extra_stations to a list of per-station lists
#'
#' Settings files written while the data.frame read bug was live may have been
#' re-saved in a mangled shape; accept both a data.frame and a list of lists
#' so those installations recover on the next load.
#'
#' @param x The \code{extra_stations} value read from settings.
#' @return A list of station lists (possibly empty).
#' @keywords internal
normalize_extra_stations <- function(x) {
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) as.list(x[i, ])))
  }
  if (!is.list(x)) {
    return(list())
  }
  x
}

#' Save settings to disk
#'
#' @param settings A named list of settings to persist
#' @return Invisible NULL
#' @export
save_settings <- function(settings) {
  path <- get_settings_path()
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(settings, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(NULL)
}

#' Parse non-biological classes from comma-separated string
#'
#' @param class_string Comma-separated class names
#' @return Character vector of trimmed class names
#' @export
parse_non_bio_classes <- function(class_string) {
  classes <- trimws(unlist(strsplit(class_string, ",")))
  classes[nzchar(classes)]
}

#' Read ROI dimensions from an ADC file
#'
#' @param adc_path Path to the .adc file
#' @return A data.frame with roi_number, width, height, roi_area columns
#' @keywords internal
read_roi_dimensions <- function(adc_path) {
  if (!file.exists(adc_path)) {
    return(data.frame(roi_number = integer(0),
                      width = integer(0),
                      height = integer(0),
                      roi_area = integer(0)))
  }

  adc <- utils::read.csv(adc_path, header = FALSE)
  data.frame(
    roi_number = seq_len(nrow(adc)),
    width = adc$V16,
    height = adc$V17,
    roi_area = adc$V16 * adc$V17
  )
}
