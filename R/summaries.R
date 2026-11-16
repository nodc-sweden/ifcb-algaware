#' Station summaries of the current session
#'
#' One implementation of "turn the working classifications into station
#' summaries", shared by the summary refresh in \code{inst/app/server.R}
#' (after corrections and sample exclusions) and by report generation.
#' The report used to compute its own copy without updating the app state,
#' so anything derived from the state -- most visibly the phytoplankton
#' group of each taxon -- could describe the data as it was before the
#' latest corrections.
#'
#' @name station-summaries
#' @keywords internal
NULL

#' Mean FerryBox chlorophyll per station
#'
#' @param matched_metadata Station-matched metadata with \code{pid},
#'   \code{STATION_NAME} and \code{sample_time}.
#' @param ferrybox_data Data frame from \code{collect_ferrybox_data()} with
#'   \code{timestamp} and \code{chl}.
#' @return A data.frame with \code{STATION_NAME} and \code{chl_mean}, or
#'   \code{NULL} when there is no valid chlorophyll value for any station
#'   (so the column is left out rather than merged in as all-\code{NA}).
#' @keywords internal
summarize_ferrybox_chl <- function(matched_metadata, ferrybox_data) {
  if (is.null(matched_metadata) || nrow(matched_metadata) == 0 ||
      is.null(ferrybox_data) || nrow(ferrybox_data) == 0 ||
      !"chl" %in% names(ferrybox_data)) {
    return(NULL)
  }

  # One row per timestamp: a timestamp listed twice would duplicate the
  # samples taken at that time in the merge below and weight them double.
  ferrybox_chl <- ferrybox_data[!duplicated(ferrybox_data$timestamp),
                                c("timestamp", "chl")]
  matched_fb <- merge(
    matched_metadata[, c("pid", "STATION_NAME", "sample_time")],
    ferrybox_chl,
    by.x = "sample_time", by.y = "timestamp",
    all.x = TRUE
  )
  if (nrow(matched_fb) == 0) return(NULL)

  chl_summary <- stats::aggregate(
    chl ~ STATION_NAME,
    data = matched_fb,
    FUN = function(x) {
      vals <- x[!is.na(x)]
      if (length(vals) == 0) NA_real_ else mean(vals)
    },
    na.action = stats::na.pass
  )
  names(chl_summary)[names(chl_summary) == "chl"] <- "chl_mean"

  if (all(is.na(chl_summary$chl_mean))) return(NULL)
  chl_summary
}

#' Station summaries without any data
#'
#' @return A list shaped like the result of
#'   \code{compute_station_summaries()}.
#' @keywords internal
empty_station_summaries <- function() {
  list(
    station_summary = NULL,
    baltic_wide = data.frame(scientific_name = character(0)),
    westcoast_wide = data.frame(scientific_name = character(0)),
    ferrybox_chl = NULL
  )
}

#' Compute the station summaries from the working classifications
#'
#' Uses the in-memory per-ROI cache built at load time (see
#' \code{recompute_biovolume_data()}); custom classes are merged into the
#' taxa lookup first.
#'
#' @param rv Reactive values (or list-like) with \code{classifications},
#'   \code{matched_metadata}, \code{taxa_lookup}, \code{custom_classes},
#'   \code{ferrybox_data}, \code{biovolume_cache} and \code{diatom_status}.
#' @param config Reactive values (or list-like) with settings.
#' @return A list with \code{station_summary}, \code{baltic_wide},
#'   \code{westcoast_wide} and \code{ferrybox_chl}; the empty variant (see
#'   \code{empty_station_summaries()}) without active samples or
#'   classifications.
#' @keywords internal
compute_station_summaries <- function(rv, config) {
  if (is.null(rv$matched_metadata) || nrow(rv$matched_metadata) == 0 ||
      is.null(rv$classifications) || nrow(rv$classifications) == 0) {
    return(empty_station_summaries())
  }

  non_bio <- parse_non_bio_classes(config$non_biological_classes)
  taxa_lookup <- merge_custom_taxa(rv$taxa_lookup, rv$custom_classes)
  biovolume_data <- recompute_biovolume_data(rv, config, taxa_lookup, non_bio)
  station_summary <- aggregate_station_data(biovolume_data,
                                            rv$matched_metadata)

  ferrybox_chl <- summarize_ferrybox_chl(rv$matched_metadata,
                                         rv$ferrybox_data)
  if (!is.null(ferrybox_chl)) {
    station_summary <- merge(station_summary, ferrybox_chl,
                             by = "STATION_NAME", all.x = TRUE)
  }

  list(
    station_summary = station_summary,
    baltic_wide = create_wide_summary(station_summary, "EAST"),
    westcoast_wide = create_wide_summary(station_summary, "WEST"),
    ferrybox_chl = ferrybox_chl
  )
}

#' Recompute the station summaries and store them in the app state
#'
#' Marks the summaries stale before doing the work and clears the flag only
#' when the computation succeeds, so a failure (e.g. a missing feature file)
#' leaves the flag set and the refresh is retried later.
#'
#' @param rv Reactive values for app state.
#' @param config Reactive values with settings.
#' @return A list with \code{station_summary}, \code{baltic_wide},
#'   \code{westcoast_wide} and \code{ferrybox_chl}, invisibly.
#'   \code{station_summary} is \code{NULL} when no samples are active.
#' @export
refresh_station_summaries <- function(rv, config) {
  rv$summaries_stale <- TRUE
  summaries <- compute_station_summaries(rv, config)

  rv$ferrybox_chl <- summaries$ferrybox_chl
  rv$station_summary <- summaries$station_summary
  rv$baltic_wide <- summaries$baltic_wide
  rv$westcoast_wide <- summaries$westcoast_wide
  rv$summaries_stale <- FALSE
  invisible(summaries)
}
