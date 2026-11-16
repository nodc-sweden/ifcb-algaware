#' Summarize biovolumes for classified bins
#'
#' Wraps \code{iRfcb::ifcb_summarize_biovolumes()} and joins with taxonomy.
#'
#' @param feature_folder Path to the feature CSV directory.
#' @param hdr_folder Path to the raw data directory (for .hdr files).
#' @param classifications A data.frame from \code{read_h5_classifications()}.
#' @param taxa_lookup A data.frame with columns \code{clean_names},
#'   \code{name}, \code{AphiaID}.
#' @param non_bio_classes Character vector of non-biological class names to
#'   exclude.
#' @param pixels_per_micron Conversion factor from pixels to microns.
#'   Default 2.77, which is the optical calibration constant for the standard
#'   IFCB instrument. Different IFCB units may use slightly different values.
#' @param custom_classes Optional data frame of custom classes with an
#'   \code{is_diatom} column. Used to extend diatom identification.
#' @return A data.frame with per-sample, per-class biovolume data joined with
#'   taxonomy.
#' @export
summarize_biovolumes <- function(feature_folder, hdr_folder, classifications,
                                 taxa_lookup, non_bio_classes = character(0),
                                 pixels_per_micron = 2.77,
                                 custom_classes = NULL) {
  # Build image name (sample_NNNNN format)
  image_names <- paste0(classifications$sample_name, "_",
                        sprintf("%05d", classifications$roi_number))

  # Identify diatom classes from taxa lookup and custom classes
  diatom_classes <- identify_diatom_classes(taxa_lookup, custom_classes)

  biovolume_data <- iRfcb::ifcb_summarize_biovolumes(
    feature_folder = feature_folder,
    hdr_folder = hdr_folder,
    custom_images = image_names,
    custom_classes = classifications$class_name,
    diatom_include = diatom_classes,
    micron_factor = 1 / pixels_per_micron,
    verbose = FALSE
  )

  finalize_biovolume_data(biovolume_data, taxa_lookup, non_bio_classes)
}

#' Join taxonomy onto biovolume data and drop non-biological classes
#'
#' Shared tail of \code{summarize_biovolumes()} and
#' \code{summarize_biovolumes_cached()}: joins the taxa lookup, fills missing
#' names/flags, and removes non-biological classes.
#'
#' @param biovolume_data Per-sample, per-class biovolume data.frame with a
#'   \code{class} column.
#' @param taxa_lookup A data.frame with columns \code{clean_names},
#'   \code{name}, \code{AphiaID} (and optionally \code{sflag}).
#' @param non_bio_classes Character vector of non-biological class names to
#'   exclude.
#' @return The joined and filtered data.frame.
#' @keywords internal
finalize_biovolume_data <- function(biovolume_data, taxa_lookup,
                                    non_bio_classes = character(0)) {
  # Join with taxonomy (include sflag if present)
  lookup_cols <- intersect(c("clean_names", "name", "sflag", "AphiaID"),
                           names(taxa_lookup))
  biovolume_data <- merge(
    biovolume_data,
    taxa_lookup[, lookup_cols],
    by.x = "class",
    by.y = "clean_names",
    all.x = TRUE
  )

  # Ensure sflag column exists even if not in taxa_lookup (rep() keeps the
  # assignment valid for zero-row inputs, e.g. an empty cached summary)
  if (!"sflag" %in% names(biovolume_data)) {
    biovolume_data$sflag <- rep("", nrow(biovolume_data))
  }

  # Fall back to class name when taxa lookup has no entry or a blank name.
  # This prevents NA/empty names from merging distinct classes in aggregation.
  if ("name" %in% names(biovolume_data)) {
    missing_name <- is.na(biovolume_data$name) | biovolume_data$name == ""
    biovolume_data$name[missing_name] <- biovolume_data$class[missing_name]
    biovolume_data$sflag[missing_name] <- ""
  }
  if ("AphiaID" %in% names(biovolume_data)) {
    biovolume_data$AphiaID[biovolume_data$class == "unclassified"] <- NA_integer_
  }
  biovolume_data$sflag[is.na(biovolume_data$sflag)] <- ""

  # Remove non-biological classes
  if (length(non_bio_classes) > 0) {
    biovolume_data <- biovolume_data[!biovolume_data$class %in% non_bio_classes, ]
  }

  biovolume_data
}

#' Identify diatom classes from taxa lookup
#'
#' Diatoms require a different biovolume formula than other phytoplankton
#' (they have silica frustules that affect the carbon:biovolume ratio).
#' The primary source is the curated \code{is_diatom} column of the taxa
#' lookup (seeded once from WoRMS); rows without a value -- and lookups
#' predating the column -- fall back to matching class names against known
#' diatom genera. The result feeds the \code{diatom_include} argument of
#' \code{iRfcb::ifcb_summarize_biovolumes()} and the cached summary path.
#'
#' @param taxa_lookup A data.frame with a \code{clean_names} column and
#'   optionally a logical \code{is_diatom} column.
#' @return Character vector of class names likely to be diatoms.
#' @keywords internal
identify_diatom_classes <- function(taxa_lookup, custom_classes = NULL) {
  # Genus-level patterns for diatom taxa (Bacillariophyta), matched
  # case-insensitively as substrings (so "Asterionell" catches both
  # Asterionella and Asterionellopsis)
  diatom_patterns <- c(
    "Navicula", "Actinocyclus", "Achnanthes", "Proboscia", "Rhizosolenia",
    "Chaetocero", "Centrales", "Coscinodiscus", "Thalassiosira",
    "Skeletonema", "Pseudo-nitzschia", "Nitzschia", "Ditylum", "Guinardia",
    "Dactyliosolen", "Lauderia", "Leptocylindrus", "Eucampia", "Corethron",
    "Melosira", "Paralia", "Fragilaria", "Asterionell", "Cerataulina",
    "Pauliella", "Pennales", "Odontella", "Porosira", "Stellarima",
    "Sundstroemia", "Thalassionema", "Trieres", "Diatoma", "Licmophora",
    "Striatella", "Cocconeis", "Cylindrotheca", "Attheya", "Bacillaria",
    "Bacteriastrum", "Cyclotella", "Detonula", "Entomoneis", "Gyrosigma",
    "Pleurosigma", "Lithodesmium", "Phaeodactylum", "Pseudosolenia",
    "Stephanopyxis"
  )
  pattern <- paste(diatom_patterns, collapse = "|")

  if ("is_diatom" %in% names(taxa_lookup)) {
    flag <- as.logical(taxa_lookup$is_diatom)
    diatoms <- taxa_lookup$clean_names[!is.na(flag) & flag]
    # Rows without an explicit flag (e.g. newly added lookup entries) fall
    # back to the genus pattern list
    unflagged <- taxa_lookup$clean_names[is.na(flag)]
    diatoms <- c(diatoms, unflagged[grepl(pattern, unflagged,
                                          ignore.case = TRUE)])
  } else {
    diatoms <- taxa_lookup$clean_names[grepl(pattern, taxa_lookup$clean_names,
                                             ignore.case = TRUE)]
  }

  # Include custom classes flagged as diatoms
  if (!is.null(custom_classes) && nrow(custom_classes) > 0 &&
      "is_diatom" %in% names(custom_classes)) {
    custom_diatoms <- custom_classes$clean_names[custom_classes$is_diatom]
    diatoms <- unique(c(diatoms, custom_diatoms))
  }

  diatoms
}

#' Compute representative visit dates
#'
#' For each station visit, determines the most common sample date.
#'
#' @param all_data Data.frame with visit_id, STATION_NAME, sample_date columns.
#' @return Data.frame with visit_id, STATION_NAME, visit_date columns.
#' @keywords internal
compute_visit_dates <- function(all_data) {
  visit_dates <- stats::aggregate(
    sample_date ~ visit_id + STATION_NAME,
    data = all_data,
    FUN = function(x) {
      tab <- table(x)
      as.Date(names(tab)[which.max(tab)])
    }
  )
  names(visit_dates)[3] <- "visit_date"
  visit_dates
}

#' Compute sample volumes per station visit
#'
#' @param all_data Data.frame with sample, visit_id, STATION_NAME,
#'   ml_analyzed, sample_time columns.
#' @return Data.frame with visit_id, STATION_NAME, total_ml_analyzed,
#'   median_time columns.
#' @keywords internal
compute_sample_volumes <- function(all_data) {
  sample_meta <- unique(all_data[, c("sample", "visit_id", "STATION_NAME",
                                     "ml_analyzed", "sample_time")])
  sample_volume <- stats::aggregate(
    cbind(total_ml_analyzed = ml_analyzed) ~ visit_id + STATION_NAME,
    data = sample_meta,
    FUN = sum,
    na.rm = TRUE
  )
  n_samples <- stats::aggregate(
    sample ~ visit_id + STATION_NAME,
    data = sample_meta,
    FUN = length
  )
  names(n_samples)[3] <- "n_samples"
  tz <- attr(sample_meta$sample_time, "tzone")
  if (is.null(tz) || !nzchar(tz)) tz <- "UTC"
  median_time <- stats::aggregate(
    sample_time ~ visit_id + STATION_NAME,
    data = sample_meta,
    FUN = function(x) stats::median(as.numeric(x))
  )
  names(median_time)[3] <- "median_time"
  median_time$median_time <- as.POSIXct(median_time$median_time,
                                        origin = "1970-01-01",
                                        tz = tz)
  result <- merge(sample_volume, n_samples, by = c("visit_id", "STATION_NAME"))
  merge(result, median_time, by = c("visit_id", "STATION_NAME"))
}

#' Compute per-liter concentrations from aggregated data
#'
#' @param agg Data.frame with total_counts, total_biovolume_mm3,
#'   total_carbon_ug, total_ml_analyzed columns.
#' @return The input data.frame with added counts_per_liter,
#'   biovolume_mm3_per_liter, carbon_ug_per_liter columns.
#' @keywords internal
compute_per_liter <- function(agg) {
  ml_liters <- agg$total_ml_analyzed / 1000
  ml_liters[ml_liters <= 0 | is.na(ml_liters)] <- NA_real_
  agg$counts_per_liter <- agg$total_counts / ml_liters
  agg$biovolume_mm3_per_liter <- agg$total_biovolume_mm3 / ml_liters
  agg$carbon_ug_per_liter <- agg$total_carbon_ug / ml_liters
  agg
}

#' Compute presence categories based on percentage of total counts
#'
#' Categories follow the SHARK/HELCOM abundance scale:
#' 5 = dominant (>=50%), 4 = abundant (>=10%),
#' 3 = common (>=1%), 2 = scarce (>=0.1%), 1 = rare (>0%), 0 = absent.
#'
#' @param agg Data.frame with visit_id, STATION_NAME, counts_per_liter.
#' @return The input data.frame with added pct and Presence_cat columns.
#' @keywords internal
compute_presence_categories <- function(agg) {
  station_totals <- stats::aggregate(
    counts_per_liter ~ visit_id + STATION_NAME,
    data = agg,
    FUN = sum,
    na.rm = TRUE
  )
  names(station_totals)[3] <- "sample_counts"
  agg <- merge(agg, station_totals, by = c("visit_id", "STATION_NAME"),
               all.x = TRUE)

  agg$pct <- ifelse(agg$sample_counts > 0,
                    agg$counts_per_liter / agg$sample_counts, 0)

  agg$Presence_cat <- ifelse(
    agg$pct >= 0.50, 5L,
    ifelse(agg$pct >= 0.10, 4L,
    ifelse(agg$pct >= 0.01, 3L,
    ifelse(agg$pct >= 0.001, 2L,
    ifelse(agg$pct > 0, 1L, 0L)))))

  agg
}

#' Aggregate biovolume data per station visit
#'
#' Aggregates sample volumes, computes per-liter concentrations, and assigns
#' presence categories.
#'
#' @param biovolume_data Output from \code{summarize_biovolumes()}.
#' @param metadata Station-matched metadata with \code{STATION_NAME},
#'   \code{COAST}, \code{STATION_NAME_SHORT}, \code{sample_time}, and
#'   \code{ml_analyzed} columns.
#' @return A data.frame with per-station, per-taxon summary including
#'   \code{counts_per_liter}, \code{biovolume_mm3_per_liter},
#'   \code{carbon_ug_per_liter}, and \code{Presence_cat}.
#' @export
aggregate_station_data <- function(biovolume_data, metadata) {
  all_data <- merge(
    biovolume_data,
    metadata[, c("pid", "STATION_NAME", "STATION_NAME_SHORT", "COAST",
                 "sample_time")],
    by.x = "sample",
    by.y = "pid",
    all.x = TRUE
  )

  all_data$sample_date <- as.Date(all_data$sample_time)

  # Derive visit numbering from the metadata (one row per sample), not from
  # the biovolume rows: samples absent here (failed feature file, only
  # non-biological classes) would otherwise shift the numbering relative to
  # compute_unclassified_fractions(), attaching unclassified percentages to
  # the wrong visit in the report.
  visits <- assign_station_visits(
    metadata[, c("pid", "STATION_NAME", "sample_time")]
  )
  all_data <- merge(all_data, visits[, c("pid", "visit_id")],
                    by.x = "sample", by.y = "pid", all.x = TRUE)

  visit_dates <- compute_visit_dates(all_data)
  all_data <- merge(all_data, visit_dates, by = c("visit_id", "STATION_NAME"),
                    all.x = TRUE)

  sample_volume <- compute_sample_volumes(all_data)

  # AphiaID is excluded from the formula because stats::aggregate drops rows
  # where any grouping variable is NA (which is the case for "Unclassified").
  # It is joined back afterwards from the unique name->AphiaID mapping.
  #
  # na.action = na.pass is required so that a row with a valid count but an NA
  # measure (e.g. a missing/failed feature file leaves biovolume_mm3 or
  # carbon_ug as NA) is NOT dropped entirely. The default (na.omit) would
  # discard the whole row before FUN runs, silently under-reporting counts and
  # corrupting the per-liter concentrations and presence categories. With
  # na.pass the per-column na.rm = TRUE handles the NAs correctly.
  agg <- stats::aggregate(
    cbind(total_counts = counts,
          total_biovolume_mm3 = biovolume_mm3,
          total_carbon_ug = carbon_ug) ~
      visit_id + STATION_NAME + STATION_NAME_SHORT + COAST + visit_date +
      name + sflag,
    data = all_data,
    FUN = sum,
    na.rm = TRUE,
    na.action = stats::na.pass
  )

  # Collapse to a single AphiaID per (name, sflag) before joining. If a key
  # mapped to more than one distinct AphiaID, the merge would multiply the
  # aggregated rows and double-count that taxon's biovolume in the report.
  aphia_map <- unique(all_data[, c("name", "sflag", "AphiaID")])
  # Sort NA AphiaIDs last so a non-NA value is kept when a key has both.
  aphia_map <- aphia_map[order(is.na(aphia_map$AphiaID)), ]
  aphia_map <- aphia_map[!duplicated(aphia_map[, c("name", "sflag")]), ]
  agg <- merge(agg, aphia_map, by = c("name", "sflag"), all.x = TRUE)

  agg <- merge(agg, sample_volume, by = c("visit_id", "STATION_NAME"),
               all.x = TRUE)

  agg <- compute_per_liter(agg)

  # Join station coordinates. The SHARK register contains a handful of
  # station names listed twice with different coordinates (e.g. "G2");
  # unique() on the name+coordinate triplet keeps both rows, and the merge
  # would then duplicate every (visit, taxon) row of that station, doubling
  # its biomass everywhere downstream. Keep exactly one row per name.
  station_list <- load_shark_stations(verbose = FALSE)
  station_coords <- unique(station_list[, c("STATION_NAME",
                                            "LATITUDE_WGS84_SWEREF99_DD",
                                            "LONGITUDE_WGS84_SWEREF99_DD")])
  station_coords <- station_coords[!duplicated(station_coords$STATION_NAME), ]
  agg <- merge(agg, station_coords, by = "STATION_NAME", all.x = TRUE)

  compute_presence_categories(agg)
}

#' Collect ferrybox data for station visits
#'
#' A ferrybox folder that cannot be used -- it does not exist, or holds no
#' file covering the sample times, as for a cruise whose ferrybox data has
#' not been delivered yet -- gives a warning and an empty result rather than
#' an error, so that missing chlorophyll never stops a cruise from loading.
#'
#' @param sample_times POSIXct vector of sample timestamps.
#' @param ferrybox_path Path to ferrybox data folder.
#' @return A data.frame with chlorophyll and other measurements per timestamp
#'   (zero rows when no ferrybox data is available).
#' @export
collect_ferrybox_data <- function(sample_times, ferrybox_path) {
  empty <- data.frame(
    timestamp = sample_times[0],
    chl = numeric(0),
    stringsAsFactors = FALSE
  )
  if (!nzchar(ferrybox_path)) return(empty)
  if (!dir.exists(ferrybox_path)) {
    warning("FerryBox folder not found: ", ferrybox_path, call. = FALSE)
    return(empty)
  }

  # SEATRACK parameter codes for ferrybox sensors. Each "8xxxx" code is a
  # measurement parameter; the corresponding "88xxxx" is its QC flag (1 = good).
  # Key parameter: 8063 = chlorophyll fluorescence (ug/L), 88063 = its QC flag.
  ferrybox_parameters <- c("70", "80070", "8063", "88063", "8165", "88165",
                           "8173", "88173", "8166", "88166", "8172", "88172",
                           "8174", "88174", "8177", "88177", "8179", "88179",
                           "8181", "88181", "8190", "88190", "8191", "88191")

  fb_data <- tryCatch(
    iRfcb::ifcb_get_ferrybox_data(
      unique(sample_times),
      ferrybox_folder = ferrybox_path,
      parameters = ferrybox_parameters
    ),
    error = function(e) {
      warning("FerryBox data could not be read: ", conditionMessage(e),
              call. = FALSE)
      NULL
    }
  )
  if (is.null(fb_data)) return(empty)

  # Extract chlorophyll fluorescence (parameter 8063), keeping only values
  # where the QC flag (parameter 88063) equals 1 (= quality approved)
  if (nrow(fb_data) > 0 && "8063" %in% names(fb_data)) {
    fb_data$chl <- ifelse(
      !is.na(fb_data[["88063"]]) & fb_data[["88063"]] == 1,
      fb_data[["8063"]], NA_real_
    )
  } else {
    fb_data$chl <- NA_real_
  }

  fb_data
}

#' Create wide-format summary for a region
#'
#' @param station_summary Aggregated station data from
#'   \code{aggregate_station_data()}.
#' @param coast "EAST" for Baltic Sea or "WEST" for West Coast.
#' @return A wide-format data.frame with scientific names as rows and
#'   station-date as columns.
#' @export
create_wide_summary <- function(station_summary, coast) {
  region_data <- station_summary[station_summary$COAST == coast, ]

  if (nrow(region_data) == 0) {
    return(data.frame(scientific_name = character(0)))
  }

  region_data$station_date <- paste(region_data$STATION_NAME_SHORT,
                                    region_data$visit_date, sep = "_")

  # Combine name + sflag into the display name used as row identifier
  sflag <- if ("sflag" %in% names(region_data)) region_data$sflag else ""
  sflag[is.na(sflag)] <- ""
  region_data$scientific_name <- trimws(paste(region_data$name, sflag))

  # Normally there is one row per taxon and station visit. Two cases give
  # several rows for one cell of the table, which are combined here rather
  # than left to break the plots: classes reported under the same display
  # name are summed within a visit, and visits sharing a column (a station
  # visited twice on the same date, more than 12 hours apart) are averaged.
  visit <- if ("visit_id" %in% names(region_data)) {
    region_data$visit_id
  } else {
    region_data$station_date
  }
  per_visit <- combine_rows(
    region_data$biovolume_mm3_per_liter,
    keys = data.frame(scientific_name = region_data$scientific_name,
                      visit = visit,
                      station_date = region_data$station_date,
                      stringsAsFactors = FALSE),
    fun = sum
  )
  cells <- combine_rows(
    per_visit$value,
    keys = per_visit[, c("scientific_name", "station_date")],
    fun = mean
  )

  # Columns ordered by date then station
  visits <- unique(region_data[, c("station_date", "visit_date",
                                   "STATION_NAME_SHORT")])
  visits <- visits[!duplicated(visits$station_date), ]
  visits <- visits[order(visits$visit_date, visits$STATION_NAME_SHORT), ]
  taxa <- unique(region_data$scientific_name)

  values <- matrix(NA_real_, nrow = length(taxa), ncol = nrow(visits),
                   dimnames = list(NULL, visits$station_date))
  values[cbind(match(cells$scientific_name, taxa),
               match(cells$station_date, visits$station_date))] <- cells$value

  data.frame(scientific_name = taxa, values, check.names = FALSE,
             stringsAsFactors = FALSE)
}

#' Combine the values of rows that share a key
#'
#' @param values Numeric vector.
#' @param keys Data.frame of key columns, one row per value.
#' @param fun Function combining the non-missing values of a key (e.g.
#'   \code{sum} or \code{mean}).
#' @return The distinct rows of \code{keys}, in order of first appearance,
#'   with a \code{value} column; \code{NA} for keys without any
#'   non-missing value.
#' @keywords internal
combine_rows <- function(values, keys, fun) {
  id <- match(do.call(paste, c(keys, sep = "\r")),
              unique(do.call(paste, c(keys, sep = "\r"))))
  combined <- vapply(split(values, id), function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) NA_real_ else fun(x)
  }, numeric(1))

  result <- keys[!duplicated(id), , drop = FALSE]
  result$value <- unname(combined)
  rownames(result) <- NULL
  result
}

#' Compute the percentage of unclassified images per station visit
#'
#' @param classifications Classification data.frame with \code{sample_name}
#'   and \code{class_name}.
#' @param matched_metadata Metadata with \code{pid}, \code{STATION_NAME},
#'   \code{sample_time} matched to stations.
#' @return A named list mapping visit_id to the percentage (0-100) of
#'   unclassified images at that visit.
#' @export
compute_unclassified_fractions <- function(classifications, matched_metadata) {
  # Join classifications with metadata to get station visits
  merged <- merge(
    classifications[, c("sample_name", "class_name")],
    matched_metadata[, c("pid", "STATION_NAME", "sample_time")],
    by.x = "sample_name", by.y = "pid"
  )
  if (nrow(merged) == 0) return(list())

  # Use the same per-sample visit numbering as aggregate_station_data():
  # both must derive visits from the full metadata so the visit_ids line up
  # (see the comment there).
  visits <- assign_station_visits(
    matched_metadata[, c("pid", "STATION_NAME", "sample_time")]
  )
  merged <- merge(merged, visits[, c("pid", "visit_id")],
                  by.x = "sample_name", by.y = "pid", all.x = TRUE)
  merged <- merged[!is.na(merged$visit_id), , drop = FALSE]
  if (nrow(merged) == 0) return(list())

  # Count total and unclassified per visit
  visit_totals <- stats::aggregate(
    class_name ~ visit_id, data = merged, FUN = length
  )
  names(visit_totals)[2] <- "total"

  unclass_rows <- merged[merged$class_name == "unclassified", ]
  if (nrow(unclass_rows) > 0) {
    unclass_counts <- stats::aggregate(
      class_name ~ visit_id, data = unclass_rows, FUN = length
    )
    names(unclass_counts)[2] <- "n_unclassified"
    counts <- merge(visit_totals, unclass_counts, by = "visit_id", all.x = TRUE)
  } else {
    counts <- visit_totals
    counts$n_unclassified <- 0L
  }
  counts$n_unclassified[is.na(counts$n_unclassified)] <- 0
  counts$pct <- counts$n_unclassified / counts$total * 100

  stats::setNames(as.list(counts$pct), counts$visit_id)
}
