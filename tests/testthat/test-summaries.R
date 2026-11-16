summary_metadata <- function() {
  data.frame(
    pid = c("S1", "S2", "S3"),
    STATION_NAME = c("ANHOLT E", "ANHOLT E", "BY5"),
    sample_time = as.POSIXct(c("2022-01-01 10:00", "2022-01-01 10:25",
                               "2022-01-03 08:00"), tz = "UTC"),
    stringsAsFactors = FALSE
  )
}

test_that("summarize_ferrybox_chl averages chlorophyll per station", {
  metadata <- summary_metadata()
  ferrybox <- data.frame(timestamp = metadata$sample_time,
                         chl = c(2, 4, NA))

  result <- summarize_ferrybox_chl(metadata, ferrybox)

  expect_equal(result$chl_mean[result$STATION_NAME == "ANHOLT E"], 3)
  expect_true(is.na(result$chl_mean[result$STATION_NAME == "BY5"]))
})

test_that("summarize_ferrybox_chl returns NULL without usable chlorophyll", {
  metadata <- summary_metadata()

  expect_null(summarize_ferrybox_chl(metadata, NULL))
  expect_null(summarize_ferrybox_chl(NULL, data.frame()))
  expect_null(summarize_ferrybox_chl(
    metadata, data.frame(timestamp = metadata$sample_time[0],
                         chl = numeric(0))
  ))
  expect_null(summarize_ferrybox_chl(
    metadata, data.frame(timestamp = metadata$sample_time)
  ))
  expect_null(summarize_ferrybox_chl(
    metadata, data.frame(timestamp = metadata$sample_time, chl = NA_real_)
  ))
})

test_that("summarize_ferrybox_chl counts a repeated timestamp once", {
  metadata <- summary_metadata()
  ferrybox <- data.frame(
    timestamp = metadata$sample_time[c(1, 1, 2)], chl = c(2, 2, 8)
  )

  result <- summarize_ferrybox_chl(metadata, ferrybox)

  expect_equal(result$chl_mean[result$STATION_NAME == "ANHOLT E"], 5)
})

# A minimal session state with a biovolume cache, so the summaries are
# computed in memory like in the app.
summary_state <- function() {
  metadata <- data.frame(
    pid = c("D20220101T100000_IFCB134", "D20220103T080000_IFCB134"),
    STATION_NAME = c("ANHOLT E", "BY5 BORNHOLMSDJ"),
    STATION_NAME_SHORT = c("Anholt E", "BY5"),
    COAST = c("WEST", "EAST"),
    sample_time = as.POSIXct(c("2022-01-01 10:00", "2022-01-03 08:00"),
                             tz = "UTC"),
    stringsAsFactors = FALSE
  )
  classifications <- data.frame(
    sample_name = rep(metadata$pid, each = 2),
    roi_number = c(1L, 2L, 1L, 2L),
    class_name = c("Skeletonema_marinoi", "detritus",
                   "Skeletonema_marinoi", "Nodularia_spumigena"),
    stringsAsFactors = FALSE
  )
  rv <- new.env()
  rv$matched_metadata <- metadata
  rv$classifications <- classifications
  rv$taxa_lookup <- data.frame(
    clean_names = c("Skeletonema_marinoi", "Nodularia_spumigena", "detritus"),
    name = c("Skeletonema marinoi", "Nodularia spumigena", ""),
    sflag = "", AphiaID = c(1L, 2L, NA), HAB = c(FALSE, TRUE, FALSE),
    italic = TRUE, is_diatom = c(TRUE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
  rv$custom_classes <- NULL
  rv$ferrybox_data <- data.frame(timestamp = metadata$sample_time,
                                 chl = c(1.5, 2.5))
  rv$biovolume_cache <- list(
    roi_biovolumes = data.frame(
      sample = classifications$sample_name,
      roi_number = classifications$roi_number,
      biovolume_px = c(1000, 500, 2000, 4000), stringsAsFactors = FALSE
    ),
    sample_volumes = data.frame(sample = metadata$pid, ml_analyzed = c(5, 5),
                                stringsAsFactors = FALSE)
  )
  rv$diatom_status <- NULL
  rv$summaries_stale <- TRUE
  rv
}

summary_config <- function() {
  list(non_biological_classes = "detritus", pixels_per_micron = 2.77,
       local_storage_path = tempdir())
}

local_station_register <- function(env = parent.frame()) {
  local_mocked_bindings(
    load_shark_stations = function(verbose = FALSE) {
      data.frame(
        STATION_NAME = c("ANHOLT E", "BY5 BORNHOLMSDJ"),
        LATITUDE_WGS84_SWEREF99_DD = c(56.67, 55.25),
        LONGITUDE_WGS84_SWEREF99_DD = c(12.12, 15.98),
        stringsAsFactors = FALSE
      )
    },
    .env = env
  )
}

test_that("compute_station_summaries builds summaries from the session state", {
  local_station_register()

  result <- compute_station_summaries(summary_state(), summary_config())

  expect_named(result, c("station_summary", "baltic_wide", "westcoast_wide",
                         "ferrybox_chl"))
  # Non-biological classes are left out
  expect_setequal(result$station_summary$name,
                  c("Skeletonema marinoi", "Nodularia spumigena"))
  expect_equal(result$westcoast_wide$scientific_name, "Skeletonema marinoi")
  expect_setequal(result$baltic_wide$scientific_name,
                  c("Skeletonema marinoi", "Nodularia spumigena"))
  expect_equal(
    unique(result$station_summary$chl_mean[
      result$station_summary$STATION_NAME == "ANHOLT E"]),
    1.5
  )
})

test_that("compute_station_summaries follows corrected classifications", {
  local_station_register()
  rv <- summary_state()
  rv$classifications$class_name[rv$classifications$class_name ==
                                  "Nodularia_spumigena"] <- "unclassified"

  result <- compute_station_summaries(rv, summary_config())

  expect_false("Nodularia spumigena" %in% result$station_summary$name)
  expect_true("unclassified" %in% result$station_summary$name)
})

test_that("compute_station_summaries is empty without active samples", {
  rv <- summary_state()
  rv$matched_metadata <- rv$matched_metadata[0, ]

  result <- compute_station_summaries(rv, summary_config())

  expect_equal(result, empty_station_summaries())
  expect_null(result$station_summary)
  expect_equal(nrow(result$baltic_wide), 0)
})

test_that("refresh_station_summaries stores the summaries and clears the flag", {
  local_station_register()
  rv <- summary_state()

  returned <- refresh_station_summaries(rv, summary_config())

  expect_false(rv$summaries_stale)
  expect_identical(rv$station_summary, returned$station_summary)
  expect_identical(rv$baltic_wide, returned$baltic_wide)
  expect_identical(rv$westcoast_wide, returned$westcoast_wide)
  expect_identical(rv$ferrybox_chl, returned$ferrybox_chl)
})

test_that("refresh_station_summaries leaves the flag set when it fails", {
  local_mocked_bindings(
    recompute_biovolume_data = function(...) stop("feature file missing")
  )
  rv <- summary_state()
  rv$summaries_stale <- FALSE
  rv$station_summary <- "previous"

  expect_error(refresh_station_summaries(rv, summary_config()),
               "feature file missing")
  expect_true(rv$summaries_stale)
  expect_equal(rv$station_summary, "previous")
})

test_that("refresh_station_summaries clears summaries when all samples are excluded", {
  rv <- summary_state()
  rv$station_summary <- "previous"
  rv$classifications <- rv$classifications[0, ]

  refresh_station_summaries(rv, summary_config())

  expect_null(rv$station_summary)
  expect_false(rv$summaries_stale)
})
