test_that("build_readiness_items has four entries", {
  items <- build_readiness_items(TRUE, FALSE, NULL, NULL)
  expect_length(items, 4L)
})

test_that("build_readiness_items marks data_loaded correctly", {
  items_yes <- build_readiness_items(TRUE,  FALSE, NULL, NULL)
  items_no  <- build_readiness_items(FALSE, FALSE, NULL, NULL)
  expect_true(items_yes[[1]]$ok)
  expect_false(items_no[[1]]$ok)
})

test_that("build_readiness_items marks ctd_loaded correctly", {
  items <- build_readiness_items(TRUE, TRUE, NULL, NULL)
  expect_true(items[[2]]$ok)
})

test_that("build_readiness_items marks mosaics by NULL check", {
  fake_mosaic <- list(width = 1800)
  items <- build_readiness_items(TRUE, FALSE, fake_mosaic, NULL)
  expect_true(items[[3]]$ok)
  expect_false(items[[4]]$ok)
})

test_that("build_readiness_items treats NA data_loaded as FALSE", {
  items <- build_readiness_items(NA, FALSE, NULL, NULL)
  expect_false(items[[1]]$ok)
})

test_that("build_readiness_items labels are non-empty strings", {
  items <- build_readiness_items(FALSE, FALSE, NULL, NULL)
  labels <- vapply(items, function(x) x$label, "")
  expect_true(all(nzchar(labels)))
})

# --- Make Report ---

report_test_rv <- function() {
  metadata <- data.frame(
    pid = "S1", STATION_NAME = "ANHOLT E", STATION_NAME_SHORT = "Anholt E",
    COAST = "WEST",
    sample_time = as.POSIXct("2022-01-01 10:00", tz = "UTC"),
    stringsAsFactors = FALSE
  )
  shiny::reactiveValues(
    data_loaded = TRUE,
    summaries_stale = TRUE,
    station_summary = data.frame(name = "Before corrections",
                                 stringsAsFactors = FALSE),
    matched_metadata = metadata,
    matched_metadata_all = metadata,
    classifications = data.frame(sample_name = "S1", roi_number = 1:2,
                                 class_name = c("A", "detritus"),
                                 stringsAsFactors = FALSE),
    taxa_lookup = data.frame(clean_names = "A", name = "After corrections",
                             stringsAsFactors = FALSE),
    custom_classes = NULL,
    corrections = data.frame(sample_name = character(0),
                             roi_number = integer(0),
                             original_class = character(0),
                             new_class = character(0),
                             stringsAsFactors = FALSE),
    threshold_adjustments = numeric(0),
    thresholds_trained = NULL,
    classifications_original = NULL,
    baltic_samples = character(0),
    westcoast_samples = "S1",
    cruise_info = "RV Svea January cruise, 2022-01-01 to 2022-01-01",
    ctd_loaded = FALSE
  )
}

report_test_config <- function() {
  list(non_biological_classes = "detritus", local_storage_path = tempdir(),
       include_class_mosaics = FALSE, pixels_per_micron = 2.77,
       annotator = "Tester", report_dnr = "", extra_stations = list())
}

test_that("Make Report reports the refreshed summaries, not the stale ones", {
  fresh <- data.frame(name = "After corrections", stringsAsFactors = FALSE)
  captured <- NULL
  local_mocked_bindings(
    refresh_station_summaries = function(rv, config) {
      rv$station_summary <- fresh
      rv$summaries_stale <- FALSE
      invisible(list(
        station_summary = fresh,
        baltic_wide = data.frame(scientific_name = character(0)),
        westcoast_wide = data.frame(scientific_name = "After corrections",
                                    `Anholt E_2022-01-01` = 1,
                                    check.names = FALSE)
      ))
    },
    generate_frontpage_mosaic = function(...) NULL,
    llm_available = function() FALSE,
    generate_report = function(output_path, station_summary, baltic_wide,
                               westcoast_wide, ..., phyto_groups = NULL,
                               total_bio_images = NULL) {
      captured <<- list(station_summary = station_summary,
                        phyto_groups = phyto_groups,
                        westcoast_wide = westcoast_wide,
                        total_bio_images = total_bio_images)
      writeLines("report", output_path)
      invisible(output_path)
    }
  )
  rv <- report_test_rv()
  # Like the app's group lookup: derived from the summaries in the state
  groups <- function() {
    data.frame(name = shiny::isolate(rv$station_summary$name),
               stringsAsFactors = FALSE)
  }

  shiny::testServer(
    mod_report_server,
    args = list(rv = rv, config = report_test_config(),
                phyto_groups_reactive = groups), {
      session$setInputs(report_number = "1", report_dnr = "")
      session$setInputs(make_report = 1)

      expect_equal(captured$station_summary$name, "After corrections")
      expect_equal(captured$phyto_groups$name, "After corrections")
      expect_equal(captured$westcoast_wide$scientific_name,
                   "After corrections")
      expect_equal(captured$total_bio_images, 1)
      expect_false(rv$summaries_stale)
      expect_true(file.exists(report_path()))
    }
  )
})

test_that("Make Report stops when no samples are included", {
  generated <- FALSE
  local_mocked_bindings(
    refresh_station_summaries = function(rv, config) {
      invisible(empty_station_summaries())
    },
    generate_report = function(...) generated <<- TRUE
  )

  shiny::testServer(
    mod_report_server,
    args = list(rv = report_test_rv(), config = report_test_config()), {
      session$setInputs(report_number = "1", report_dnr = "")
      session$setInputs(make_report = 1)

      expect_false(generated)
      expect_null(report_path())
    }
  )
})

test_that("has_validation_changes detects corrections and thresholds", {
  none <- data.frame(sample_name = character(0), stringsAsFactors = FALSE)
  one <- data.frame(sample_name = "S1", stringsAsFactors = FALSE)

  expect_false(has_validation_changes(none, numeric(0)))
  expect_false(has_validation_changes(NULL, NULL))
  expect_true(has_validation_changes(one, numeric(0)))
  expect_true(has_validation_changes(none, c(A = 0.8)))
})
