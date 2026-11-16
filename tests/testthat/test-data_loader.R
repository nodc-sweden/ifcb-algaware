test_that("build_cruise_info formats correctly", {
  times <- as.POSIXct(c("2024-03-10 08:00:00", "2024-03-11 10:00:00",
                         "2024-03-12 12:00:00"), tz = "UTC")
  result <- algaware:::build_cruise_info(times)
  expect_type(result, "character")
  expect_true(grepl("RV Svea", result))
  expect_true(grepl("March", result))
  expect_true(grepl("2024-03-10", result))
  expect_true(grepl("2024-03-12", result))
})

test_that("sanitize_error_msg strips prefix", {
  result <- algaware:::sanitize_error_msg("Error in foo(): something went wrong")
  expect_equal(result, "something went wrong")
})

test_that("sanitize_error_msg handles message without colon-space", {
  result <- algaware:::sanitize_error_msg("simple error")
  expect_equal(result, "simple error")
})

test_that("validate_sample_ids accepts valid IDs", {
  ids <- c("D20221023T000155_IFCB134", "D20240315T120000_IFCB999")
  expect_invisible(algaware:::validate_sample_ids(ids))
})

test_that("validate_sample_ids rejects invalid IDs", {
  expect_error(
    algaware:::validate_sample_ids(c("D20221023T000155_IFCB134", "../evil")),
    "Invalid IFCB sample IDs"
  )
})

test_that("validate_sample_ids handles empty input", {
  expect_invisible(algaware:::validate_sample_ids(character(0)))
})

test_that("resolve_classes auto-generates from taxa and classifications", {
  config <- list(db_folder = "")
  taxa <- data.frame(clean_names = c("diatom", "dino"),
                     stringsAsFactors = FALSE)
  classif <- data.frame(class_name = c("diatom", "cocco"),
                        stringsAsFactors = FALSE)
  result <- algaware:::resolve_classes(config, taxa, classif)
  expect_true(result$auto_generated)
  expect_true("unclassified" %in% result$class_list)
  expect_true("diatom" %in% result$class_list)
  expect_true("cocco" %in% result$class_list)
  expect_true("dino" %in% result$class_list)
})

test_that("compute_visit_dates picks most common date", {
  all_data <- data.frame(
    visit_id = rep("stn_visit1", 3),
    STATION_NAME = rep("STN1", 3),
    sample_date = as.Date(c("2024-03-10", "2024-03-10", "2024-03-11")),
    stringsAsFactors = FALSE
  )
  result <- algaware:::compute_visit_dates(all_data)
  expect_equal(nrow(result), 1)
  expect_equal(as.Date(result$visit_date), as.Date("2024-03-10"))
})

test_that("compute_per_liter guards against zero volume", {
  agg <- data.frame(
    total_counts = c(100, 200),
    total_biovolume_mm3 = c(0.5, 1.0),
    total_carbon_ug = c(10, 20),
    total_ml_analyzed = c(5.0, 0.0),
    stringsAsFactors = FALSE
  )
  result <- algaware:::compute_per_liter(agg)
  expect_equal(result$counts_per_liter[1], 100 / (5.0 / 1000))
  expect_true(is.na(result$counts_per_liter[2]))
})

test_that("compute_presence_categories assigns correct categories", {
  agg <- data.frame(
    visit_id = rep("v1", 3),
    STATION_NAME = rep("S1", 3),
    counts_per_liter = c(600, 300, 100),
    stringsAsFactors = FALSE
  )
  result <- algaware:::compute_presence_categories(agg)
  # 600/1000 = 60% -> 5, 300/1000 = 30% -> 4, 100/1000 = 10% -> 4
  expect_equal(result$Presence_cat[1], 5L)
  expect_equal(result$Presence_cat[2], 4L)
  expect_equal(result$Presence_cat[3], 4L)
})

test_that("sanitize_error_msg keeps context after inner colons", {
  # Regression: the greedy pattern stripped everything up to the LAST
  # colon, reducing the only error surface in the app to fragments like
  # "'404 Not Found'" with the URL and failing operation gone.
  msg <- "cannot open URL 'https://x.se/a': HTTP status was '404 Not Found'"
  expect_equal(algaware:::sanitize_error_msg(msg), msg)

  prefixed <- paste0("Error in download(): ", msg)
  expect_equal(algaware:::sanitize_error_msg(prefixed), msg)
})

test_that("download_all_data copies H5 files into a per-source folder", {
  copied_to <- NULL
  local_mocked_bindings(
    download_raw_data = function(...) invisible(NULL),
    download_features = function(...) invisible(NULL),
    copy_classification_files = function(classification_path, sample_ids,
                                         dest_dir, ...) {
      copied_to <<- dest_dir
      invisible(character(0))
    }
  )
  config <- list(dashboard_url = "https://example.org/", dashboard_dataset = "",
                 classification_path = "Z:/ifcb/V7")

  dirs <- download_all_data(config, "D20220101T000000_IFCB134", "store")

  expect_equal(dirs$class_dir,
               classification_cache_dir("store", "Z:/ifcb/V7"))
  expect_equal(copied_to, dirs$class_dir)
})

test_that("download_all_data reports each step", {
  local_mocked_bindings(
    download_raw_data = function(dashboard_url, sample_ids, dest_dir,
                                 progress_callback = NULL) {
      progress_callback(0, 2, "Downloading raw data...")
    },
    download_features = function(dashboard_url, sample_ids, dest_dir,
                                 progress_callback = NULL) {
      progress_callback(0, 2, "Downloading features...")
    },
    copy_classification_files = function(classification_path, sample_ids,
                                         dest_dir, progress_callback = NULL) {
      progress_callback(0, 2, "Copying 2 classification files...")
    }
  )
  config <- list(dashboard_url = "https://example.org/", dashboard_dataset = "",
                 classification_path = "Z:/ifcb/V7")
  steps <- character(0)

  download_all_data(config, "D20220101T000000_IFCB134", "store",
                    progress = function(detail) steps <<- c(steps, detail))

  expect_equal(steps, c("Downloading raw data...", "Downloading features...",
                        "Copying 2 classification files..."))
  # Without a progress function the steps still run
  expect_no_error(download_all_data(config, "D20220101T000000_IFCB134",
                                    "store"))
})

test_that("merge_ferrybox_data adds chlorophyll to the station summary", {
  matched <- data.frame(
    pid = c("S1", "S2"), STATION_NAME = c("ANHOLT E", "BY5"),
    sample_time = as.POSIXct(c("2022-01-01 10:00", "2022-01-03 08:00"),
                             tz = "UTC"),
    stringsAsFactors = FALSE
  )
  local_mocked_bindings(
    collect_ferrybox_data = function(sample_times, ferrybox_path) {
      data.frame(timestamp = sample_times, chl = c(2, NA))
    }
  )
  station_summary <- data.frame(STATION_NAME = c("ANHOLT E", "BY5"),
                                name = "Taxon", stringsAsFactors = FALSE)

  result <- merge_ferrybox_data(list(ferrybox_path = "fb"), matched,
                                station_summary)

  expect_equal(
    result$station_summary$chl_mean[
      result$station_summary$STATION_NAME == "ANHOLT E"], 2
  )
  expect_equal(result$notes, character(0))
  expect_equal(nrow(result$ferrybox_data), 2)
})

test_that("merge_ferrybox_data turns ferrybox problems into notes", {
  matched <- data.frame(
    pid = "S1", STATION_NAME = "ANHOLT E",
    sample_time = as.POSIXct("2022-01-01 10:00", tz = "UTC"),
    stringsAsFactors = FALSE
  )
  local_mocked_bindings(
    collect_ferrybox_data = function(sample_times, ferrybox_path) {
      warning("FerryBox data could not be read: no files", call. = FALSE)
      data.frame(timestamp = sample_times[0], chl = numeric(0))
    }
  )
  station_summary <- data.frame(STATION_NAME = "ANHOLT E", name = "Taxon",
                                stringsAsFactors = FALSE)

  expect_no_warning(
    result <- merge_ferrybox_data(list(ferrybox_path = "fb"), matched,
                                  station_summary)
  )

  expect_equal(result$notes, "FerryBox data could not be read: no files")
  expect_identical(result$station_summary, station_summary)
  expect_null(result$chl_summary)
})

test_that("no_classifications_message describes what was looked for", {
  src <- withr::local_tempdir()
  dir.create(file.path(src, "class2022_v3"))
  class_dir <- withr::local_tempdir()
  writeBin(raw(1), file.path(class_dir, "D20220101T000000_IFCB134_class.h5"))

  msg <- no_classifications_message(
    src, class_dir,
    c("D20220101T000000_IFCB134", "D20220102T000000_IFCB134")
  )

  expect_match(msg, "No classifications found.", fixed = TRUE)
  expect_match(msg, "Source year folders (classYYYY*): 1", fixed = TRUE)
  expect_match(msg, "Local copied *_class*.h5 files: 1", fixed = TRUE)
  expect_match(msg, "Requested sample IDs: 2", fixed = TRUE)
  expect_match(msg, "Requested IDs found locally: 1", fixed = TRUE)
  expect_match(msg, "missing locally: D20220102T000000_IFCB134", fixed = TRUE)
  expect_match(msg, "class2022_v3/D20220102T000000_IFCB134_class.h5",
               fixed = TRUE)
})

test_that("no_classifications_message reports an unreadable source path", {
  msg <- no_classifications_message(
    "/nonexistent/classified", withr::local_tempdir(), character(0)
  )

  expect_match(msg, "path missing/unreadable", fixed = TRUE)
  expect_no_match(msg, "Example expected sample ID")
})

test_that("commit_loaded_data stores a loaded cruise and resets session state", {
  matched <- data.frame(
    pid = c("S1", "S2"), STATION_NAME = c("ANHOLT E", "BY5"),
    COAST = c("WEST", "EAST"),
    sample_time = as.POSIXct(c("2022-01-01 10:00", "2022-01-03 08:00"),
                             tz = "UTC"),
    stringsAsFactors = FALSE
  )
  classifications <- data.frame(sample_name = c("S1", "S2"),
                                roi_number = 1:2, class_name = c("A", "B"),
                                stringsAsFactors = FALSE)
  taxa_lookup <- data.frame(clean_names = c("A", "B"), name = c("A a", "B b"),
                            stringsAsFactors = FALSE)
  rv <- new.env()
  # Left over from the previous cruise
  rv$corrections <- data.frame(sample_name = "old", roi_number = 1L,
                               original_class = "A", new_class = "B",
                               stringsAsFactors = FALSE)
  rv$excluded_samples <- "old"
  rv$frontpage_baltic_mosaic <- "mosaic"
  rv$microscopy_loaded <- "microscopy"
  rv$summaries_stale <- TRUE
  rv$current_class_idx <- 7L
  rv$load_count <- 1L

  commit_loaded_data(rv, list(
    matched = matched,
    proc = list(classifications_raw = classifications,
                classifications = classifications, taxa_lookup = taxa_lookup,
                classifier_name = "Model-V7",
                thresholds_trained = c(A = 0.5, B = 0.6),
                biovolume_cache = list(), diatom_status = NULL),
    image_counts = data.frame(pid = c("S1", "S2", "S3")),
    ferrybox = list(station_summary = data.frame(STATION_NAME = "ANHOLT E"),
                    chl_summary = NULL,
                    ferrybox_data = data.frame(chl = numeric(0))),
    baltic_wide = data.frame(scientific_name = "B b"),
    westcoast_wide = data.frame(scientific_name = "A a"),
    class_list = c("A", "B", "unclassified")
  ))

  expect_true(rv$data_loaded)
  expect_identical(rv$matched_metadata, matched)
  expect_identical(rv$classifications_original, classifications)
  expect_equal(rv$baltic_samples, "S2")
  expect_equal(rv$westcoast_samples, "S1")
  expect_equal(rv$classifier_name, "Model-V7")
  expect_equal(rv$thresholds_trained, c(A = 0.5, B = 0.6))
  expect_equal(nrow(rv$image_counts), 3)
  expect_equal(rv$class_list, c("A", "B", "unclassified"))
  expect_true("A" %in% rv$relabel_choices$all)
  expect_match(rv$cruise_info, "RV Svea January cruise")
  # Session state of the previous cruise is gone
  expect_equal(nrow(rv$corrections), 0)
  expect_equal(rv$excluded_samples, character(0))
  expect_null(rv$frontpage_baltic_mosaic)
  expect_null(rv$microscopy_loaded)
  expect_false(rv$summaries_stale)
  expect_equal(rv$current_class_idx, 1L)
  expect_equal(rv$load_count, 2L)
})
