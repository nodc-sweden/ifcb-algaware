# ---- parse_image_ids ----

test_that("parse_image_ids splits a single image ID correctly", {
  result <- parse_image_ids("D20221023T000155_IFCB134_00042")
  expect_equal(nrow(result), 1L)
  expect_equal(result$sample_name, "D20221023T000155_IFCB134")
  expect_equal(result$roi_number, 42L)
})

test_that("parse_image_ids handles multiple IDs", {
  ids <- c("D20221023T000155_IFCB134_00001",
           "D20221023T000155_IFCB134_00099")
  result <- parse_image_ids(ids)
  expect_equal(nrow(result), 2L)
  expect_equal(result$roi_number, c(1L, 99L))
  expect_true(all(result$sample_name == "D20221023T000155_IFCB134"))
})

test_that("parse_image_ids returns integer roi_number", {
  result <- parse_image_ids("D20221023T000155_IFCB134_00007")
  expect_type(result$roi_number, "integer")
})

# ---- get_region_context ----

make_rv <- function(region = "EAST",
                    baltic  = c("samp1", "samp2"),
                    west    = c("samp3"),
                    classes = c("ClassA", "ClassB", "ClassA"),
                    samples = c("samp1", "samp2", "samp3"),
                    idx     = 1L) {
  rv <- list(
    current_region    = region,
    baltic_samples    = baltic,
    westcoast_samples = west,
    current_class_idx = idx,
    classifications   = data.frame(
      class_name  = classes,
      sample_name = samples,
      stringsAsFactors = FALSE
    )
  )
  rv
}

test_that("get_region_context returns EAST region samples", {
  rv <- make_rv(region = "EAST")
  ctx <- get_region_context(rv)
  expect_equal(ctx$region_samples, c("samp1", "samp2"))
})

test_that("get_region_context returns WEST region samples", {
  rv <- make_rv(region = "WEST")
  ctx <- get_region_context(rv)
  expect_equal(ctx$region_samples, "samp3")
})

test_that("get_region_context returns sorted unique classes for region", {
  # ClassC is on samp3 (WEST), so only ClassA and ClassB should appear for EAST
  rv <- make_rv(region = "EAST",
                classes = c("ClassB", "ClassA", "ClassC"),
                samples = c("samp1", "samp2", "samp3"))
  ctx <- get_region_context(rv)
  expect_equal(ctx$classes, c("ClassA", "ClassB"))
})

test_that("get_region_context sets current_class from idx", {
  rv <- make_rv(region = "EAST",
                classes = c("ClassA", "ClassB"),
                samples = c("samp1", "samp2"),
                idx = 2L)
  ctx <- get_region_context(rv)
  expect_equal(ctx$current_class, "ClassB")
})

test_that("get_region_context clamps idx to number of classes", {
  rv <- make_rv(region = "EAST",
                classes = c("ClassA"),
                samples = c("samp1"),
                idx = 99L)
  ctx <- get_region_context(rv)
  expect_equal(ctx$idx, 1L)
  expect_equal(ctx$current_class, "ClassA")
})

test_that("get_region_context returns NULL current_class when no classes", {
  rv <- make_rv(region = "EAST",
                classes = character(0),
                samples = character(0),
                baltic  = "samp1",
                idx     = 1L)
  ctx <- get_region_context(rv)
  expect_null(ctx$current_class)
})

# Validation state with class A adjusted to 0.7 (ROI 2 unclassified by it)
make_import_rv <- function(trained = c(A = 0.5, B = 0.5)) {
  original <- data.frame(
    sample_name = c("S1", "S1", "S1"),
    roi_number = 1:3,
    class_name = c("A", "A", "B"),
    class_auto = c("A", "A", "B"),
    score = c(0.9, 0.6, 0.8),
    stringsAsFactors = FALSE
  )
  adjusted <- apply_thresholds(original, c(A = 0.7))
  shiny::reactiveValues(
    data_loaded = TRUE,
    classifications_original = original,
    classifications_all = adjusted,
    classifications = adjusted,
    corrections = data.frame(sample_name = character(0),
                             roi_number = integer(0),
                             original_class = character(0),
                             new_class = character(0),
                             stringsAsFactors = FALSE),
    custom_classes = NULL,
    class_list = c("A", "B"),
    taxa_lookup = NULL,
    thresholds_trained = trained,
    threshold_adjustments = c(A = 0.7),
    matched_metadata_all = data.frame(pid = "S1", stringsAsFactors = FALSE),
    excluded_samples = character(0),
    current_region = "EAST",
    baltic_samples = "S1",
    westcoast_samples = character(0),
    current_class_idx = 1L,
    selected_images = character(0),
    summaries_stale = FALSE
  )
}

import_correction <- data.frame(sample_name = "S1", roi_number = 3L,
                                original_class = "B", new_class = "A",
                                stringsAsFactors = FALSE)

run_import <- function(rv, export) {
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(export, csv, row.names = FALSE)
  config <- list(local_storage_path = "", annotator = "test", db_folder = "")
  shiny::testServer(mod_validation_server,
                    args = list(rv = rv, config = config), {
    session$setInputs(import_corrections_file = list(datapath = csv,
                                                     name = "c.csv"))
    session$setInputs(confirm_import_corrections = 1)
  })
}

test_that("importing a file restores its threshold adjustments", {
  rv <- make_import_rv()
  thresholds <- data.frame(class_name = "B", trained = 0.5, adjusted = 0.85,
                           n_moved = 1L, stringsAsFactors = FALSE)
  run_import(rv, build_corrections_export(import_correction, NULL,
                                          thresholds))
  shiny::isolate({
    # The file's thresholds replace the session's: A back to trained (ROI 2
    # returns), B raised (ROI 3 would drop) but ROI 3 is manually corrected
    expect_equal(rv$threshold_adjustments, c(B = 0.85))
    expect_equal(rv$classifications_all$class_name, c("A", "A", "A"))
    expect_equal(nrow(rv$corrections), 1L)
    expect_named(rv$corrections, c("sample_name", "roi_number",
                                   "original_class", "new_class"))
  })
})

test_that("importing a file without thresholds resets them to trained", {
  rv <- make_import_rv()
  run_import(rv, import_correction)
  shiny::isolate({
    expect_length(rv$threshold_adjustments, 0)
    expect_equal(rv$classifications$class_name, c("A", "A", "A"))
  })
})

test_that("imported thresholds for another classifier are skipped", {
  rv <- make_import_rv(trained = c(A = 0.5, B = 0.3))
  thresholds <- data.frame(class_name = "B", trained = 0.5, adjusted = 0.85,
                           n_moved = 1L, stringsAsFactors = FALSE)
  run_import(rv, build_corrections_export(import_correction, NULL,
                                          thresholds))
  shiny::isolate(expect_length(rv$threshold_adjustments, 0))
})

test_that("importing a thresholds-only file restores the thresholds", {
  # Crash recovery for a session where only thresholds were adjusted: the
  # all-NA correction columns read back as logical
  rv <- make_import_rv()
  thresholds <- data.frame(class_name = "B", trained = 0.5, adjusted = 0.85,
                           n_moved = 1L, stringsAsFactors = FALSE)
  run_import(rv, build_corrections_export(import_correction[0, ], NULL,
                                          thresholds))
  shiny::isolate({
    expect_equal(rv$threshold_adjustments, c(B = 0.85))
    expect_equal(nrow(rv$corrections), 0L)
    expect_equal(rv$classifications_all$class_name,
                 c("A", "A", "unclassified"))
  })
})

test_that("a file with threshold rows but no threshold columns is rejected", {
  # e.g. a hand-edited export: must be refused, not end the session.
  # testServer() reports an error in an observer as a warning.
  rv <- make_import_rv()
  export <- build_corrections_export(
    import_correction, NULL,
    data.frame(class_name = "B", trained = 0.5, adjusted = 0.85,
               n_moved = 1L, stringsAsFactors = FALSE)
  )
  export <- export[, !startsWith(names(export), "threshold_")]
  expect_no_warning(run_import(rv, export))
  shiny::isolate({
    expect_equal(rv$threshold_adjustments, c(A = 0.7))
    expect_equal(nrow(rv$corrections), 0L)
    expect_equal(rv$classifications_all$class_name,
                 c("A", "unclassified", "B"))
  })
})

test_that("parse_image_ids handles empty input and many IDs", {
  empty <- algaware:::parse_image_ids(character(0))
  expect_equal(nrow(empty), 0)
  expect_named(empty, c("sample_name", "roi_number"))

  ids <- paste0("D20221023T000155_IFCB134_", 1:500)
  parsed <- algaware:::parse_image_ids(ids)
  expect_equal(parsed$roi_number, 1:500)
  expect_equal(unique(parsed$sample_name), "D20221023T000155_IFCB134")
})

test_that("summarize_corrections counts relabels and unclassifications", {
  corrections <- data.frame(
    sample_name = "S1", roi_number = 1:6,
    original_class = c("A", "A", "A", "B", "B", "C"),
    new_class = c("B", "B", "unclassified", "unclassified", "unclassified",
                  "A"),
    stringsAsFactors = FALSE
  )

  result <- summarize_corrections(corrections)

  expect_setequal(result$relabeled, c("2x A -> B", "1x C -> A"))
  expect_setequal(result$unclassified, c("1x A", "2x B"))
})

test_that("summarize_corrections is empty without corrections", {
  none <- list(relabeled = character(0), unclassified = character(0))

  expect_equal(summarize_corrections(NULL), none)
  expect_equal(summarize_corrections(import_correction[0, ]), none)
})

test_that("importing corrections drops rows for images of other datasets", {
  rv <- make_import_rv()
  other_cruise <- data.frame(sample_name = "S9", roi_number = 1L,
                             original_class = "A", new_class = "B",
                             stringsAsFactors = FALSE)
  run_import(rv, rbind(import_correction, other_cruise))
  shiny::isolate({
    expect_equal(rv$corrections$sample_name, "S1")
    expect_equal(nrow(rv$corrections), 1L)
  })
})

test_that("a custom class without a scientific name survives export and import", {
  rv <- make_import_rv()
  config <- list(local_storage_path = "", annotator = "test", db_folder = "")
  shiny::testServer(mod_validation_server,
                    args = list(rv = rv, config = config), {
    session$setInputs(custom_clean_name = "Mystery_cell", custom_sci_name = "",
                      custom_sflag = "", custom_aphia_id = NA,
                      custom_hab = TRUE, custom_italic = FALSE,
                      custom_is_diatom = TRUE)
    session$setInputs(confirm_custom_class = 1)
  })
  custom <- shiny::isolate(rv$custom_classes)
  expect_equal(custom$name, "Mystery_cell")

  corrections <- data.frame(sample_name = "S1", roi_number = 3L,
                            original_class = "B", new_class = "Mystery_cell",
                            stringsAsFactors = FALSE)
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(build_corrections_export(corrections, custom), csv,
                   row.names = FALSE)
  imported <- utils::read.csv(csv, stringsAsFactors = FALSE)

  restored <- custom_classes_from_corrections(imported, c("A", "B"))
  expect_equal(restored$clean_names, "Mystery_cell")
  expect_true(restored$HAB)
  expect_true(restored$is_diatom)
})
