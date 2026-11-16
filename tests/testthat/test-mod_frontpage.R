test_that("frontpage_default_count follows the requested number of images", {
  expect_equal(frontpage_default_count(15, 40), 15L)
  expect_equal(frontpage_default_count(15, 6), 6L)
  expect_equal(frontpage_default_count(3.7, 40), 3L)
  expect_equal(frontpage_default_count(15, 0), 0L)
})

test_that("frontpage_default_count tolerates an empty or invalid field", {
  # numericInput gives NA while the field is being edited
  expect_equal(frontpage_default_count(NA, 40), 15L)
  expect_equal(frontpage_default_count(NA_integer_, 4), 4L)
  expect_equal(frontpage_default_count(NULL, 40), 15L)
  expect_equal(frontpage_default_count(0, 40), 15L)
  expect_equal(frontpage_default_count(-2, 40, default = 5L), 5L)
})

frontpage_test_rv <- function() {
  shiny::reactiveValues(
    data_loaded = TRUE,
    load_count = 1L,
    excluded_samples = character(0),
    classifications = data.frame(sample_name = "S1", roi_number = 1:3,
                                 class_name = "Sp_a",
                                 stringsAsFactors = FALSE),
    taxa_lookup = data.frame(clean_names = "Sp_a", name = "Species A",
                             sflag = "", stringsAsFactors = FALSE),
    custom_classes = NULL,
    baltic_samples = "S1",
    westcoast_samples = character(0),
    baltic_wide = data.frame(scientific_name = "Species A",
                             `ST_2022-01-01` = 1, check.names = FALSE),
    westcoast_wide = data.frame(scientific_name = character(0)),
    frontpage_baltic_mosaic = NULL,
    frontpage_westcoast_mosaic = NULL
  )
}

test_that("the picked front page images are reset with the loaded data", {
  img_dir <- withr::local_tempdir()
  img <- file.path(img_dir, "img.png")
  magick::image_write(magick::image_blank(40, 20, color = "white"), img)
  local_mocked_bindings(
    extract_random_taxon_image = function(taxon_name, ...) {
      list(path = img, taxon = taxon_name, sample_name = "S1",
           roi_number = 1L, n_available = 3L)
    }
  )
  rv <- frontpage_test_rv()
  config <- list(local_storage_path = img_dir, pixels_per_micron = 2.77,
                 non_biological_classes = "")

  shiny::testServer(mod_frontpage_server,
                    args = list(rv = rv, config = config), {
    session$setInputs(region = "EAST", n_images = 15, taxa = "Species A")
    session$setInputs(generate = 1)
    expect_named(state$baltic_images, "Species A")
    expect_false(is.null(rv$frontpage_baltic_mosaic))
    expect_equal(rv$frontpage_baltic_taxa, "Species A")

    # Excluding a sample resets the mosaics in rv; the grid follows
    rv$excluded_samples <- "S1"
    session$flushReact()
    expect_length(state$baltic_images, 0)
    expect_length(state$baltic_history, 0)

    # ... and so does loading a cruise
    session$setInputs(generate = 2)
    expect_named(state$baltic_images, "Species A")
    rv$load_count <- 2L
    session$flushReact()
    expect_length(state$baltic_images, 0)
  })
})
