make_lims <- function(dates) {
  data.frame(
    sample_date = as.Date(dates),
    value       = seq_along(dates),
    stringsAsFactors = FALSE
  )
}

# ---- filter_lims_by_date_range ----

test_that("filter_lims_by_date_range keeps rows within range", {
  df <- make_lims(c("2024-06-01", "2024-06-05", "2024-06-10"))
  result <- filter_lims_by_date_range(df,
                                      as.Date("2024-06-04"),
                                      as.Date("2024-06-09"))
  expect_equal(nrow(result), 1L)
  expect_equal(result$sample_date, as.Date("2024-06-05"))
})

test_that("filter_lims_by_date_range includes boundary dates", {
  df <- make_lims(c("2024-06-01", "2024-06-05", "2024-06-10"))
  result <- filter_lims_by_date_range(df,
                                      as.Date("2024-06-01"),
                                      as.Date("2024-06-10"))
  expect_equal(nrow(result), 3L)
})

test_that("filter_lims_by_date_range returns empty df unchanged", {
  df <- make_lims(character(0))
  result <- filter_lims_by_date_range(df,
                                      as.Date("2024-06-01"),
                                      as.Date("2024-06-10"))
  expect_equal(nrow(result), 0L)
})

test_that("filter_lims_by_date_range returns NULL unchanged", {
  result <- filter_lims_by_date_range(NULL,
                                      as.Date("2024-06-01"),
                                      as.Date("2024-06-10"))
  expect_null(result)
})

test_that("filter_lims_by_date_range drops NA dates", {
  df <- data.frame(
    sample_date = as.Date(c("2024-06-05", NA)),
    value = c(1, 2),
    stringsAsFactors = FALSE
  )
  result <- filter_lims_by_date_range(df,
                                      as.Date("2024-06-01"),
                                      as.Date("2024-06-10"))
  expect_equal(nrow(result), 1L)
})

# ---- extract_current_year_from_ctd ----

test_that("extract_current_year_from_ctd returns year of most recent date", {
  df <- data.frame(
    sample_date = as.Date(c("2023-05-01", "2024-06-15", "2022-12-31")),
    stringsAsFactors = FALSE
  )
  expect_equal(extract_current_year_from_ctd(df), 2024L)
})

test_that("extract_current_year_from_ctd ignores NA dates", {
  df <- data.frame(
    sample_date = as.Date(c("2023-05-01", NA, "2022-12-31")),
    stringsAsFactors = FALSE
  )
  expect_equal(extract_current_year_from_ctd(df), 2023L)
})

test_that("extract_current_year_from_ctd returns current year when all NA", {
  df <- data.frame(sample_date = as.Date(NA), stringsAsFactors = FALSE)
  expect_equal(extract_current_year_from_ctd(df),
               as.integer(format(Sys.Date(), "%Y")))
})

# ---- compute_region_plot_height ----

test_that("compute_region_plot_height returns minimum 300px for 1 station", {
  df <- data.frame(
    canonical_name = "StationA",
    region = "Bornholm",
    stringsAsFactors = FALSE
  )
  expect_equal(compute_region_plot_height(df, "Bornholm"), "300px")
})

test_that("compute_region_plot_height scales with station count", {
  df <- data.frame(
    canonical_name = c("A", "B", "C"),
    region = c("North", "North", "North"),
    stringsAsFactors = FALSE
  )
  expect_equal(compute_region_plot_height(df, "North"), "780px")
})

test_that("compute_region_plot_height only counts stations in target region", {
  df <- data.frame(
    canonical_name = c("A", "B", "C", "D"),
    region = c("North", "North", "South", "South"),
    stringsAsFactors = FALSE
  )
  expect_equal(compute_region_plot_height(df, "North"), "520px")
  expect_equal(compute_region_plot_height(df, "South"), "520px")
})

# ---------------------------------------------------------------------------
# ctd_matches_cruise / clear_ctd_state
# ---------------------------------------------------------------------------

test_that("ctd_matches_cruise accepts casts taken during the cruise", {
  samples <- as.POSIXct(c("2026-03-10 08:00", "2026-03-16 20:00"), tz = "UTC")

  expect_true(ctd_matches_cruise(as.Date("2026-03-13"), samples))
  # A station visited just before the first IFCB sample
  expect_true(ctd_matches_cruise(as.Date("2026-03-05"), samples))
  expect_true(ctd_matches_cruise(as.Date(c("2025-01-01", "2026-03-12")),
                                 samples))
})

test_that("ctd_matches_cruise rejects casts from another cruise", {
  samples <- as.POSIXct(c("2026-03-10 08:00", "2026-03-16 20:00"), tz = "UTC")

  expect_false(ctd_matches_cruise(as.Date(c("2026-02-10", "2026-02-14")),
                                  samples))
  expect_false(ctd_matches_cruise(as.Date("2026-04-20"), samples))
  expect_true(ctd_matches_cruise(as.Date("2026-03-20"), samples,
                                 buffer_days = 7))
  expect_false(ctd_matches_cruise(as.Date("2026-03-20"), samples,
                                  buffer_days = 2))
})

test_that("ctd_matches_cruise cannot reject without dates", {
  samples <- as.POSIXct("2026-03-10 08:00", tz = "UTC")

  expect_true(ctd_matches_cruise(as.Date(NA), samples))
  expect_true(ctd_matches_cruise(NULL, samples))
  expect_true(ctd_matches_cruise(as.Date("2020-01-01"),
                                 as.POSIXct(NA, tz = "UTC")))
})

test_that("clear_ctd_state removes CTD and LIMS data", {
  rv <- new.env()
  rv$ctd_loaded <- TRUE
  rv$ctd_data <- rv$ctd_data_full <- data.frame(x = 1)
  rv$lims_data <- rv$lims_data_full <- data.frame(x = 1)
  rv$chl_stats <- "kept"

  clear_ctd_state(rv)

  expect_false(rv$ctd_loaded)
  expect_null(rv$ctd_data)
  expect_null(rv$ctd_data_full)
  expect_null(rv$lims_data)
  expect_null(rv$lims_data_full)
  expect_equal(rv$chl_stats, "kept")
})

test_that("missing_ctd_packages lists the CTD packages that are not installed", {
  local_mocked_bindings(
    requireNamespace = function(package, ...) package != "oce",
    .package = "base"
  )
  expect_equal(missing_ctd_packages(), "oce")
})

test_that("missing_ctd_packages is empty when everything is installed", {
  local_mocked_bindings(requireNamespace = function(package, ...) TRUE,
                        .package = "base")
  expect_equal(missing_ctd_packages(), character(0))
})
