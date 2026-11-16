make_metadata <- function(pids, dates, cruise = NA_character_) {
  data.frame(
    pid = pids,
    sample_time = as.POSIXct(paste(dates, "10:00:00"), tz = "UTC"),
    latitude = 57.0,
    longitude = 11.0,
    cruise = cruise,
    stringsAsFactors = FALSE
  )
}

# Cache load/save ------------------------------------------------------------

test_that("metadata cache round-trips and validates url/dataset", {
  dir <- withr::local_tempdir()
  cache_file <- algaware:::metadata_cache_path(dir)
  md <- make_metadata("s1", "2025-07-01")

  algaware:::save_metadata_cache(cache_file, "https://ifcb.example.com",
                                 "RV_Svea", md)
  expect_equal(
    algaware:::load_metadata_cache(cache_file, "https://ifcb.example.com",
                                   "RV_Svea"),
    md
  )
  # Different URL or dataset invalidates the cache
  expect_null(algaware:::load_metadata_cache(cache_file,
                                             "https://other.example.com",
                                             "RV_Svea"))
  expect_null(algaware:::load_metadata_cache(cache_file,
                                             "https://ifcb.example.com",
                                             "Other"))
})

test_that("load_metadata_cache handles missing and corrupt files", {
  dir <- withr::local_tempdir()
  cache_file <- algaware:::metadata_cache_path(dir)
  expect_null(algaware:::load_metadata_cache(cache_file, "u", "d"))
  writeLines("not an rds", cache_file)
  expect_null(algaware:::load_metadata_cache(cache_file, "u", "d"))
})

# bind/merge ------------------------------------------------------------------

test_that("bind_metadata_rows unions columns and coerces types", {
  cached <- make_metadata(c("s1", "s2"), c("2025-07-01", "2025-07-02"),
                          cruise = c("C1", "C1"))
  fresh <- data.frame(
    pid = "s3",
    sample_time = as.POSIXct("2025-07-03 10:00:00", tz = "UTC"),
    latitude = 57.0,
    longitude = 11.0,
    cruise = NA,           # all-NA increment column inferred as logical
    extra_col = "x",
    stringsAsFactors = FALSE
  )

  combined <- algaware:::bind_metadata_rows(cached, fresh)
  expect_equal(nrow(combined), 3)
  expect_type(combined$cruise, "character")
  expect_true("extra_col" %in% names(combined))
  expect_true(all(is.na(combined$extra_col[1:2])))
  expect_s3_class(combined$sample_time, "POSIXct")
})

test_that("bind_metadata_rows with empty increment returns cache unchanged", {
  cached <- make_metadata("s1", "2025-07-01")
  fresh <- cached[0, ]
  expect_equal(algaware:::bind_metadata_rows(cached, fresh), cached)
})

test_that("merge_metadata_increment replaces the overlap window", {
  cached <- make_metadata(c("s1", "s2", "s3"),
                          c("2025-07-01", "2025-07-02", "2025-07-02"))
  # Fresh fetch for 2025-07-02 onwards: s3 was edited, s4 is new; s2 gone
  # from the dashboard (e.g. skipped)
  fresh <- make_metadata(c("s3", "s4"), c("2025-07-02", "2025-07-03"))
  fresh$cruise <- c("C9", "C9")

  merged <- algaware:::merge_metadata_increment(cached, fresh,
                                                as.Date("2025-07-02"))
  expect_setequal(merged$pid, c("s1", "s3", "s4"))
  expect_equal(merged$cruise[merged$pid == "s3"], "C9")
})

test_that("merge_metadata_increment keeps rows with unparseable times", {
  cached <- make_metadata(c("s1", "s2"), c("2025-07-01", "2025-07-02"))
  cached$sample_time[1] <- NA
  fresh <- make_metadata("s3", "2025-07-03")
  merged <- algaware:::merge_metadata_increment(cached, fresh,
                                                as.Date("2025-07-02"))
  expect_setequal(merged$pid, c("s1", "s3"))
})

# fetch_dashboard_metadata ----------------------------------------------------

test_that("first fetch downloads full export and writes the cache", {
  dir <- withr::local_tempdir()
  md <- make_metadata(c("s1", "s2"), c("2025-07-01", "2025-07-02"),
                      cruise = c("C1", "C1"))
  mockery::stub(fetch_dashboard_metadata,
                "iRfcb::ifcb_download_dashboard_metadata", md)
  mockery::stub(fetch_dashboard_metadata, "fetch_metadata_window",
                function(...) stop("no incremental fetch on first run"))

  result <- fetch_dashboard_metadata("https://ifcb.example.com", "RV_Svea",
                                     cache_dir = dir)
  expect_false(result$incremental)
  expect_equal(result$n_new, 2)
  expect_equal(result$cruise_numbers, "C1")
  expect_true(file.exists(algaware:::metadata_cache_path(dir)))
})

test_that("second fetch is incremental from the newest cached day", {
  dir <- withr::local_tempdir()
  cached <- make_metadata(c("s1", "s2"), c("2025-07-01", "2025-07-02"),
                          cruise = c("C1", "C1"))
  algaware:::save_metadata_cache(algaware:::metadata_cache_path(dir),
                                 "https://ifcb.example.com", "RV_Svea",
                                 cached)

  window_args <- NULL
  mockery::stub(fetch_dashboard_metadata,
                "iRfcb::ifcb_download_dashboard_metadata",
                function(...) stop("full download should not run"))
  mockery::stub(fetch_dashboard_metadata, "fetch_metadata_window",
                function(dashboard_url, dataset_name, start_date, ...) {
                  window_args <<- list(url = dashboard_url,
                                       dataset = dataset_name,
                                       start = start_date)
                  make_metadata(c("s2", "s3"),
                                c("2025-07-02", "2025-07-03"),
                                cruise = c("C1", "C2"))
                })

  result <- fetch_dashboard_metadata("https://ifcb.example.com", "RV_Svea",
                                     cache_dir = dir)
  expect_true(result$incremental)
  expect_equal(result$n_new, 2)
  expect_equal(window_args$start, as.Date("2025-07-02"))
  expect_setequal(result$metadata$pid, c("s1", "s2", "s3"))
  expect_setequal(result$cruise_numbers, c("C1", "C2"))

  # Cache now contains the merged result
  updated <- algaware:::load_metadata_cache(
    algaware:::metadata_cache_path(dir),
    "https://ifcb.example.com", "RV_Svea"
  )
  expect_setequal(updated$pid, c("s1", "s2", "s3"))
})

test_that("force_full ignores the cache and downloads everything", {
  dir <- withr::local_tempdir()
  algaware:::save_metadata_cache(algaware:::metadata_cache_path(dir),
                                 "https://ifcb.example.com", "RV_Svea",
                                 make_metadata("s1", "2025-07-01"))

  md <- make_metadata(c("s1", "s2"), c("2025-07-01", "2025-07-02"))
  mockery::stub(fetch_dashboard_metadata,
                "iRfcb::ifcb_download_dashboard_metadata", md)
  mockery::stub(fetch_dashboard_metadata, "fetch_metadata_window",
                function(...) stop("incremental fetch should not run"))

  result <- fetch_dashboard_metadata("https://ifcb.example.com", "RV_Svea",
                                     cache_dir = dir, force_full = TRUE)
  expect_false(result$incremental)
  expect_equal(nrow(result$metadata), 2)
})

test_that("fetch without cache_dir behaves like before", {
  md <- make_metadata("s1", "2025-07-01")
  mockery::stub(fetch_dashboard_metadata,
                "iRfcb::ifcb_download_dashboard_metadata", md)
  result <- fetch_dashboard_metadata("https://ifcb.example.com", "RV_Svea")
  expect_false(result$incremental)
  expect_equal(result$metadata, md)
})

test_that("clear_metadata_cache removes the cache file", {
  dir <- withr::local_tempdir()
  expect_false(clear_metadata_cache(dir))
  algaware:::save_metadata_cache(algaware:::metadata_cache_path(dir),
                                 "u", "d", make_metadata("s1", "2025-07-01"))
  expect_true(clear_metadata_cache(dir))
  expect_false(file.exists(algaware:::metadata_cache_path(dir)))
})

# ---- CSV parsing without readr ----

dashboard_csv <- paste(
  "dataset,pid,sample_time,ifcb,ml_analyzed,latitude,longitude,depth,cruise,sample_type,n_images,tag1,comment_summary,skip",
  "RV_Svea,D20221023T000155_IFCB134,2022-10-23 00:01:55+00:00,134,4.6712,57.1234,11.5,4.0,SVEA_2022_011,underway,1532,,,False",
  "RV_Svea,D20221023T002701_IFCB134,2022-10-23 00:27:01+00:00,134,4.7001,57.2001,11.6,4.0,SVEA_2022_011,underway,987,,\"cleaning, then run\",False",
  "RV_Svea,D20221023T005207_IFCB134,2022-10-23 00:52:07+00:00,134,,,,4.0,,underway,12,bead,,True",
  sep = "\n"
)

test_that("parse_metadata_csv converts numbers, flags and timestamps", {
  df <- parse_metadata_csv(dashboard_csv)

  expect_identical(class(df), "data.frame")
  expect_equal(nrow(df), 3)
  expect_s3_class(df$sample_time, "POSIXct")
  expect_equal(attr(df$sample_time, "tzone"), "UTC")
  expect_equal(format(df$sample_time[2], "%Y-%m-%d %H:%M:%S"),
               "2022-10-23 00:27:01")
  expect_type(df$ml_analyzed, "double")
  expect_true(is.na(df$ml_analyzed[3]))
  expect_true(is.numeric(df$n_images))
  expect_type(df$skip, "logical")
  expect_equal(df$skip, c(FALSE, FALSE, TRUE))
  expect_type(df$pid, "character")
  expect_equal(df$comment_summary[2], "cleaning, then run")
  expect_true(is.na(df$cruise[3]))
})

test_that("a parsed increment binds onto metadata from the full export", {
  # iRfcb::ifcb_download_dashboard_metadata() parses the full export with
  # readr, which gives these column types (whole numbers as double)
  cached <- data.frame(
    dataset = "RV_Svea",
    pid = "D20221022T233049_IFCB134",
    sample_time = as.POSIXct("2022-10-22 23:30:49", tz = "UTC"),
    ifcb = 134, ml_analyzed = 4.5, latitude = 57.1, longitude = 11.4,
    depth = 4, cruise = "SVEA_2022_011", sample_type = "underway",
    n_images = 2040, tag1 = NA, comment_summary = NA_character_,
    skip = FALSE, stringsAsFactors = FALSE
  )
  increment <- parse_metadata_csv(dashboard_csv)

  bound <- bind_metadata_rows(cached, increment)

  expect_named(increment, names(cached))
  expect_equal(nrow(bound), 4)
  # Columns keep the cached types; tag1 held no value in the cache and takes
  # the type of the new value
  typed <- setdiff(names(cached), "tag1")
  expect_equal(vapply(bound[typed], function(x) class(x)[1], ""),
               vapply(cached[typed], function(x) class(x)[1], ""))
  expect_equal(bound$n_images, c(2040, 1532, 987, 12))
  expect_equal(format(bound$sample_time[2], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
               "2022-10-23 00:01:55")
  expect_equal(bound$skip, c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(bound$tag1[4], "bead")
})

test_that("parse_metadata_csv handles an export without rows", {
  header_only <- "dataset,pid,sample_time,n_images\n"

  df <- parse_metadata_csv(header_only)

  expect_equal(nrow(df), 0)
  expect_named(df, c("dataset", "pid", "sample_time", "n_images"))
  expect_equal(nrow(parse_metadata_csv("")), 0)
  expect_equal(nrow(parse_metadata_csv("  \n")), 0)
})

test_that("parse_utc_timestamps reads the ISO forms and applies offsets", {
  times <- parse_utc_timestamps(c("2022-10-23 00:01:55+00:00",
                                  "2022-10-23T02:01:55+02:00",
                                  "2022-10-22T22:01:55-0200",
                                  "2022-10-23T00:01:55Z",
                                  "2022-10-23 00:01:55", NA))

  expect_s3_class(times, "POSIXct")
  expect_equal(format(times[1:5], "%Y-%m-%d %H:%M:%S", tz = "UTC"),
               rep("2022-10-23 00:01:55", 5))
  expect_true(is.na(times[6]))
})

test_that("parse_utc_timestamps keeps fractional seconds", {
  times <- parse_utc_timestamps("2022-10-23 00:01:55.250+00:00")

  expect_equal(as.numeric(times) %% 1, 0.25, tolerance = 1e-6)
})

test_that("parse_utc_timestamps leaves other columns alone", {
  expect_null(parse_utc_timestamps(c("2022-10-23", "2022-10-24")))
  expect_null(parse_utc_timestamps(c("2022-10-23 00:01:55+00:00", "later")))
  expect_null(parse_utc_timestamps(c(NA_character_, NA_character_)))
  expect_null(parse_utc_timestamps(c("D20221023T000155_IFCB134")))
  expect_null(parse_utc_timestamps(character(0)))
})

test_that("fetch_metadata_window parses the dashboard response", {
  skip_if_not_installed("httr2")
  requested <- NULL
  mockery::stub(fetch_metadata_window, "httr2::req_perform", function(req) {
    requested <<- req$url
    httr2::response(status_code = 200,
                    headers = list(`Content-Type` = "text/csv"),
                    body = charToRaw(dashboard_csv))
  })

  df <- fetch_metadata_window("https://ifcb.example.org/", "RV_Svea",
                              start_date = "2022-10-23",
                              end_date = "2022-10-24")

  expect_equal(nrow(df), 3)
  expect_s3_class(df$sample_time, "POSIXct")
  expect_match(requested, "api/export_metadata/RV_Svea", fixed = TRUE)
  expect_match(requested, "start_date=2022-10-23", fixed = TRUE)
  expect_match(requested, "end_date=2022-10-24", fixed = TRUE)
})

# ---- aligning cached and newly fetched columns ----

test_that("values arriving in a so far empty cached column are kept", {
  cached <- data.frame(pid = "a", cruise = NA, tag1 = NA,
                       sample_time = as.POSIXct(NA, tz = "UTC"),
                       stringsAsFactors = FALSE)
  fresh <- data.frame(pid = "b", cruise = "SVEA_2022_011", tag1 = "bead",
                      sample_time = as.POSIXct("2022-10-23 00:01:55",
                                               tz = "UTC"),
                      stringsAsFactors = FALSE)

  bound <- bind_metadata_rows(cached, fresh)

  expect_equal(bound$cruise, c(NA, "SVEA_2022_011"))
  expect_equal(bound$tag1, c(NA, "bead"))
  expect_s3_class(bound$sample_time, "POSIXct")
  expect_false(is.na(bound$sample_time[2]))
})

test_that("align_metadata_columns follows the cached type when it can", {
  aligned <- align_metadata_columns(c(1.5, 2), c(3L, 4L))
  expect_type(aligned$fresh, "double")
  expect_equal(aligned$fresh, c(3, 4))
  expect_equal(aligned$cached, c(1.5, 2))

  # An all-NA increment says nothing either: the cached type stays
  aligned <- align_metadata_columns(c("x", "y"), c(NA, NA))
  expect_type(aligned$fresh, "character")
  expect_equal(aligned$cached, c("x", "y"))

  same <- align_metadata_columns(c("x", "y"), c("z"))
  expect_equal(same, list(cached = c("x", "y"), fresh = "z"))
})

test_that("align_metadata_columns never turns new values into NA", {
  # Text arriving in a column that was numeric so far
  aligned <- align_metadata_columns(c(4, 5), c("6", "surface"))

  expect_equal(aligned$cached, c("4", "5"))
  expect_equal(aligned$fresh, c("6", "surface"))

  # Numbers written as text still follow the cached type
  aligned <- align_metadata_columns(c(4, 5), c("6", NA))
  expect_equal(aligned$fresh, c(6, NA))
})
