# Tests for the AlgAware-specific create_group_map() wrapper. The underlying
# create_pie_map() and its helpers live in (and are tested by) SHARK4R.

group_map_inputs <- function() {
  station_summary <- data.frame(
    name = c("Mesodinium", "Skeletonema marinoi"),
    AphiaID = c(179320L, 149142L),
    carbon_ug_per_liter = c(10, 20),
    STATION_NAME_SHORT = c("BY5", "BY31"),
    LATITUDE_WGS84_SWEREF99_DD = c(55.25, 58.59),
    LONGITUDE_WGS84_SWEREF99_DD = c(15.98, 18.23),
    stringsAsFactors = FALSE
  )
  phyto_groups <- data.frame(
    name = c("Mesodinium", "Skeletonema marinoi"),
    AphiaID = c(179320L, 149142L),
    phyto_group.plankton_group = c("Mesodinium spp.", "Diatoms"),
    stringsAsFactors = FALSE
  )
  list(station_summary = station_summary, phyto_groups = phyto_groups)
}

test_that("create_group_map returns a ggplot", {
  io <- group_map_inputs()
  p <- create_group_map(io$station_summary, io$phyto_groups)
  expect_s3_class(p, "ggplot")
})

test_that("create_group_map formats Mesodinium legend label with partial italics", {
  io <- group_map_inputs()
  p <- create_group_map(io$station_summary, io$phyto_groups)
  fill_scale <- p$scales$get_scales("fill")
  expect_match(unname(fill_scale$labels["Mesodinium spp."]),
               "<i>Mesodinium</i> spp.", fixed = TRUE)
  expect_s3_class(p$theme$legend.text, "element_markdown")
})

test_that("create_group_map omits the biomass size legend", {
  io <- group_map_inputs()
  p <- create_group_map(io$station_summary, io$phyto_groups)
  size_scale <- p$scales$get_scales("size")
  expect_null(size_scale)
})

test_that("create_group_map folds non-pie groups (e.g. Ciliates) into Other", {
  io <- group_map_inputs()
  io$phyto_groups$phyto_group.plankton_group[1] <- "Ciliates"
  p <- create_group_map(io$station_summary, io$phyto_groups)
  expect_s3_class(p, "ggplot")
  groups <- unlist(lapply(p$layers, function(l) {
    if (!is.null(l$data) && "group" %in% names(l$data)) {
      as.character(l$data$group)
    }
  }))
  expect_false("Ciliates" %in% groups)
})

test_that("create_group_map draws on the bundled coastline", {
  io <- group_map_inputs()
  p <- create_group_map(io$station_summary, io$phyto_groups)

  layer_data <- lapply(p$layers, function(l) l$data)
  expect_true(any(vapply(layer_data, identical, logical(1),
                         sweden_coastline())))
})

test_that("summarize_group_carbon averages the visits of a station", {
  io <- group_map_inputs()
  levels <- c("Diatoms", "Mesodinium spp.", "Other")
  # BY5 was visited twice, BY31 once
  station_summary <- rbind(
    cbind(io$station_summary, visit_id = c("BY5_visit1", "BY31_visit1")),
    data.frame(name = "Mesodinium", AphiaID = 179320L,
               carbon_ug_per_liter = 30, STATION_NAME_SHORT = "BY5",
               LATITUDE_WGS84_SWEREF99_DD = 55.25,
               LONGITUDE_WGS84_SWEREF99_DD = 15.98, visit_id = "BY5_visit2",
               stringsAsFactors = FALSE)
  )
  names(io$phyto_groups)[3] <- "phyto_group"

  long <- summarize_group_carbon(station_summary, io$phyto_groups, levels)

  expect_named(long, c("station", "lat", "lon", "group", "value"))
  # (10 + 30) / 2 visits, not the sum of both visits
  expect_equal(long$value[long$station == "BY5"], 20)
  expect_equal(long$value[long$station == "BY31"], 20)
})

test_that("summarize_group_carbon works without visit ids", {
  io <- group_map_inputs()

  long <- summarize_group_carbon(io$station_summary, io$phyto_groups,
                                 c("Diatoms", "Mesodinium spp.", "Other"))

  expect_equal(long$value[long$station == "BY5"], 10)
  expect_equal(long$group[long$station == "BY5"], "Mesodinium spp.")
})

test_that("summarize_group_carbon drops stations without coordinates", {
  io <- group_map_inputs()
  io$station_summary$LATITUDE_WGS84_SWEREF99_DD <- NA_real_

  long <- summarize_group_carbon(io$station_summary, io$phyto_groups,
                                 c("Diatoms", "Other"))

  expect_equal(nrow(long), 0)
  expect_error(create_group_map(io$station_summary, io$phyto_groups),
               "No stations with coordinates")
})
