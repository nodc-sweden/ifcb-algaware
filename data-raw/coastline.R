# Coastline polygons for the maps of Swedish waters (R/sysdata.rda).
#
# The maps only ever show the area 10-22 E, 54-60 N. Shipping the Natural
# Earth coastline cropped to a slightly larger box means the package needs
# neither rnaturalearth nor rnaturalearthdata at run time (the latter was a
# suggested package the maps could not be drawn without).
#
# Source: Natural Earth 1:50m "Admin 0 - Countries" (public domain,
# https://www.naturalearthdata.com), via the rnaturalearth and
# rnaturalearthdata packages. Run this script from the package root to
# rebuild the data, e.g. after a Natural Earth update:
#
#   Rscript data-raw/coastline.R

world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")

# Same crop as the app applied at run time before the data was bundled
cropped <- suppressWarnings(sf::st_crop(
  sf::st_make_valid(world),
  xmin = 4, ymin = 52, xmax = 28, ymax = 62
))

# Only the geometry is drawn; dropping the attribute table keeps the file
# small and free of non-ASCII country names.
coastline_sweden <- sf::st_sf(geometry = sf::st_geometry(cropped))

usethis::use_data(coastline_sweden, internal = TRUE, overwrite = TRUE)
