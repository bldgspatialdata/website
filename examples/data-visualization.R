## Install and load required packages ----

# Use `pak::pak()` or `install.packages()` to install required packages

# pak::pak(c("rnaturalearth", "rnaturalearthdata"))
# install.packages(c("rnaturalearth", "rnaturalearthdata"))

library(tidyverse)
library(sf)
library(rnaturalearth)

# Get data with rnaturalearth
coastline <- ne_coastline() |>
  st_transform(4326)

countries <- ne_countries() |>
  st_transform(4326)

## One variable visualizations ----

# continuous numeric
ggplot(storms, aes(wind)) +
  geom_histogram()

# discrete numeric
ggplot(storms, aes(year)) +
  geom_bar()

# discrete categorical
ggplot(storms, aes(status)) +
  geom_bar()

# fix readability issue by mapping status to y
ggplot(storms, aes(y = status)) +
  geom_bar()

# discrete categorical
ggplot(storms, aes(y = category)) +
  geom_bar()

# continuous numeric with vline and text annotation
ggplot(storms, aes(lat)) +
  geom_freqpoly(bins = 90) +
  geom_vline(xintercept = 39.2904) +
  geom_text(x = 39.2904 - 2, y = 500, angle = 90, label = "Baltimore City, MD")
# https://stackoverflow.com/questions/18091721/align-geom-text-to-a-geom-vline-in-ggplot2

## Two variable visualizations  ----
ggplot(storms, aes(wind, pressure)) +
  geom_point()

ggplot(storms, aes(wind, pressure)) +
  geom_point() +
  geom_smooth()

# spatial data is fancy point data
ggplot(storms, aes(long, lat)) +
  geom_point()

ggplot(storms, aes(long, lat)) +
  geom_point(aes(color = status))

# address over-plotting with transparency
ggplot(storms, aes(long, lat)) +
  geom_point(
    mapping = aes(color = status),
    alpha = 0.4
  )

# aesthetic mappings support functions as well as variables
ggplot(storms, aes(long, lat)) +
  geom_point(aes(color = status == "hurricane"))

## Mapping with sf objects ----

# geom_sf requires a sf object
ggplot(storms) +
  geom_sf()

# convert storms to sf object with st_as_sf
storms_sf <- storms |>
  st_as_sf(
    coords = c("long", "lat"),
    crs = 4326
  )

# geom_sf works with sf objects
ggplot(storms_sf) +
  geom_sf()

# points support color
ggplot(data = storms_sf) +
  geom_sf(aes(color = status))

# but points don't support fill
ggplot(data = storms_sf) +
  geom_sf(aes(fill = status))

# points do support size
ggplot(data = storms_sf) +
  geom_sf(aes(size = tropicalstorm_force_diameter), alpha = 0.15)

# multiple data layers can be used, e.g. coastline
ggplot(data = storms_sf) +
  geom_sf(aes(color = status)) +
  geom_sf(data = coastline, color = "black")

# View defaults to max extent - can we change that?

# coords_sf can be used to "zoom" map by specifying limits
storms_bbox <- st_bbox(storms_sf)

ggplot(data = storms_sf) +
  geom_sf(aes(color = status)) +
  geom_sf(data = coastline, color = "black") +
  coord_sf(
    xlim = storms_bbox[c("xmin", "xmax")],
    ylim = storms_bbox[c("ymin", "ymax")]
  )

# use custom scales for different types of variables
ggplot(data = storms_sf) +
  geom_sf(aes(color = wind)) +
  geom_sf(data = coastline, color = "black") +
  coord_sf(
    xlim = storms_bbox[c("xmin", "xmax")],
    ylim = storms_bbox[c("ymin", "ymax")]
  ) +
  scale_color_distiller(
    palette = "YlOrRd",
    direction = 1
  )

# order of layers matters (putting countries last blocks observations)
ggplot(data = storms_sf) +
  geom_sf(aes(color = wind)) +
  geom_sf(data = coastline, color = "black") +
  geom_sf(data = countries, fill = "white") +
  coord_sf(
    xlim = storms_bbox[c("xmin", "xmax")],
    ylim = storms_bbox[c("ymin", "ymax")]
  ) +
  scale_color_distiller(
    palette = "YlOrRd",
    direction = 1
  )

# order of layers matters (countries first)
ggplot(data = storms_sf) +
  geom_sf(data = countries, fill = "white") +
  geom_sf(data = coastline, color = "black") +
  # NOTE: countries supports a fill attribute but coastline does not
  geom_sf(aes(color = wind)) +
  coord_sf(
    xlim = storms_bbox[c("xmin", "xmax")],
    ylim = storms_bbox[c("ymin", "ymax")]
  ) +
  scale_color_distiller(
    palette = "YlOrRd",
    direction = 1
  )

# bounding box is specific to the CRS set by coord_sf (defaults to inherited CRS)
# This is an equal-area projection centered on the North Atlantic
atlantic_crs <- "+proj=laea +lat_0=35 +lon_0=-60"

storms_bbox_atlantic <- storms_sf |>
  st_transform(atlantic_crs) |>
  st_bbox()

ggplot(data = storms_sf) +
  geom_sf(data = countries, fill = "white") +
  geom_sf(aes(color = wind)) +
  geom_sf(data = coastline, color = "black") +
  coord_sf(
    xlim = storms_bbox_atlantic[c("xmin", "xmax")],
    ylim = storms_bbox_atlantic[c("ymin", "ymax")],
    crs = atlantic_crs
  ) +
  scale_color_distiller(
    palette = "YlOrRd",
    direction = 1
  )

# convert from points to lines
storm_tracks <- storms_sf |>
  summarise(
    # check for all NA values first because max() warns if there are none left
    category = if_else(
      all(is.na(category)),
      NA,
      max(category, na.rm = TRUE)
    ),
    # combine geometry by year and name
    # NOTE: st_union() reorders points so use st_combine() to keep tracks in order
    geometry = st_combine(geometry),
    .by = c(year, name)
  ) |>
  # convert multi-point geometry to linestring
  st_cast("LINESTRING")

ggplot(storm_tracks) +
  geom_sf(alpha = 0.25)

ggplot(storm_tracks) +
  geom_sf(
    data = st_crop(coastline, storms_bbox)
  ) +
  geom_sf(
    data = \(x) {
      filter(x, !is.na(category))
    },
    mapping = aes(color = category),
    alpha = 0.25
  )

ggplot(data = storms_sf) +
  geom_sf(data = storm_tracks) +
  geom_sf(aes(color = status), alpha = 0.1)

# transform the CRS using coord_sf
ggplot(data = storms_sf) +
  geom_sf(aes(color = status)) +
  coord_sf(crs = atlantic_crs)

# or transform the data before using it with ggplot()
storms_sf |>
  st_transform(atlantic_crs) |>
  ggplot() +
  geom_sf(aes(color = status))

## More complex mapping example ----
storms_map <- ggplot() +
  geom_sf(data = countries, fill = "white") +
  geom_sf(data = storms_sf, aes(color = category), alpha = 0.3) +
  geom_sf(data = coastline, color = "black") +
  coord_sf(
    xlim = storms_bbox_atlantic[c("xmin", "xmax")],
    ylim = storms_bbox_atlantic[c("ymin", "ymax")],
    crs = atlantic_crs
  )

storms_map <- storms_map +
  scale_color_distiller(
    type = "seq",
    direction = 1,
    palette = "YlOrRd",
    na.value = "gray70"
  )

storms_map <- storms_map +
  labs(
    title = "Atlantic hurricanes by category, 1975-2024",
    caption = "Data: NOAA Atlantic hurricane database best track data via the {dplyr package}"
  )

storms_map +
  theme_minimal()
