library(tidyverse)
library(janitor)
library(sf)

# Portland ----------------------------------------------------------------

portland_boundaries <-
  read_sf("data-raw/City_Boundaries.geojson") |>
  clean_names() |>
  filter(cityname == "Portland")

portland_boundaries

portland_boundaries |>
  ggplot() +
  geom_sf() +
  theme_void()

traffic_signals <-
  read_sf("data-raw/Traffic_Signals.geojson") |>
  clean_names()

traffic_signals

traffic_signals |>
  ggplot() +
  geom_sf()

snow_and_ice_routes <-
  read_sf("data-raw/Snow_and_Ice_Routes.geojson") |>
  clean_names()

snow_and_ice_routes

snow_and_ice_routes |>
  ggplot() +
  geom_sf(aes(color = priority))

ggplot() +
  geom_sf(
    data = portland_boundaries,
    fill = "gray80",
    alpha = 0.5
  ) +
  geom_sf(
    data = snow_and_ice_routes,
    alpha = 0.5
  ) +
  geom_sf(
    data = traffic_signals,
    aes(color = software_type),
    alpha = 0.5,
    size = 1
  ) +
  theme_void()

# Tigris ------------------------------------------------------------------

library(tigris)

us_states <- states()

us_states

us_states |>
  ggplot() +
  geom_sf()

us_states |>
  shift_geometry() |>
  ggplot() +
  geom_sf()

kentucky_counties <- counties(state = "Kentucky")

kentucky_counties

kentucky_counties |>
  ggplot() +
  geom_sf()

california_zip_codes <- zctas(state = "California", year = 2010)

california_zip_codes |>
  ggplot() +
  geom_sf()

read_sf(
  "data-raw/USPS_ZIP_Code_Boundaries_Product.gdb"
) |>
  ggplot() +
  geom_sf()

# Median Income -----------------------------------------------------------

library(tidycensus)
library(scales)

median_income <-
  get_acs(
    state = "Illinois",
    geography = "tract",
    variables = "B19013_001",
    geometry = TRUE
  )

median_income

median_income |>
  ggplot(aes(fill = estimate)) +
  geom_sf()


# Check-in break ----------------------------------------------------------

# International Data ------------------------------------------------------

library(rnaturalearth)

ukraine <-
  ne_download(
    scale = 10,
    type = "countries"
  ) |>
  clean_names() |>
  filter(admin == "Ukraine") |>
  select(admin)

ukraine |>
  ggplot() +
  geom_sf()

ukraine_de_jure <-
  ne_download(
    scale = 10,
    type = "admin_0_countries_ukr"
  ) |>
  clean_names() |>
  filter(admin == "Ukraine") |>
  select(admin)

ukraine_de_jure |>
  ggplot() +
  geom_sf()


# mapgl -----------------------------------------------------------------

library(mapgl)

maplibre(bounds = ukraine) |>
  add_fill_layer(
    id = "ukraine",
    source = ukraine,
    fill_color = "orange",
    fill_opacity = 0.5,
    fill_outline_color = "white"
  )

maplibre(bounds = ukraine_de_jure) |>
  add_fill_layer(
    id = "ukraine_de_jure",
    source = ukraine_de_jure,
    fill_color = "orange",
    fill_opacity = 0.5,
    fill_outline_color = "white"
  )


# Interactive -------------------------------------------------------------

library(ggiraph)

median_income_interactive_plot <-
  median_income |>
  mutate(estimate_formatted = dollar(estimate)) |>
  mutate(tooltip_text = str_glue("{NAME} {estimate_formatted}")) |>
  ggplot(aes(
    fill = estimate,
    tooltip = tooltip_text
  )) +
  geom_sf_interactive()

girafe(ggobj = median_income_interactive_plot)
