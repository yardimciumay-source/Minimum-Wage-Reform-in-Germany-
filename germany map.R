# --- 0) Safety: make sure it's a plain data frame/tibble
region_effects <- as.data.frame(region_effects)

# Quick peek
str(region_effects)
head(region_effects)

# Expect columns: NAME_1, estimate, std.error, p.value
library(sf)
library(dplyr)
library(ggplot2)

# You can use geodata::gadm, or your own shapefile.
# install.packages("geodata")
germany <- geodata::gadm("Germany", level = 1, path = tempdir())  # NUTS-1 / Länder


# Packages
library(terra)     # for SpatVector
library(sf)        # for sf conversion + plotting
library(dplyr)     # joins/mutate
library(ggplot2)   # plotting

# 1) Get Bundesländer boundaries and convert to sf
ger_spat <- geodata::gadm(country = "Germany", level = 1, path = tempdir())  # SpatVector
germany  <- sf::st_as_sf(ger_spat)                                           # <-- convert to sf

# 2) (You already have this) region_effects with columns: NAME_1, estimate, std.error, p.value
# Ensure it's a plain data.frame/tibble (not some odd object)
region_effects <- as.data.frame(region_effects)

norm_names <- function(x){
  x <- tolower(x)
  x <- gsub("ä","ae", x)
  x <- gsub("ö","oe", x)
  x <- gsub("ü","ue", x)
  x <- gsub("ß","ss", x)
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  x
}


# Convert SpatVector -> sf (only if you haven't already)
ger_spat <- geodata::gadm(country = "Germany", level = 1, path = tempdir())
germany  <- sf::st_as_sf(ger_spat)

# Make sure region_effects is a plain data.frame
region_effects <- as.data.frame(region_effects)

# Normalize names on BOTH data sets
germany$NAME_1_norm         <- norm_names(germany$NAME_1)
region_effects$NAME_1_norm  <- norm_names(region_effects$NAME_1)

# (Optional) add omitted baseline state with effect 0 if missing
if(!any(region_effects$NAME_1_norm == "baden wurttemberg")){
  region_effects <- dplyr::bind_rows(
    region_effects,
    data.frame(
      NAME_1 = "Baden-Württemberg",
      estimate = 0, std.error = NA, p.value = NA,
      NAME_1_norm = "baden wurttemberg"
    )
  )
}

# Check for name mismatches before join
anti_from_reg <- dplyr::anti_join(region_effects, sf::st_drop_geometry(germany), by = "NAME_1_norm")
anti_from_map <- dplyr::anti_join(sf::st_drop_geometry(germany), region_effects, by = "NAME_1_norm")
anti_from_reg
anti_from_map

# Join (keeps geometry)
map_data <- dplyr::left_join(germany, region_effects, by = "NAME_1_norm")

# Plot
ggplot2::ggplot(map_data) +
  ggplot2::geom_sf(ggplot2::aes(fill = estimate), color = "white", linewidth = 0.2) +
  ggplot2::scale_fill_gradient2(
    low = "steelblue", mid = "bisque", high = "firebrick", midpoint = 0,
    na.value = "grey90",
    name = "Residual inequality\n(State FE, Model 4)"
  ) +
  ggplot2::labs(
    title = "Residual Inequality Across German States (after Model 4 controls)"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    panel.grid.major = element_blank(),
    axis.title = element_blank(),
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5)  # center, bold, 14pt
  )
