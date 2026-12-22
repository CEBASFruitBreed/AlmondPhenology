library(ggplot2)
library(ggrepel)
library(ggspatial)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(readr)
library(dplyr)
library(cowplot)

theme_set(theme_bw())

# Working directory
path <- "C:/Users/Usuario/Desktop/Potential paper Almond/"
setwd(path)

# Read weather stations
weather_stations <- read_delim(
  "weather_stations_almond.csv",
  delim = ";",
  escape_double = FALSE,
  trim_ws = TRUE
)

# ---------------------------------------------------------
# 1. Select the three study locations
# ---------------------------------------------------------

stations3 <- weather_stations %>%
  filter(STATION.NAME %in% c("Barranda", "Cieza", "Santomera"))

# World map
world <- ne_countries(scale = "medium", returnclass = "sf")


# ---------------------------------------------------------
# 2. MAIN MAP
# ---------------------------------------------------------

map_main <- ggplot(data = world) +
  
  # Countries
  geom_sf(
    fill = "#D6A84F",
    color = "#555555",
    linewidth = 0.35
  ) +
  
  # -------------------------------------------------------
# Rectangle showing the area enlarged in the inset
# -------------------------------------------------------

geom_rect(
  aes(
    xmin = -2.55,
    xmax = -0.35,
    ymin = 37.30,
    ymax = 38.90
  ),
  fill = NA,
  color = "black",
  linewidth = 0.6
) +
  
  # -------------------------------------------------------
# Study locations
# -------------------------------------------------------

geom_point(
  data = stations3,
  aes(Long, Lat),
  color = "black",
  size = 2.2
) +
  
  geom_label_repel(
    data = stations3,
    aes(
      Long,
      Lat,
      label = STATION.NAME
    ),
    size = 3.2,
    fontface = "bold",
    box.padding = 0.5,
    point.padding = 0.3,
    min.segment.length = 0,
    segment.color = "black",
    segment.size = 0.4
  ) +
  
  # -------------------------------------------------------
# Map extent
# -------------------------------------------------------

coord_sf(
  xlim = c(-12, 13),
  ylim = c(30, 49),
  expand = FALSE
) +
  
  # -------------------------------------------------------
# Scale bar
# -------------------------------------------------------

annotation_scale(
  location = "tl",
  width_hint = 0.20
) +
  
  # -------------------------------------------------------
# North arrow
# -------------------------------------------------------

annotation_north_arrow(
  location = "tl",
  which_north = "true",
  pad_x = unit(0.02, "in"),
  pad_y = unit(0.30, "in"),
  style = north_arrow_fancy_orienteering
) +
  
  # -------------------------------------------------------
# Labels
# -------------------------------------------------------

labs(
  x = "Longitude",
  y = "Latitude"
) +
  
  # -------------------------------------------------------
# Theme
# -------------------------------------------------------

theme(
  panel.grid.major = element_line(
    color = gray(.55),
    linetype = "dashed",
    linewidth = 0.5
  ),
  
  panel.background = element_rect(
    fill = "lightcyan",
    color = NA
  ),
  
  panel.border = element_rect(
    color = "black",
    fill = NA,
    linewidth = 0.7
  )
)


# =========================================================
# 3. INSET MAP – REGION OF MURCIA
# =========================================================

map_inset <- ggplot(data = world) +
  
  # Countries
  geom_sf(
    fill = "#D6A84F",
    color = "#555555",
    linewidth = 0.45
  ) +
  
  # -------------------------------------------------------
# Study locations
# -------------------------------------------------------

geom_point(
  data = stations3,
  aes(Long, Lat),
  color = "black",
  size = 3
) +
  
  geom_label_repel(
    data = stations3,
    aes(
      Long,
      Lat,
      label = STATION.NAME
    ),
    size = 3.1,
    fontface = "bold",
    box.padding = 0.6,
    point.padding = 0.35,
    min.segment.length = 0,
    segment.color = "black",
    segment.size = 0.4
  ) +
  
  # -------------------------------------------------------
# Murcia area
# -------------------------------------------------------

coord_sf(
  xlim = c(-2.55, -0.35),
  ylim = c(37.30, 38.90),
  expand = FALSE
) +
  
  # -------------------------------------------------------
# Labels
# -------------------------------------------------------

labs(
  x = NULL,
  y = NULL
) +
  
  # -------------------------------------------------------
# Theme
# -------------------------------------------------------

theme(
  panel.grid.major = element_line(
    color = gray(.6),
    linetype = "dashed",
    linewidth = 0.4
  ),
  
  panel.background = element_rect(
    fill = "lightcyan",
    color = NA
  ),
  
  panel.border = element_rect(
    color = "black",
    fill = NA,
    linewidth = 0.8
  ),
  
  axis.text = element_text(
    size = 8
  )
)


# =========================================================
# 4. COMBINE MAIN MAP + INSET
# =========================================================

final_map <- ggdraw() +
  
  # Main map
  draw_plot(
    map_main,
    x = 0,
    y = 0,
    width = 1,
    height = 1
  ) +
  
  # Inset
  draw_plot(
    map_inset,
    x = 0.62,
    y = 0.06,
    width = 0.36,
    height = 0.40
  )


# =========================================================
# 5. DISPLAY MAP
# =========================================================

final_map


# =========================================================
# 6. SAVE MAP
# =========================================================

ggsave(
  filename = "Mapa_3_localizaciones.png",
  plot = final_map,
  units = "cm",
  height = 18,
  width = 24,
  dpi = 800
)