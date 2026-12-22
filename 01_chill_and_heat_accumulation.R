# ==============================================================================
# CHILL AND HEAT ACCUMULATION IN ALMOND-GROWING ENVIRONMENTS
# ==============================================================================
# Study locations: Santomera, Cieza and Barranda (Murcia, Spain)
# Growing season: 2025/2026
#
# Objective:
#   Calculate and visualise cumulative chill and heat accumulation across
#   three contrasting agroclimatic environments.
#
# Agroclimatic models:
#   - Dynamic Model: Chill Portions (CP)
#   - Growing Degree Hours Model (GDH)
#
# Author: Álvaro Delgado
# ==============================================================================


# 1. REQUIRED PACKAGES ---------------------------------------------------------

library(chillR)
library(tidyverse)

# Working directory containing the temperature data files
path <- "C:/Users/Usuario/Desktop/Jesus/"


# 2. STUDY PERIODS -------------------------------------------------------------

# Chill accumulation: 1 November 2025 to 7 March 2026
chill_start <- as.Date("2025-11-01")
chill_end   <- as.Date("2026-03-07")

# Heat accumulation: 1 January 2026 to 1 April 2026
heat_start <- as.Date("2026-01-01")
heat_end   <- as.Date("2026-04-01")


# 3. IMPORT AND PREPARE TEMPERATURE DATA ---------------------------------------

# Import hourly temperature records, assign location names,
# and arrange observations in chronological order.

read_temperature <- function(file_name, location_name) {

  read_delim(
    file = file.path(path, file_name),
    delim = ";",
    escape_double = FALSE,
    col_types = cols(
      FECHA = col_date(format = "%d/%m/%Y"),
      HORA  = col_character()
    ),
    locale = locale(decimal_mark = ","),
    trim_ws = TRUE
  ) %>%
    mutate(
      Location = location_name,
      TMED = as.numeric(TMED),
      Hour_order = readr::parse_number(HORA),
      Minute_order = if_else(
        str_detect(HORA, ":"),
        as.numeric(str_extract(HORA, "(?<=:)\\d+")),
        0
      )
    ) %>%
    arrange(FECHA, Hour_order, Minute_order)
}

# Import temperature data for each experimental location

Santomera <- read_temperature(
  "Santomera.csv",
  "Santomera"
)

Cieza <- read_temperature(
  "Cieza.csv",
  "Cieza"
)

# The original temperature file is named Caravaca.csv.
# The experimental location is referred to as Barranda.

Barranda <- read_temperature(
  "Caravaca.csv",
  "Barranda"
)


# 4. CALCULATE CHILL ACCUMULATION ---------------------------------------------

# Calculate cumulative chill accumulation using the Dynamic Model.
# Chill accumulation is expressed in Chill Portions (CP).

calculate_chill <- function(data) {

  data %>%
    filter(
      between(FECHA, chill_start, chill_end),
      !is.na(TMED)
    ) %>%
    arrange(FECHA, Hour_order, Minute_order) %>%
    mutate(
      Accumulation = as.numeric(Dynamic_Model(TMED)),
      Variable = "A. Cumulative chill accumulation (CP)"
    ) %>%
    select(FECHA, HORA, Location, Variable, Accumulation)
}

# Combine chill accumulation data from all experimental locations

chill_all <- bind_rows(
  calculate_chill(Santomera),
  calculate_chill(Cieza),
  calculate_chill(Barranda)
)


# 5. CALCULATE HEAT ACCUMULATION ----------------------------------------------

# Calculate cumulative heat accumulation using the
# Growing Degree Hours (GDH) Model.

calculate_heat <- function(data) {

  data %>%
    filter(
      between(FECHA, heat_start, heat_end),
      !is.na(TMED)
    ) %>%
    arrange(FECHA, Hour_order, Minute_order) %>%
    mutate(
      Accumulation = as.numeric(GDH(TMED)),
      Variable = "B. Cumulative heat accumulation (GDH)"
    ) %>%
    select(FECHA, HORA, Location, Variable, Accumulation)
}

# Combine heat accumulation data from all experimental locations

heat_all <- bind_rows(
  calculate_heat(Santomera),
  calculate_heat(Cieza),
  calculate_heat(Barranda)
)


# 6. COMBINE CHILL AND HEAT ACCUMULATION DATA -----------------------------------

# Merge both datasets and define the order of variables and locations
# for subsequent visualisation.

accumulation_data <- bind_rows(
  chill_all,
  heat_all
) %>%
  mutate(
    Variable = factor(
      Variable,
      levels = c(
        "A. Cumulative chill accumulation (CP)",
        "B. Cumulative heat accumulation (GDH)"
      )
    ),
    Location = factor(
      Location,
      levels = c("Santomera", "Cieza", "Barranda")
    )
  )

# Verify the temporal coverage of each location and agroclimatic variable

accumulation_data %>%
  group_by(Location, Variable) %>%
  summarise(
    First_date = min(FECHA),
    Last_date = max(FECHA),
    .groups = "drop"
  ) %>%
  print()


# 7. PREPARE DATE LABELS AND PANEL LIMITS ---------------------------------------

# Generate compact date labels in English, independently of
# the operating system's regional and language settings.

compact_date_labels <- function(dates) {

  paste(
    as.integer(format(dates, "%d")),
    month.abb[as.integer(format(dates, "%m"))]
  )
}

# Ensure that each panel covers its complete study period

panel_bounds <- tibble(
  FECHA = c(chill_start, chill_end, heat_start, heat_end),
  Variable = factor(
    c(
      rep("A. Cumulative chill accumulation (CP)", 2),
      rep("B. Cumulative heat accumulation (GDH)", 2)
    ),
    levels = levels(accumulation_data$Variable)
  )
)


# 8. VISUALISE CHILL AND HEAT ACCUMULATION -------------------------------------

# Generate a two-panel figure showing cumulative chill and heat
# accumulation across the three experimental locations.
#
# Panel A: Cumulative chill accumulation (CP)
# Panel B: Cumulative heat accumulation (GDH)

Jesus <- ggplot(
  accumulation_data,
  aes(
    x = FECHA,
    y = Accumulation,
    colour = Location
  )
) +

  geom_blank(
    data = panel_bounds,
    aes(x = FECHA),
    inherit.aes = FALSE
  ) +

  geom_line(linewidth = 1.2) +

  facet_wrap(
    ~ Variable,
    ncol = 1,
    scales = "free"
  ) +

  scale_colour_manual(
    values = c(
      "Santomera" = "#D55E00",
      "Cieza"     = "#0072B2",
      "Barranda"  = "#009E73"
    )
  ) +

  scale_x_date(
    breaks = seq(
      chill_start,
      heat_end,
      by = "month"
    ),
    labels = compact_date_labels,
    expand = expansion(mult = c(0.01, 0.02))
  ) +

  labs(
    x = "Date",
    y = NULL,
    colour = "Location"
  ) +

  theme_bw(base_size = 14) +

  theme(
    strip.background = element_rect(
      fill = "grey85",
      colour = "black"
    ),
    strip.text = element_text(
      size = 14,
      face = "bold",
      colour = "black"
    ),
    legend.position = "bottom",
    legend.title = element_text(
      size = 12,
      face = "bold"
    ),
    legend.text = element_text(size = 12),
    axis.title = element_text(
      size = 14,
      face = "bold"
    ),
    axis.text = element_text(
      size = 12,
      colour = "black"
    ),
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )

# Display the final figure

print(Jesus)


# 9. EXPORT FIGURE -------------------------------------------------------------

# Save the figure as a high-resolution PNG file (300 dpi).

ggsave(
  filename = file.path(
    path,
    "Chill_and_heat_accumulation_2025_2026.png"
  ),
  plot = Jesus,
  units = "cm",
  width = 24,
  height = 23,
  dpi = 300,
  bg = "white"
)


# ==============================================================================
# END OF SCRIPT
# ==============================================================================
