# ============================================================
# CHILL AND HEAT ACCUMULATION
# Chilling Hours, Utah Model, Dynamic Models and GDH
# Season 2025/2026
# ============================================================

library(tidyverse)
library(chillR)
library(readxl)


# ============================================================
# 1. DYNAMIC MODEL (parameters from version from 1987 DM87)
# ============================================================

DM87 <- function(HourTemp, summ = TRUE,
                 E0 = 4457.8, E1 = 10161.9,
                 A0 = 419700, A1 = 1.797e+14,
                 slope = 1.6, Tf = 277) {

  if (missing(HourTemp)) {
    stop("HourTemp must be present! Aborting.")
  }

  TK <- HourTemp + 273
  aa <- A0 / A1
  ee <- E1 - E0

  sr <- exp(slope * Tf * (TK - Tf) / TK)
  xi <- sr / (1 + sr)
  xs <- aa * exp(ee / TK)
  eak1 <- exp(-A1 * exp(-E1 / TK))

  x <- 0

  for (l in 2:length(HourTemp)) {

    S <- x[l - 1]

    if (x[l - 1] >= 1) {
      S <- S * (1 - xi[l - 2])
    }

    x[l] <- xs[l - 1] -
      (xs[l - 1] - S) * eak1[l - 1]
  }

  delta <- rep(0, length(HourTemp))
  ii <- which(x >= 1)

  delta[ii] <- x[ii] * xi[ii - 1]

  if (summ) {
    return(cumsum(delta))
  }

  return(delta)
}


# ============================================================
# 2. DEFINE ACCUMULATION PERIODS (for each cultivar and location)
# ============================================================

# Chill accumulation period

chill_start <- as.Date("2025-11-01")
chill_end   <- as.Date("2026-03-07")

# Heat accumulation period

heat_start <- as.Date("2026-01-01")
heat_end   <- as.Date("2026-04-01")


# ============================================================
# 3. IMPORT HOURLY TEMPERATURE DATA
# ============================================================

path <- "C:/Users/Usuario/Desktop/Jesus/"

# Import from CSV

hourtemps <- read_delim(
  paste0(path, "temperature.csv"),
  delim = ";",
  escape_double = FALSE,
  col_types = cols(
    FECHA = col_date(format = "%d/%m/%Y"),
    HORA = col_character()
  ),
  locale = locale(decimal_mark = ","),
  trim_ws = TRUE
)

# Alternative: import from Excel
# hourtemps <- read_excel(paste0(path, "temperature.xls"))


# ============================================================
# 4. FILTER HOURLY TEMPERATURE DATA
# ============================================================

chill_temps <- hourtemps %>%
  filter(between(FECHA, chill_start, chill_end))

heat_temps <- hourtemps %>%
  filter(between(FECHA, heat_start, heat_end))


# ============================================================
# 5. CHILL ACCUMULATION
# ============================================================

# Chilling Hours Model (CH)

chill_hours <- Chilling_Hours(chill_temps$TMED)

# Utah Model (CU)

chill_units <- Utah_Model(chill_temps$TMED)

# Dynamic Model - DM90 (CP)

chill_portions_DM90 <- Dynamic_Model(chill_temps$TMED)

# Dynamic Model - DM87 (CP)

chill_portions_DM87 <- DM87(chill_temps$TMED)


# ============================================================
# 6. HEAT ACCUMULATION
# ============================================================

# Growing Degree Hours Model (GDH)

heat_accumulation <- GDH(heat_temps$TMED)


# ============================================================
# 7. DISPLAY TOTAL CHILL AND HEAT ACCUMULATION
# ============================================================

cat(
  "\nCHILL ACCUMULATION\n",
  "--------------------------------------------------\n",

  "Chilling Hours (CH):",
  tail(chill_hours, 1), "\n",

  "Utah Model (CU):",
  tail(chill_units, 1), "\n",

  "Dynamic Model - DM90 (CP):",
  round(tail(chill_portions_DM90, 1), 1), "\n",

  "Dynamic Model - DM87 (CP):",
  round(tail(chill_portions_DM87, 1), 1), "\n",

  "\nHEAT ACCUMULATION\n",
  "--------------------------------------------------\n",

  "Growing Degree Hours (GDH):",
  round(tail(heat_accumulation, 1), 1), "\n"
)
