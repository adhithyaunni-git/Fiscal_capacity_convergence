# 04-merge-population.R
# Purpose: Merge population data with fiscal panel
# Creates: Long-format panel with population column for each state-year

# Setup ====
pacman::p_load(here, dplyr, readr, tidyr, janitor)
source(here("codes", "00-settings.R"))

# Load data ====
fiscal_panel <- read_csv(
  here(clean, "fiscal_panel_clean.csv"),
  show_col_types = FALSE
)
population_raw <- read_csv(
  here(clean, "population.csv"),
  show_col_types = FALSE
)

# Load state name mapping (created in 02-data-panel.R)
state_mapping <- read_csv(
  here(raw, "state_name_mapping.csv"),
  show_col_types = FALSE
)

cat("Processing population data...\n")

# Process population data ====
# Clean population data: reshape from wide to long
population_long <- population_raw |>
  clean_names() |>
  select(-x1) |> # Remove index column
  # Reshape to long format
  pivot_longer(
    cols = -states,
    names_to = "year_type",
    values_to = "population_millions"
  ) |>
  # Extract year from column names
  mutate(
    year = case_when(
      grepl("2018_19", year_type) ~ 2018,
      grepl("2019_20", year_type) ~ 2019,
      grepl("2021_22", year_type) ~ 2021,
      grepl("2022_23", year_type) ~ 2022,
      grepl("2023_24", year_type) ~ 2023,
      TRUE ~ NA_real_
    )
  ) |>
  filter(!is.na(year)) |>
  select(states, year, population_millions) |>
  # Convert population to lakhs (1 million = 10 lakh)
  mutate(population_lakh = population_millions * 10) |>
  # Join with state mapping to get codes
  left_join(state_mapping, by = c("states" = "state_name")) |>
  rename(state = state_code) |>
  select(state, year, population_lakh, population_millions)

cat("  ✓ Population reshaped to long format\n")
cat(
  "  • Years available:",
  paste(sort(unique(population_long$year)), collapse = ", "),
  "\n"
)
cat("  • States:", n_distinct(population_long$state), "\n")

# For years without population data, use linear interpolation/extrapolation ====
cat("\nInterpolating population for all years 2012-2024...\n")

# Create complete grid of state-year combinations from fiscal panel
all_state_years <- fiscal_panel |>
  distinct(state, year)

# Get states with population data
states_with_pop <- unique(population_long$state)

# Expand population to all years using linear interpolation
# Only for states that have population data
population_complete <- all_state_years |>
  filter(state %in% states_with_pop) |>
  left_join(population_long, by = c("state", "year")) |>
  group_by(state) |>
  arrange(year) |>
  mutate(
    # Linear interpolation/extrapolation for missing years
    population_lakh = approx(year, population_lakh, year, rule = 2)$y,
    population_millions = population_lakh / 10
  ) |>
  ungroup()

cat(
  "  ✓ Population interpolated for",
  nrow(population_complete),
  "state-year combinations\n"
)
cat("  • States with population:", n_distinct(population_complete$state), "\n")

# Merge with fiscal panel ====
cat("\nMerging with fiscal panel...\n")

fiscal_with_pop <- fiscal_panel |>
  left_join(
    population_complete |>
      select(state, year, population_lakh, population_millions),
    by = c("state", "year")
  )

# Check for missing merges
missing_pop <- fiscal_with_pop |>
  filter(is.na(population_lakh)) |>
  distinct(state)

if (nrow(missing_pop) > 0) {
  cat(
    "  ⚠ Note:",
    nrow(missing_pop),
    "states/aggregates without population data:\n"
  )
  print(missing_pop$state)
  cat("  • These will have NA for per-capita calculations\n")
} else {
  cat("  ✓ All observations successfully matched with population\n")
}

# Save merged data ====
write_csv(fiscal_with_pop, here(clean, "fiscal_panel_with_population.csv"))

cat("\n=== Merge Complete ===\n")
cat("Output: data/clean/fiscal_panel_with_population.csv\n")
cat("Observations:", nrow(fiscal_with_pop), "\n")
cat("Variables:", ncol(fiscal_with_pop), "\n")
cat("  • Fiscal variables: 29\n")
cat("  • Population: 2 (lakh, millions)\n")
cat("  • ID variables: 2 (state, year)\n")
cat("  • States with population:", n_distinct(population_complete$state), "\n")
cat("  • States without population:", nrow(missing_pop), "\n\n")
