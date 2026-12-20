# Set up =============
pacman::p_load(
  readxl,
  janitor,
  dplyr,
  tidyr,
  stringr,
  tibble
)

# Load data ====
population <- read_excel(
  "data/raw/Horizontal Devolution.xlsx",
  range = "A1:H31"
)

# some name cleaning
years <- as.character(unlist(slice(population, 1)[-1]))

nm <- c(
  "States",
  paste0(years[1:2], " Population (in millions)"),
  paste0("Population Estimates ", years[3:length(years)], " (in millions)")
)

population <- setNames(slice(population, -1), nm)

# Convert to numeric
population <- population |>
  mutate(across(-1, as.numeric))

# Save data
write.csv(population, "data/clean/population.csv")
