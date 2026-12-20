# 03-data-wrangling.R
# Purpose: Reshape panel to wide format, rename variables, and fix known
#          data-coding issues before any downstream analysis touches them.

# Set up =============

pacman::p_load(
  readxl,
  janitor,
  dplyr,
  tidyr,
  stringr,
  tibble,
  readr,
  here
)
source(here::here("codes", "00-settings.R"))

# Load data ====
panel_data <- read.csv(here(inter, "state_finances_panel.csv"))
variables <- read_excel(here(raw, "variables.xlsx"))

# Filter for specific variables (exclude state and year from variables list)
variables_to_keep <- variables |>
  filter(!old_name %in% c("state", "year"))

# Filter panel for specific variables and create wide data
panel_data <- panel_data |>
  select(-1) |>
  filter(variable %in% variables_to_keep$old_name) |>
  pivot_wider(names_from = variable, values_from = value)

# Rename variables using our data dictionary
rename_vars <- variables_to_keep |>
  select(new_name, old_name) |>
  deframe()

panel_data <- panel_data |>
  rename(all_of(rename_vars))

# --- Fix 1: structural NA for Andhra Pradesh / Telangana, 2012-2014 -------
fiscal_vars_all <- setdiff(names(panel_data), c("state", "year"))
apts_years <- c(2012, 2013, 2014)

structural_log <- panel_data |>
  filter(state %in% c("ap", "ts"), year %in% apts_years) |>
  select(state, year, all_of(fiscal_vars_all)) |>
  pivot_longer(
    cols = all_of(fiscal_vars_all),
    names_to = "variable",
    values_to = "value"
  ) |>
  filter(value == 0 | is.na(value)) |>
  mutate(
    reason = "Pre-bifurcation year: AP/Telangana split June 2014; figures exist only under 'ap_un'"
  )

cat(
  "\n--- Data-quality fix 1: AP/Telangana pre-bifurcation years (structural) ---\n"
)
cat(
  "Recoding",
  nrow(structural_log),
  "state-year-variable cells to NA (",
  length(fiscal_vars_all),
  "variables x 2 states x 3 years, minus any already-NA )\n"
)

panel_data <- panel_data |>
  mutate(across(
    all_of(fiscal_vars_all),
    ~ if_else(state %in% c("ap", "ts") & year %in% apts_years, NA_real_, .x)
  ))

# --- Fix 2: exact zeros in core revenue variables, elsewhere ---------------
core_revenue_vars <- intersect(
  c(
    "own_revenue",
    "own_revenue_pct_gdp_gsdp",
    "revenue_receipts",
    "revenue_receipts_pct_gdp_gsdp",
    "tax_revenue",
    "tax_revenue_pct_gdp_gsdp",
    "central_transfers",
    "central_transfers_pct_gdp_gsdp",
    "health_expenditure",
    "education_expenditure",
    "revenue_expenditure",
    "revenue_expenditure_pct_gdp_gsdp",
    "capital_expenditure",
    "capital_expenditure_pct_gdp_gsdp"
  ),
  names(panel_data)
)

remaining_zero_log <- panel_data |>
  select(state, year, all_of(core_revenue_vars)) |>
  pivot_longer(
    cols = all_of(core_revenue_vars),
    names_to = "variable",
    values_to = "value"
  ) |>
  filter(value == 0) |>
  mutate(
    reason = "Exact-zero value treated as missing (implausible for an operating state)"
  )

cat(
  "\n--- Data-quality fix 2: remaining exact zeros in revenue/expenditure variables ---\n"
)
cat(
  "Recoding",
  nrow(remaining_zero_log),
  "further state-year-variable cells from 0 to NA:\n"
)
if (nrow(remaining_zero_log) > 0) {
  print(remaining_zero_log |> count(state))
}

panel_data <- panel_data |>
  mutate(across(all_of(core_revenue_vars), ~ na_if(.x, 0)))


# Save the cleaned wide-format panel
write.csv(panel_data, here(clean, "fiscal_panel_clean.csv"), row.names = FALSE)
