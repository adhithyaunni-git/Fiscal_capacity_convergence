# Set up =============
pacman::p_load(
  here,
  readxl,
  janitor,
  dplyr,
  tidyr,
  stringr,
  constructive,
  datapasta,
  tibble,
  readr
)
source(here("codes", "00-settings.R"))

# Load data ====
inter_data <- read.csv(here(inter, "state_finances_inter.csv"))

inter_data <- inter_data |>
  clean_names() |>
  mutate(
    description = if_else(
      is.na(description),
      paste0(lag(description), "_%GSDP/GDP"),
      description
    )
  )

# Load Data to remove
null_rows <- read_excel(
  here(raw, "State Finances - Key Fiscal Indicators.xlsx"),
  sheet = "null_columns"
)

# remove these rows
inter_data <- inter_data |>
  filter(!description %in% null_rows$columns)

#try pivotting
inter_data <- inter_data |>
  select(-c(1:2)) |>
  pivot_wider(
    names_from = description,
    values_from = -1
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = c("state", "year", "variable"),
    names_pattern = "^(.*?)_(\\d{4})_(.*)$"
  )

# Create state name mapping ====
cat("\nCreating state name mapping...\n")

state_mapping <- tribble(
  ~state_code  , ~state_name         ,
  "ap"         , "Andhra Pradesh"    ,
  "ar"         , "Arunachal Pradesh" ,
  "as"         , "Assam"             ,
  "br"         , "Bihar"             ,
  "ch"         , "Chhattisgarh"      ,
  "ga"         , "Goa"               ,
  "gj"         , "Gujarat"           ,
  "hr"         , "Haryana"           ,
  "hp"         , "Himachal Pradesh"  ,
  "jh"         , "Jharkhand"         ,
  "ka"         , "Karnataka"         ,
  "kl"         , "Kerala"            ,
  "mp"         , "Madhya Pradesh"    ,
  "mh"         , "Maharashtra"       ,
  "mn"         , "Manipur"           ,
  "ml"         , "Meghalaya"         ,
  "mz"         , "Mizoram"           ,
  "nl"         , "Nagaland"          ,
  "od"         , "Odisha"            ,
  "pb"         , "Punjab"            ,
  "rj"         , "Rajasthan"         ,
  "sk"         , "Sikkim"            ,
  "tn"         , "Tamil Nadu"        ,
  "ts"         , "Telangana"         ,
  "tr"         , "Tripura"           ,
  "up"         , "Uttar Pradesh"     ,
  "uk"         , "Uttarakhand"       ,
  "wb"         , "West Bengal"       ,
  "all_states" , "All States"
)

# Save state mapping
write_csv(state_mapping, here(raw, "state_name_mapping.csv"))

# write panel data
write.csv(inter_data, here(inter, "state_finances_panel.csv"))
