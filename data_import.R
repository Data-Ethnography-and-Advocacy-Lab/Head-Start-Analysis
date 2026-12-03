library(tidycensus)
library(tidyverse)
library(scales)
library(readxl)
library(ipumsr)


OS <- .Platform$OS.type

if (OS == "unix"){
  temp_path <- "data/" # MAC file path
} else if (OS == "windows"){
  temp_path <- "..\\Head-Start-Analysis\\data\\" # windows file path
} else {
  print("ERROR: OS could not be identified")
}

# PIR

pir_import_a <- function(year) {
  
  filename <- paste0(temp_path, "pir_export_", year, ".xlsx")
  var
  pir_data <- read_excel(filename, sheet = 1, skip = 1)
  if (year == 2026) {
    pir_data <- pir_data |>
      rename(A.27 = A.29)
  }
  pir_data <- pir_data |>
    mutate(pir_year = year) |>
    select(pir_year, 
           Region:City, 
           total_cum_enrollment =  A.10.g, 
           homeless_eligibility = A.13.d, 
           dll = A.27) |>
    filter(Region != "Totals")
}

pir_import_b <- function(year) {
  
  filename <- paste0(temp_path, "pir_export_", year, ".xlsx")
  var
  pir_data <- read_excel(filename, sheet = 2, skip = 1)
  if(year == 2026) {
    pir_data <- pir_data |>
      rename(B.14 = B.15)
  }
  pir_data <- pir_data |>
    mutate(pir_year = year) |>
    select(pir_year, 
           Region:City, 
           dll_teachers = B.14, 
           prek_classroom_teachers = `B.3-1`, 
           prek_assistant_teachers = `B.3-2`, 
           inf_tod_classroom_teachers = B.6, 
           home_visitors = B.8, 
           fcc_providers = B.9, 
           total_hs_staff = `B.1-1`) |>
    filter(Region != "Totals")
}

pir_import_c <- function(year) {
  filename <- paste0(temp_path, "pir_export_", year, ".xlsx")
  pir_data <- read_excel(filename, sheet = 3, skip = 1)
  pir_data <- pir_data |>
    mutate(pir_year = year) |>
    filter(Region != "Totals")
  
  if(year %in% c(2021:2022)) {
    pir_data <-
      pir_data |>
      select(-C.48, -C.24.a.2) |>
      rename(C.48 = C.47,
             C.47 = C.46,
             C.22 = C.21,
             C.22.a = C.21.a,
             C.22.a.1 = C.21.a.1,
             C.22.b = C.21.b,
             C.23.a = C.22.a,
             C.23.b = C.22.b,
             C.23.c = C.22.c,
             C.23.d = C.22.d,
             C.24 = C.23,
             C.24.a.2 = C.23.a.2,
             C.24.b = C.23.b,
             C.25 = C.24,
             C.25.b = C.24.b)
  }   
  
  pir_data <-
    pir_data |>
    select(pir_year, 
           Region:City, 
           homeless_families = C.47, 
           homeless_children = C.48,
           idea_referred = C.22, 
           idea_evaluated = C.22.a, 
           idea_diagnosed = C.22.a.1, 
           idea_not_evaluated = C.22.b,
           assigned_rti = C.23.a, 
           parent_refused = C.23.b, 
           evaluation_pending = C.23.c, 
           other_reason = C.23.d,
           iep = C.24, 
           iep_eligible_during_enrollment = C.24.a.2, 
           iep_eligible_not_services = C.24.b,
           ifsp = C.25, 
           ifsp_eligible_not_services = C.25.b) 
}

year <- c(2021:2026)


pir_a <- map_df(year, pir_import_a)
pir_b <- map_df(year, pir_import_b)
pir_c <- map_df(year, pir_import_c)

pir_list <- list(pir_a, pir_b, pir_c)

combined_pir <- pir_list |>
  reduce(full_join, by = colnames(pir_a)[1:9]) |>
  filter(!State %in% c("AS", "GU", "MP", "PW", "VI"))

territories_pir <- pir_list |>
  reduce(full_join, by = colnames(pir_a)[1:9]) |>
  filter(State %in% c("AS", "GU", "MP", "PW", "VI"))

rm(year, pir_a, pir_b, pir_c, pir_list)

# Child Pop

child_pop <- read_excel(paste0(temp_path, "child_pop_state_age.xlsx"), .name_repair = make.names) |>
  mutate(TimeFrame = as.numeric(TimeFrame),
         Data = as.numeric(Data),
         Location = toupper(Location)) |>
  filter(LocationType != "Nation" & 
           Single.Age %in% c("<1", "1", "2", "3", "4", "5") &
           TimeFrame %in% c(2021:2025)) 

# Homeless

ed_homeless <- read_csv(paste0(temp_path, "ed_express_homeless_21_24.csv"), name_repair = make.names)
ed_totals_22 <- read_csv(paste0(temp_path, "ccd_sea_052_2122_l_1a_071722.csv"))
ed_totals_23 <- read_csv(paste0(temp_path, "ccd_sea_052_2223_l_1a_083023.csv"))
ed_totals_24 <- read_csv(paste0(temp_path, "ccd_sea_052_2324_l_1a_073124.csv"))
ed_totals_25 <- read_csv(paste0(temp_path, "ccd_sea_052_2425_l_1a_073025.csv"))

ed_totals <- rbind(ed_totals_22,
                   ed_totals_23,
                   ed_totals_24,
                   ed_totals_25)

rm(ed_totals_22, ed_totals_23, ed_totals_24, ed_totals_25)

# Disability

## Child Population Statistics: https://datacenter.aecf.org/data/tables/100-child-population-by-single-age?loc=1&loct=1#detailed/1/any/false/1096/42,43,44,45/418
## Ages 3-5 IDEA Statistics: https://data.ed.gov/dataset/idea-section-618-data-products-static-tables-part-b-count-environ-table2
## Ages 0-2 IDEA Statistics: https://data.ed.gov/dataset/idea-section-618-data-products-static-tables-part-c-child-count-and-settings-table-1/resources?resource=f28a5f96-d3b5-4fb7-af87-413e9be64e47


idea_files <- tribble(
  ~YEAR_END, ~partc, ~partb,
  2021, "2021-cchildcountandsettings-1.xlsx", "2021-bchildcountandedenvironment-2.xlsx",
  2022, "2122-cchildcountandsettings-1.xlsx", "2122-bchildcountandedenvironment-2.xlsx",
  2023, "2223-cchildcountandsettings-1.xlsx", "2223-bchildcountandedenvironment-2.xlsx",
  2024, "2324-cchildcountandsettings-1.xlsx", "2324-bchildcountandedenvironment-2.xlsx",
  2025, "2425-cchildcountandsettings-1.xlsx", "2425-bchildcountandedenvironment-2.xlsx")

num_dash <- function(x) suppressWarnings(as.numeric(na_if(as.character(x), "-")))

read_partc <- function(year_end, file) {
  read_excel(paste0(temp_path, file), skip = 8, .name_repair = make.names) |>
    transmute(STATENAME = State,
              YEAR_END = year_end,
              IDEA_PARTC_0_2 = num_dash(`Number.served.birth.through.2.years`))
}

read_partb <- function(year_end, file) {
  raw <- read_excel(paste0(temp_path, file), skip = 8, .name_repair = make.names)
  disab_col <- names(raw)[str_detect(names(raw), "^All.disabilities")]
  raw |>
    transmute(STATENAME = State,
              YEAR_END = year_end,
              IDEA_PARTB_3_5 = num_dash(.data[[disab_col]]))
}

idea_partc <- map2_df(idea_files$YEAR_END, idea_files$partc, read_partc)
idea_partb <- map2_df(idea_files$YEAR_END, idea_files$partb, read_partb)

idea_disability <- full_join(idea_partc, idea_partb,
                             by = c("STATENAME", "YEAR_END")) |>
  mutate(STATENAME = toupper(STATENAME),
         IDEA_DISABLED_0_5 = IDEA_PARTC_0_2 + IDEA_PARTB_3_5) |>
  filter(!is.na(STATENAME))

rm(idea_partc, idea_partb, idea_files)

# DLL

acs1_years <- list(2024, 2023, 2022, 2021)

## Adding data from ACS B16007
eo5_17 <- map_dfr(
  acs1_years,
  ~ get_acs(
    geography = "state", 
    variables = "B16007_003", 
    year = .x, 
    survey = "acs1"),
  .id = "YEAR")

total5_17 <- map_dfr(
  acs1_years,
  ~ get_acs(
    geography = "state", 
    variables = "B16007_002", 
    year = .x, 
    survey = "acs1"),
  .id = "YEAR")

non_e_517 <- eo5_17 |> 
  left_join(total5_17 |> 
              select(YEAR, GEOID, NAME, TOTALPOP = estimate), 
            by = c("YEAR", "GEOID", "NAME")) |> 
  rename(ENG_ONLY = estimate) |> 
  mutate(
    NON_E_POP = TOTALPOP - ENG_ONLY,
    PERCENT_NON_E_5_17 = NON_E_POP / TOTALPOP,
    YEAR = case_match(
      as.integer(YEAR),
      1 ~ 2024,
      2 ~ 2023,
      3 ~ 2022,
      4 ~ 2021))

rm(eo5_17, total5_17, acs1_years)

# DLL Teachers

acs1_years <- c(2021, 2022, 2023, 2024)

pums_recoded_2024 <- read_csv(paste0(temp_path, "pums_recoded_2024.csv"), 
                              name_repair = make.names) |>
  mutate(YEAR = 2024)
pums_recoded_2023 <- read_csv(paste0(temp_path, "pums_recoded_2023.csv"), 
                              name_repair = make.names) |>
  mutate(YEAR = 2023)
pums_recoded_2022 <- read_csv(paste0(temp_path, "pums_recoded_2022.csv"), 
                              name_repair = make.names) |>
  rename(STATE = ST,
         STATE_label = ST_label) |>
  mutate(YEAR = 2022)
pums_recoded_2021 <- read_csv(paste0(temp_path, "pums_recoded_2021.csv"), 
                              name_repair = make.names) |>
  rename(STATE = ST,
         STATE_label = ST_label) |>
  mutate(YEAR = 2021)

#pums_recoded_2024 <- get_pums(
# variables = c("OCCP", "LANX"),
# state = "all",
# survey = "acs1",
# year = 2024,
# recode = TRUE
#)

#pums_recoded_2023 <- get_pums(
#  variables = c("OCCP", "LANX"),
#  state = "all",
#  survey = "acs1",
# year = 2023,
# recode = TRUE
#)

#pums_recoded_2022 <- get_pums(
# variables = c("OCCP", "LANX"),
# state = "all",
# survey = "acs1",
#  year = 2022,
#  recode = TRUE
#)

#pums_recoded_2021 <- get_pums(
#  variables = c("OCCP", "LANX"),
#  state = "all",
#  survey = "acs1",
#  year = 2021,
#  recode = TRUE
#)

ddi <- read_ipums_ddi("data/usa_00001.xml")
pr_pums <- read_ipums_micro(ddi) |>
  rename(PWGTP = PERWT) |>
  mutate(LANX = case_when(SPEAKENG == 0 ~ ".5",
                          SPEAKENG == 3 ~ "2",
                          SPEAKENG == 1 ~ "1",
                          SPEAKENG == 4 ~ "1",
                          SPEAKENG == 5 ~ "1",
                          SPEAKENG == 6 ~ "1"),
         LANX_label = case_when(LANX == ".5" ~ "N/A or blank",
                                LANX == "1" ~ "Yes, speaks another language",
                                LANX == "2" ~ "No, speaks only English"),
         STATE = "72",
         STATE_label = "Puerto Rico/PR") |>
  filter(OCC == 2300 | OCC == 4600) |>
  group_by(YEAR, STATE_label) |>
  summarize(TOTAL_TEACHERS = sum(PWGTP),
            TOTAL_DLL_TEACHERS = sum(PWGTP[LANX == 1]),
            STATEWIDE_PROP_DLL_TEACHERS = TOTAL_DLL_TEACHERS/TOTAL_TEACHERS * 100)

pums_dll_teachers <- rbind(pums_recoded_2024,
              pums_recoded_2023,
              pums_recoded_2022,
              pums_recoded_2021) |>
  filter(OCCP == 2300 | OCCP == 4600) |>
  group_by(YEAR, STATE_label) |>
  summarize(TOTAL_TEACHERS = sum(PWGTP),
            TOTAL_DLL_TEACHERS = sum(PWGTP[LANX == 1]),
            STATEWIDE_PROP_DLL_TEACHERS = TOTAL_DLL_TEACHERS/TOTAL_TEACHERS * 100) |>
  rbind(pr_pums)

rm(acs1_years, 
   pums_recoded_2021, 
   pums_recoded_2022, 
   pums_recoded_2023, 
   pums_recoded_2024,
   pr_pums,
   ddi)