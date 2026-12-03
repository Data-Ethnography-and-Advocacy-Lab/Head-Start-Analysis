library(tidyverse)
library(readxl)

source("data_import.R")

## Create shared key (combined_pir uses 2-letter ST, IDEA uses full name
st_xwalk <- tibble(ST = state.abb, STATENAME = toupper(state.name)) |>
  add_row(ST = "DC", STATENAME = "DISTRICT OF COLUMBIA") |>
  add_row(ST = "PR", STATENAME = "PUERTO RICO")

pop_under_5 <- child_pop |>
  group_by(Location, TimeFrame) |>
  summarize(POPULATION_UNDER_5 = sum(Data), .groups = "drop")

# Homelessness

hs_homeless_by_state <-
  combined_pir |>
  group_by(pir_year, State) |>
  summarize(TOTAL_HS_ENROLL = sum(total_cum_enrollment, na.rm = TRUE), 
            TOTAL_HS_HOMELESS_ENROLL = sum(homeless_children, na.rm = TRUE),
            HS_HOMELESS_NA = sum(is.na(homeless_children)),
            HS_PROGRAMS = n(),
            PERCENT_HS_ENROLL_HOMELESS = TOTAL_HS_HOMELESS_ENROLL / TOTAL_HS_ENROLL * 100) |>
  left_join(st_xwalk, by = c("State" = "ST"))

ed_homeless_grade_1 <- ed_homeless |>
  select(1:2, 8:9, 15) |>
  filter(Age.Grade == "Grade 1")

ed_homeless_young <- ed_homeless |>
  mutate(Age.Grade = tolower(Age.Grade)) |>
  unite(col = "Indicator", Age.Grade, Data.Group, sep = " - ") |>
  filter(Indicator %in% c("age 3 through 5 (not kindergarten) - 655",
                          "age birth through 5 (not kindergarten) - 818")) |>
  select(1:2, 7:9) |>
  mutate(YEAR_END = str_extract(School.Year, "(?<=-).*"),
         YEAR_END = as.numeric(YEAR_END))

ed_homeless_char <- ed_homeless |>
  select(1:2, 8:9, 14) |>
  filter(Characteristics %in% c("Doubled-up", "Hotels/motels", "Shelters transitional housing", "Unsheltered")) |>
  mutate(Value = as.numeric(Value)) |>
  group_by(School.Year, State) |>
  mutate(TOTAL_HOMELESS_ST_YR = sum(Value)) |>
  ungroup() |>
  mutate(PERCENT_CHAR_ST_YR = Value/TOTAL_HOMELESS_ST_YR) |>
  mutate(YEAR_END = str_extract(School.Year, "(?<=-).*"),
         YEAR_END = as.numeric(YEAR_END))

ed_homeless_by_age <- ed_totals |>
  filter(GRADE == "Grade 1" & TOTAL_INDICATOR == "Subtotal 4 - By Grade") |>
  left_join(ed_homeless_grade_1, by = c("SCHOOL_YEAR" = "School.Year", "STATENAME" = "State" )) |>
  mutate(Value = as.numeric(Value),
         PERCENT_HOMELESS_GRADE_1 = Value/STUDENT_COUNT) |>
  mutate(YEAR_END = str_extract(SCHOOL_YEAR, "(?<=-).*"),
         YEAR_END = as.numeric(YEAR_END)) |>
  left_join(child_pop, by = c("YEAR_END" = "TimeFrame", "STATENAME" = "Location")) |>
  rename(TOTAL_HOMELESS_GRADE_1 = Value,
         POPULATION_BY_AGE = Data) |>
  mutate(TOTAL_HOMELESS_BY_AGE = round(PERCENT_HOMELESS_GRADE_1 * POPULATION_BY_AGE, 0)) |>
  select(-RACE_ETHNICITY, -SEX, -c(TOTAL_INDICATOR:Data.Description), -Age.Grade, -LocationType, -DataFormat)

ed_homeless_under_5 <- ed_homeless_by_age |>
  group_by(STATENAME, YEAR_END, ST) |>
  summarize(
    POPULATION_UNDER_5 = sum(POPULATION_BY_AGE),
    HOMELESS_UNDER_5_GRADE_1 = sum(TOTAL_HOMELESS_BY_AGE)) |>
  ungroup() |>
  mutate(PERCENT_UNDER_5_HOMELESS = HOMELESS_UNDER_5_GRADE_1 / POPULATION_UNDER_5 * 100) |>
  left_join(ed_homeless_young, by = c("STATENAME" = "State", "YEAR_END" = "YEAR_END")) |>
  mutate(PIVOT_COL_NAME = case_when(Indicator == "age 3 through 5 (not kindergarten) - 655" ~ "HOMELESS_3_5_655", 
                                    Indicator == "age birth through 5 (not kindergarten) - 818" ~ "HOMELESS_0_5_818")) |>
  select(-Indicator, -Data.Description) |>
  pivot_wider(names_from = PIVOT_COL_NAME,
              values_from = Value) |>
  select(-STATENAME) |>
  full_join(hs_homeless_by_state, 
            by = c("ST" = "State", "YEAR_END" = "pir_year")) |>
  mutate(PERCENT_HOMELESS_POP_HS = TOTAL_HS_HOMELESS_ENROLL/HOMELESS_UNDER_5_GRADE_1 * 100)

ed_homeless_under_5_char <- ed_homeless_under_5 |>
  left_join(ed_homeless_char |> 
              select(2, 5, 7, 8), 
            by = c("STATENAME" = "State", "YEAR_END" = "YEAR_END")) |>
  mutate(TOTAL_CHAR_UNDER_5 = HOMELESS_UNDER_5_GRADE_1 * PERCENT_CHAR_ST_YR)

rm(ed_homeless, 
   hs_homeless_by_state, 
   ed_homeless_grade_1, 
   ed_homeless_young, 
   ed_homeless_by_age, 
   ed_totals, 
   ed_homeless_char)

# Disability 

hs_disability_by_state <-
  combined_pir |>
  group_by(pir_year, State) |>
  summarize(TOTAL_HS_ENROLL = sum(total_cum_enrollment, na.rm = TRUE),
            HS_IEP = sum(iep, na.rm = TRUE) - sum(iep_eligible_not_services, na.rm = TRUE),
            HS_IFSP = sum(ifsp, na.rm = TRUE) - sum(ifsp_eligible_not_services, na.rm = TRUE),
            HS_DISABLED = HS_IEP + HS_IFSP,
            HS_PROGRAMS = n(),
            PERCENT_HS_DISABLED = HS_DISABLED / TOTAL_HS_ENROLL * 100,
            .groups = "drop") |>
  left_join(st_xwalk, by = c("State" = "ST"))

## Merged frame for analysis
disability_under_5 <-
  idea_disability |>
  left_join(st_xwalk, by = "STATENAME") |>
  left_join(pop_under_5,
            by = c("STATENAME" = "Location", "YEAR_END" = "TimeFrame")) |>
  select(-STATENAME) |>
  full_join(hs_disability_by_state,
            by = c("ST" = "State", "YEAR_END" = "pir_year")) |>
  mutate(STATEWIDE_PROP_DISABLED = IDEA_DISABLED_0_5 / POPULATION_UNDER_5 * 100,
         HS_SHARE_OF_STATE = HS_DISABLED / IDEA_DISABLED_0_5 * 100)

rm(idea_disability, hs_disability_by_state)

# DLL

hs_dll_by_state <-
  combined_pir |>
  group_by(pir_year, State) |>
  summarize(TOTAL_HS_ENROLL = sum(total_cum_enrollment, na.rm = TRUE), 
            HS_DLL = sum(dll, na.rm = TRUE),
            PERCENT_HS_DLL = HS_DLL / TOTAL_HS_ENROLL * 100) |>
  left_join(st_xwalk, by = c("State" = "ST"))

dll_under_5 <-
  non_e_517 |>
  select(YEAR, STATENAME = NAME, PERCENT_NON_E_5_17) |>
  mutate(STATENAME = toupper(STATENAME)) |>
  left_join(pop_under_5, by = c("STATENAME" = "Location", "YEAR" = "TimeFrame")) |>
  mutate(TOTAL_DLL_UNDER_5 = round(PERCENT_NON_E_5_17 * POPULATION_UNDER_5, 0)) |>
  full_join(hs_dll_by_state,
            by = c("STATENAME" = "STATENAME", "YEAR" = "pir_year")) |>
  rename(ST = State) |>
  mutate(STATEWIDE_PROP_DLL = TOTAL_DLL_UNDER_5 / POPULATION_UNDER_5 * 100,
         HS_SHARE_OF_STATE = HS_DLL / TOTAL_DLL_UNDER_5 * 100)

rm(non_e_517, hs_dll_by_state)

hs_dll_teachers_by_state <-
  combined_pir |>
  group_by(pir_year, State) |>
  summarize(HS_DLL_TEACHERS_STAFF = sum(dll_teachers, na.rm = TRUE),
            total_preschool_classroom = sum(prek_classroom_teachers, na.rm = TRUE),
            total_preschool_asst = sum(prek_assistant_teachers, na.rm = TRUE),
            total_infant_toddler_teacher = sum(inf_tod_classroom_teachers, na.rm = TRUE),
            total_home_visitor = sum(home_visitors, na.rm = TRUE),
            total_FCC = sum(fcc_providers, na.rm = TRUE),
            HS_TEACHERS_STAFF = (total_preschool_classroom + total_preschool_asst + total_infant_toddler_teacher + total_home_visitor + total_FCC),
            PERCENT_HS_DLL_TEACHERS_STAFF = HS_DLL_TEACHERS_STAFF / HS_TEACHERS_STAFF * 100) |>
  select(pir_year, State, HS_DLL_TEACHERS_STAFF, HS_TEACHERS_STAFF, PERCENT_HS_DLL_TEACHERS_STAFF) |>
  left_join(st_xwalk, by = c("State" = "ST"))

dll_teachers <-  
  pums_dll_teachers |>
  mutate(STATENAME = str_remove(STATE_label, "/.*"),
         STATENAME = toupper(STATENAME)) |>
  select(-STATE_label) |>
  full_join(hs_dll_teachers_by_state, 
            by = c("STATENAME" = "STATENAME", "YEAR" = "pir_year")) |>
  mutate(HS_DLL_SHARE_OF_STATE = HS_DLL_TEACHERS_STAFF/TOTAL_DLL_TEACHERS * 100)

rm(pums_dll_teachers, hs_dll_teachers_by_state)

rm(st_xwalk, child_pop, pop_under_5)