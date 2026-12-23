## NOTE: Various versions of ChatGPT assisted with writing code for this project.

library(tidyverse)
library(readxl)
library(here)
library(fastDummies)

dat <- read_excel(here("data", "26-8-10 Dataset.xlsx"),
                        sheet = 1)

# creating dummy variables for categorical vars

dat <- dummy_cols(dat,
                  select_columns = c("Sex", "Education", "Marital_stat", "Ethnicity"))

# coding attention check failures
# and replacing all vals with NA under failure

dat <- dat %>%
  mutate(ATQ_T1_combined = case_when(
    T1_ATQ1 == 4 & T1_ATQ2 == 6 ~ "Pass",
    .default = "Fail"
  ),
  ATQ_T2_combined = case_when(
    T2_ATQ1 == 4 & T2_ATQ2 == 6 ~ "Pass",
    .default = "Fail"
  ),
  ATQ_T3_combined = case_when(
    T3_ATQ1 == 2 & T3_ATQ2 == 4 ~ "Pass",
    .default = "Fail")) %>%
  rename(ATQ_1_T1 = T1_ATQ1,
         ATQ_2_T1 = T1_ATQ2,
         ATQ_1_T2 = T2_ATQ1,
         ATQ_2_T2 = T2_ATQ2,
         ATQ_1_T3 = T3_ATQ1,
         ATQ_2_T3 = T3_ATQ2) %>%
  mutate(across(
    .cols = starts_with("T1"),
    .fns = ~ ifelse(ATQ_T1_combined == "Fail", NA, .x))) %>%
  mutate(across(
    .cols = starts_with("T2"),
    .fns = ~ ifelse(ATQ_T2_combined == "Fail", NA, .x))) %>%
  mutate(across(
    .cols = starts_with("T3"),
    .fns = ~ ifelse(ATQ_T3_combined == "Fail", NA, .x)))

## cleaning ID variables and correcting typos

dat <- dat %>%
  mutate(ID_T1 = str_remove_all(ID_T1, regex("/.*|:.*", dotall = TRUE)),
         ID_T2 = str_remove_all(ID_T2, regex("/.*|:.*", dotall = TRUE)),
         ID_T3 = str_remove_all(ID_T3, regex("/.*|:.*", dotall = TRUE))) %>%
  mutate(ID_T1 = case_when(
    ID_T1 == "139S" ~ "139ES",
    ID_T1 == "216G1" ~ "216GI",
    .default = ID_T1
  ),
  ID_T2 = case_when(
    ID_T2 == "091AU " ~ "091AU",
    ID_T2 == "104AUT" ~ "104AU",
    ID_T2 == "178ES" & ID_T1 == "179ES" ~ "179ES",
    .default = ID_T2
  ),
  ID_T3 = case_when(
    ID_T3 == "212G1" ~ "212GI",
    ID_T3 == "227" ~ "227GI",
    .default = ID_T3
  ))

## construct the scales from indices

dat <- dat %>%
    pivot_longer(cols = c(contains("_RWG_"),
                        contains("_MMDFS_"),
                        contains("_VoG_"),
                        contains("_CWG_"),
                        contains("_DS_"),
                        contains("_BSI_"),
                        contains("_MT_"),
                        contains("_FL_")),
               names_to = c("period", ".value"),
               names_pattern = "^(T\\d+)_(.*)") %>%
  rowwise() %>%
  mutate(repent_index = mean(c(!!!syms(paste0("RWG_", 1:4)))),
         abs_index = mean(c(!!!syms(paste0("RWG_", 5:8)))),
         compassion_index = mean(c(!!!syms(paste0("MMDFS_", c(1,2,4,6))))),
         benev_index = mean(c(!!!syms(paste0("VoG_", 1:5)))),
         comm_index = mean(c(!!!syms(paste0("CWG_",1:12)))),
         DS_index = mean(c(!!!syms(paste0("DS_", 1:5)))),
         anxiety_index = mean(c(!!!syms(paste0("BSI_", c(2,4,6,7,9,12))))),
         depress_index = mean(c(!!!syms(paste0("BSI_", c(1,3,5,8,10,11))))),
         trauma_index = mean(c(!!!syms(paste0("MT_", 1:10)))),
         flourish_index = mean(c(FL_LS,FL_HP,FL_PH,FL_MH,
                                 FL_ML,FL_PL,FL_CR,FL_SR,
                                 FL_PG,FL_DG))
  ) %>%
  pivot_wider(names_from = period,
              values_from = c(starts_with("RWG_"),
                              starts_with("MMDFS_"),
                              starts_with("VoG_"),
                              starts_with("CWG_"),
                              starts_with("DS_"),
                              starts_with("BSI_"),
                              starts_with("MT_"),
                              starts_with("FL_"),
                              ends_with("_index")),
              names_glue  = "{period}_{.value}")

## create missing indicator for whole period

dat <- dat %>%
  mutate(T1_missing = case_when(
    is.na(T1_RWG_1) ~ 1,
    .default = 0
  ),
  T2_missing = case_when(
    is.na(T2_RWG_1) ~ 1,
    .default = 0
  ),
  T3_missing = case_when(
    is.na(T3_RWG_1) ~ 1,
    .default = 0
  ))

## constructing compliance variables

dat <- dat %>%
  mutate(Total_workbook_words = as.numeric(str_remove(Total_workbook_words, ",")),
         Total_time_spent = ifelse(is.na(Total_time_spent), 0, Total_time_spent),
         weak_comp = case_when(
           Total_workbook_words >= 250 & Total_time_spent >= 30 ~ 1,
           .default = 0
          ),
        mod_weak_comp = case_when(
          Total_workbook_words >= 500 & Total_time_spent >= 60 ~ 1,
          .default = 0
          ),
        mod_strong_comp = case_when(
          Total_workbook_words >= 1000 & Total_time_spent >= 120 &
            Workbook_fully_complete == 1 ~ 1,
          .default = 0
          ),
        strong_comp = case_when(
          Total_workbook_words >= 1500 & Total_time_spent >= 180 &
            Workbook_fully_complete == 1 ~ 1,
          .default = 0
          )
        )

dat <- dat %>%
  mutate(treat = case_when(
    Treat_condition == 1 ~ 1,
    Treat_condition == 2 ~ 0,
    .default = NA
  ))

dat <- dat %>%
  mutate(denom_clean = case_when(
    str_detect(Denom, regex("katolik|katholik|khatolik|baptis", ignore_case = TRUE)) ~ "Catholic",
    str_detect(Denom, regex("protestan|prostestan|potestan|karismatik|kharismatik|kalvinis|advent|pentakosta|luteran|metodis|reformed", ignore_case = TRUE)) ~ "Protestant",
    .default = "Other"
  )) 


dat <- dat %>%
  mutate(pro_dummy = ifelse(denom_clean == "Protestant", 1, 0))

comp_vars <- c(
  "strong_comp", "mod_strong_comp",
  "mod_weak_comp", "weak_comp"
)

dat <- dat %>%
  mutate(
    across(
      all_of(comp_vars),
      ~ if_else(
        coalesce(T2_missing == 0 & treat == 0, FALSE),
        1,
        .x
      ),
      .names = "{.col}_fb"
    )
  )

  
##  
saveRDS(dat, here("data", "tidy_data.rds"))

