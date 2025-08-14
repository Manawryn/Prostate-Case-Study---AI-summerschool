# Install and load necessary packages

library(dplyr)
library(tidyr)
library(lubridate)
library(psych)

# Load the dataset
mydata <- read.csv("DATASET1.csv")

# --- 1. Inspecting the data ---
cat("--- Initial Data Structure ---\n")
str(mydata)
cat("\n--- Initial Data Summary ---\n")
print(summary(mydata))

# --- 2. Transforming variables ---
mydata <- mydata %>%
  mutate(
    civil_status = as.factor(civil_status),
    cancer_family = as.factor(cancer_family),
    metastasis = as.factor(metastasis),
    prostdtfirst = as.Date(prostdtfirst),
    date_met = as.Date(date_met),
    birthdate = as.Date(birthdate)
  )

cat("\n--- Data Structure After Transformation ---\n")
str(mydata)

# --- 3. Checking for missing data ---
cat("\n--- Missing Data Count per Variable ---\n")
mydata %>%
  summarise_all(list(~sum(is.na(.)))) %>%
  print()

summary(mydata)

# --- 4. Calculating Age Variables ---
mydata <- mydata %>%
  mutate(
    age_at_diagnosis = year(as.period(interval(start = birthdate, end = prostdtfirst))),
    age_at_metastasis = if_else(metastasis == 1,
                                year(as.period(interval(start = birthdate, end = date_met))),
                                NA_real_)
  )

# --- 5. Creating the Summary Table ---

# Age at diagnosis
age_diag_summary <- describe(mydata$age_at_diagnosis) %>%
  select(mean, sd) %>%
  mutate(description = "Age at time of PC diagnosis",
         value = paste0(round(mean, 2), " ± ", round(sd, 2))) %>%
  select(description, value)

# Age at metastasis
age_met_summary <- mydata %>%
  filter(metastasis == 1) %>%
  summarise(
    mean_age = mean(age_at_metastasis, na.rm = TRUE),
    sd_age = sd(age_at_metastasis, na.rm = TRUE)
  ) %>%
  mutate(description = "Age at time of metastasis",
         value = paste0(round(mean_age, 2), " ± ", round(sd_age, 2))) %>%
  select(description, value)

# Metastasis summary
metastasis_summary <- mydata %>%
  group_by(metastasis) %>%
  summarise(n = n()) %>%
  mutate(percentage = paste0(n, " (", round(n / sum(n) * 100, 2), "%)")) %>%
  mutate(metastasis = recode(metastasis, `1` = "Yes=1", `0` = "No=0")) %>%
  select(description = metastasis, value = percentage)

# Family cancer history summary
cancer_family_summary <- mydata %>%
  group_by(cancer_family) %>%
  summarise(n = n()) %>%
  mutate(percentage = paste0(n, " (", round(n / sum(n) * 100, 2), "%)")) %>%
  mutate(cancer_family = recode(cancer_family, `1` = "Yes=1", `0` = "No=0")) %>%
  select(description = cancer_family, value = percentage)

# Civil status summary
civil_status_summary <- mydata %>%
  group_by(civil_status) %>%
  summarise(n = n()) %>%
  mutate(percentage = paste0(n, " (", round(n / sum(n) * 100, 2), "%)")) %>%
  mutate(civil_status = recode(civil_status, `1` = "Married or cohabiting = 1", `2` = "Single, divorced or widow = 2")) %>%
  select(description = civil_status, value = percentage)

# Combine all summaries into a final table
summary_table <- bind_rows(
  data.frame(Characteristic = "Age at time of PC diagnosis", Value = age_diag_summary$value),
  data.frame(Characteristic = "Age at time of metastasis", Value = age_met_summary$value),
  data.frame(Characteristic = "Metastasis", Value = "---"),
  data.frame(Characteristic = metastasis_summary$description, Value = metastasis_summary$value),
  data.frame(Characteristic = "Previous cancer in the family", Value = "---"),
  data.frame(Characteristic = cancer_family_summary$description, Value = cancer_family_summary$value),
  data.frame(Characteristic = "Civil status", Value = "---"),
  data.frame(Characteristic = civil_status_summary$description, Value = civil_status_summary$value)
)

cat("\n--- Patients' Characteristics Summary Table ---\n")
print(summary_table)