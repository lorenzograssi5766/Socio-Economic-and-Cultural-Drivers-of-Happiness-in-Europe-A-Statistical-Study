library(dplyr)
library(tidyverse)
library(zoo)
library(naniar)

df <- read.csv("~/Desktop/df2.csv", header=TRUE)
df <- df %>% select(-c(age, gndr))

# Check the structure of the dataset
str(df)

# Convert some variables to numerical 
df <- df %>%
  mutate(
    gni_pc_const2015 = as.numeric(gni_pc_const2015),
    gni_pc_growth = as.numeric(gni_pc_growth),
    health_exp_gdp = as.numeric(health_exp_gdp),
    health_exp_pc_usd = as.numeric(health_exp_pc_usd),
    unemp_adv_ed = as.numeric(unemp_adv_ed),
    unemp_int_ed = as.numeric(unemp_int_ed),
    unemp_total = as.numeric(unemp_total)
  )

str(df)

# Check the existence of missing values 
sum(is.na(df))

# Missing values for each variable
head(miss_var_summary(df), 20)


# Number of missing values per year
df %>%
  group_by(year) %>%
  summarise(
    total_missing = sum(is.na(across(everything()))),  
    total_values  = n() * ncol(.) ,                    
    perc_missing  = 100 * total_missing / total_values 
  )


# Remove the variables that contains more than 20% of NA
threshold <- 0.2
col_na_pct <- colMeans(is.na(df))
df <- df[, col_na_pct <= threshold]


sum(is.na(df))
miss_var_summary(df)

# Numerical columns to interpolate
cols_to_impute <- df %>% 
  select(where(is.numeric))%>% 
  names()

# Interpolate missing values using zoo::na.approx()
df <- df %>%
  group_by(country) %>%
  arrange(essround) %>%
  mutate(across(all_of(cols_to_impute), ~ na.approx(., x = year, na.rm = FALSE, rule = 2))) %>%
  ungroup()

sum(is.na(df))
print(miss_var_summary(df), n=Inf)

# Count missing data per country
df %>%
  group_by(country) %>%
  summarise(
    total_missing = sum(across(where(is.numeric), ~ sum(is.na(.)))),
    total_values  = sum(across(where(is.numeric), ~ n())),
    perc_missing  = total_missing / total_values * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(perc_missing))   


# Count missing data per each row (year and country)
df_missing_per_row <- df %>%
  mutate(
    missing_per_row = rowSums(is.na(.)),
    pct_missing_row = missing_per_row / ncol(df) * 100
  ) %>%
  select(country, year, missing_per_row, pct_missing_row) %>%
  arrange(desc(missing_per_row))


print(df_missing_per_row, n=Inf)

df <- df %>%
  filter(!country %in% c("Czech Republic", "Russia"))


sum(is.na(df))
head(miss_var_summary(df), n=20)

df_clean <- na.omit(df)


write_csv(df_clean,"~/Desktop/df_clean.csv")


