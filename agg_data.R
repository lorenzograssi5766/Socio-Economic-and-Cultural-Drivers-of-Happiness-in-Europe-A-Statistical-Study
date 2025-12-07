library(dplyr)
library(readxl)
library(purr)
library(tidyverse)

setwd("~/Desktop")
media <- read_excel("media_use_and_trust.xlsx")


media_agg <- media %>%
  dplyr::select(-idno) %>%
  dplyr::group_by(essround, year, cntry, country, EU_region) %>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 10, ., NA), na.rm = TRUE)))

politics_1_4 <- read_excel("politics2.xlsx", 
                       sheet = "politics_1_4")

politics_1_4_agg <- politics_1_4%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 4, ., NA), na.rm = TRUE)))


politics_1_5 <- read_excel("politics2.xlsx", 
                           sheet = "politics_1_5")

politics_1_5_agg <- politics_1_5%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 5, ., NA), na.rm = TRUE)))


politics_0_1 <- read_excel("politics2.xlsx", 
                           sheet = "politics_0_1")

politics_0_1_agg <- politics_0_1%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 1, ., NA), na.rm = TRUE)))


politics_0_10 <- read_excel("politics2.xlsx", 
                           sheet = "politics_0_10")

politics_0_10_agg <- politics_0_10%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 10, ., NA), na.rm = TRUE)))


politics_list <- list(
  politics_1_4,
  politics_1_5,
  politics_0_1,
  politics_0_10
)

politics <- reduce(politics_list, ~ left_join(.x, .y, by = c("idno", "essround", "year", "cntry", "country", "EU_region")))


# Crea una lista con tutti i data frame aggregati
politics_agg_list <- list(
  politics_1_4_agg,
  politics_1_5_agg,
  politics_0_1_agg,
  politics_0_10_agg
)

# Unisci tutti i data frame usando le chiavi comuni
politics_agg <- reduce(politics_agg_list, ~ left_join(.x, .y, by = c("essround", "year", "cntry", "country", "EU_region")))


wellbeing_1_3 <- read_excel("wellbeing2.xlsx", 
                            sheet = "wellbeing_1_3")

wellbeing_1_3_agg <- wellbeing_1_3%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 3, ., NA), na.rm = TRUE)))


wellbeing_1_4 <- read_excel("wellbeing2.xlsx", 
                            sheet = "wellbeing_1_4")

wellbeing_1_4_agg <- wellbeing_1_4%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 4, ., NA), na.rm = TRUE)))


wellbeing_1_5 <- read_excel("wellbeing2.xlsx", 
                            sheet = "wellbeing_1_5")

wellbeing_1_5_agg <- wellbeing_1_5%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 5, ., NA), na.rm = TRUE)))


wellbeing_1_7 <- read_excel("wellbeing2.xlsx", 
                            sheet = "wellbeing_1_7")

wellbeing_1_7_agg <- wellbeing_1_7%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 7, ., NA), na.rm = TRUE)))


wellbeing_0_1 <- read_excel("wellbeing2.xlsx", 
                            sheet = "wellbeing_0_1")

wellbeing_0_1_agg <- wellbeing_0_1%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 1, ., NA), na.rm = TRUE)))


wellbeing_0_10 <- read_excel("wellbeing2.xlsx", 
                            sheet = "wellbeing_0_10")

wellbeing_0_10_agg <- wellbeing_0_10%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 10, ., NA), na.rm = TRUE)))


wellbeing_list <- list(
  wellbeing_1_3,
  wellbeing_1_4,
  wellbeing_1_5,
  wellbeing_1_7,
  wellbeing_0_10, 
  wellbeing_0_1
)

wellbeing <- reduce(wellbeing_list, ~ left_join(.x, .y, by = c("idno", "essround", "year", "cntry", "country", "EU_region")))

wellbeing_agg_list <- list(
  wellbeing_1_3_agg,
  wellbeing_1_4_agg,
  wellbeing_1_5_agg,
  wellbeing_1_7_agg,
  wellbeing_0_10_agg, 
  wellbeing_0_1_agg
)

wellbeing_agg <- reduce(wellbeing_agg_list, ~ left_join(.x, .y, by = c("essround", "year", "cntry", "country", "EU_region")))




personal_info_0_200 <- read_excel("personal_info.xlsx", 
                             sheet = "personal_info_0_200")

personal_info_0_200_agg <- personal_info_0_200%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 200, ., NA), na.rm = TRUE)))


personal_info_0_1 <- read_excel("personal_info.xlsx", 
                                  sheet = "personal_info_0_1")

personal_info_0_1_agg <- personal_info_0_1%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 1, ., NA), na.rm = TRUE)))


personal_info_0_76 <- read_excel("personal_info.xlsx", 
                                  sheet = "personal_info_0_76")

personal_info_0_76_agg <- personal_info_0_76%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 76, ., NA), na.rm = TRUE)))


personal_info_list <- list(
  personal_info_0_200,
  personal_info_0_1,
  personal_info_0_76
)

personal_info <- reduce(personal_info_list, ~ left_join(.x, .y, by = c("idno", "essround", "year", "cntry", "country", "EU_region")))


personal_info_agg_list <- list(
  personal_info_0_200_agg,
  personal_info_0_1_agg,
  personal_info_0_76_agg
)

personal_info_agg <- reduce(personal_info_agg_list, ~ left_join(.x, .y, by = c( "essround", "year", "cntry", "country", "EU_region")))



human_values1 <- read_excel("humanvalues.xlsx", 
                                 sheet = "ESS1_ESS10")

human_values2 <- read_excel("humanvalues.xlsx", 
                            sheet = "ESS11")

human_values=bind_rows(human_values1, human_values2)

# ricodifica
human_values[, 7:ncol(human_values)] <- 7 - human_values[, 7:ncol(human_values)]

human_values_agg <- human_values%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 6, ., NA), na.rm = TRUE)))



sociodem_0_1 <- read_excel("sociodemographics.xlsx", 
                            sheet = "socio_0_1")

sociodem_0_1_agg <- sociodem_0_1%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 1, ., NA), na.rm = TRUE)))

sociodem_0_76 <- read_excel("sociodemographics.xlsx", 
                           sheet = "socio_0_76")

sociodem_0_76_agg <- sociodem_0_76%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 76, ., NA), na.rm = TRUE)))


sociodem_0_665 <- read_excel("sociodemographics.xlsx", 
                            sheet = "socio_0_665")

sociodem_0_665_agg <- sociodem_0_665%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 0 & . <= 665, ., NA), na.rm = TRUE)))


sociodem_1_4 <- read_excel("sociodemographics.xlsx", 
                             sheet = "socio_1_4")

sociodem_1_4_agg <- sociodem_1_4%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 4, ., NA), na.rm = TRUE)))


sociodem_1_5 <- read_excel("sociodemographics.xlsx", 
                           sheet = "socio_1_5")

sociodem_1_5_agg <- sociodem_1_5%>%
  dplyr::select(-idno)%>%
  dplyr::group_by(essround, year, cntry, country, EU_region)%>%
  dplyr::summarise(across(where(is.numeric), ~ mean(ifelse(. >= 1 & . <= 5, ., NA), na.rm = TRUE)))

sociodem_list <- list(
  sociodem_0_1,
  sociodem_0_665,
  sociodem_0_76,
  sociodem_1_4,
  sociodem_1_5
)

sociodem <- reduce(sociodem_list, ~ left_join(.x, .y, by = c("idno", "essround", "year", "cntry", "country", "EU_region")))


sociodem_agg_list <- list(
  sociodem_0_1_agg,
  sociodem_0_665_agg,
  sociodem_0_76_agg,
  sociodem_1_4_agg,
  sociodem_1_5_agg
)

sociodem_agg <- reduce(sociodem_agg_list, ~ left_join(.x, .y, by = c( "essround", "year", "cntry", "country", "EU_region")))


rm(list = setdiff(ls(),
                  c("media",
                    "media_agg", 
                    "politics", 
                    "politics_agg",
                    "wellbeing",
                    "wellbeing_agg",
                    "personal_info",
                    "personal_info_agg",
                    "human_values",
                    "human_values_agg", 
                    "sociodem", 
                    "sociodem_agg")))



# Lista dei dataset e dei loro suffissi
df_ess_list <- list(
  media = media,
  politics = politics,
  wellbeing = wellbeing,
  personal_info = personal_info,
  human_values,
  sociodem
)


df_ess <- reduce(df_ess_list, ~ left_join(.x, .y, by = c("idno", "essround", "year", "cntry", "country", "EU_region")))


df_ess_list_agg <- list(
  media_agg,
  politics_agg,
  wellbeing_agg,
  personal_info_agg,
  human_values_agg,
  sociodem_agg
)

df_ess_agg <- reduce(df_ess_list_agg, ~ left_join(.x, .y, by = c( "essround", "year", "cntry", "country", "EU_region")))


df_world_bank=readxl::read_excel("/Users/lorenzograssi/Desktop/Thesis/world_bank_dataset_long2.xlsx",
                                 sheet = "DF")

for (i in colnames(df_world_bank)) {
  print(i)
}

df_owid=readxl::read_excel("/Users/lorenzograssi/Desktop/Thesis/df_our_world_in_data3.xlsx",
                           sheet = "DF")

for (i in colnames(df_owid)) {
  print(i)
}

#df_ess_agg=readxl::read_excel("/Users/lorenzograssi/Desktop/df_ess_agg.xlsx")


df_ess_agg <- df_ess_agg %>%
  mutate(year = as.numeric(year))

df_world_bank <- df_world_bank %>%
  mutate(year = as.numeric(year))

df_owid <- df_owid %>%
  mutate(year = as.numeric(year))


df_ess_agg <- df_ess_agg %>%
  mutate(year = as.character(year)) # converte da double a character

df_world_bank <- df_world_bank %>%
  mutate(year = as.character(year))

df_owid <- df_owid %>%
  mutate(year = as.character(year))

library(stringr)

# Rimuove i caratteri "-", "_", e gli spazi dai nomi delle colonne di df_owid
colnames(df_ess_agg) <- str_replace_all(colnames(df_ess_agg), "[-_ $]", "")


# Rimuove i caratteri "-", "_", e gli spazi dai nomi delle colonne di df_owid
colnames(df_owid) <- str_replace_all(colnames(df_owid), "[-_ $]", "")

# Rimuove i caratteri "-", "_", e gli spazi dai nomi delle colonne di df_world_bank
colnames(df_world_bank) <- str_replace_all(colnames(df_world_bank), "[-_ $]", "")

# Rimuove i caratteri "-", "_", e gli spazi dai nomi delle colonne di df_owid
colnames(df_ess_agg) <- str_replace_all(colnames(df_ess_agg), "[%]", "perc")


# Rimuove i caratteri "-", "_", e gli spazi dai nomi delle colonne di df_owid
colnames(df_owid) <- str_replace_all(colnames(df_owid), "[%]", "perc")

# Rimuove i caratteri "-", "_", e gli spazi dai nomi delle colonne di df_world_bank
colnames(df_world_bank) <- str_replace_all(colnames(df_world_bank), "[%]", "perc")



df <- df_ess_agg %>%
  left_join(df_world_bank, by = c("essround", "year", "cntry", "country", "EUregion")) %>%
  left_join(df_owid,       by = c("essround", "year", "cntry", "country", "EUregion"))


write_csv(df, "/Users/lorenzograssi/Desktop/df.xlsx")
write_csv(df_ess, "/Users/lorenzograssi/Desktop/df_ess.xlsx")
write_csv(df_ess_agg, "/Users/lorenzograssi/Desktop/df_ess_agg.xlsx")

combined_colnames <- sort(unique(c(colnames(df_owid), colnames(df_world_bank))))








