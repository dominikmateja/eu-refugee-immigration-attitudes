# CONTACT OR CONFLICT?
# Ukrainian Refugee Exposure and Age-Differentiated Immigration Attitudes Across EU Member States

# Dominik S. Mateja
# Course: IAFF 6501, Quantitative Analysis for International Affairs Professionals
# George Washington University, Elliott School of International Affairs

# RESEARCH QUESTION:
# Does higher Ukrainian refugee exposure amplify negative immigration attitudes more strongly among younger cohorts than among older cohorts in the EU?

# DATA SOURCES:
#   1. European Social Survey (ESS) Round 11 (2023/24)
#   2. UNHCR Refugee Data Finder (2023)
#   3. World Bank World Development Indicators (2023)

# 1. SETUP: Load required packages
# Run install.packages("<name>") first for any package not yet installed.

library(haven)       # Read SPSS files (.sav)
library(tidyverse)   # Data manipulation and ggplot2
library(ggplot2)     # Visualization
library(readxl)      # Read Excel files
library(wbstats)     # World Bank API
library(lme4)        # Multilevel modeling (loaded for a planned country-level
library(lmerTest)    #   random-effects extension; not yet fit in this version)
library(readr)       # Read CSV files

# 2. DEFINE COUNTRY LISTS
# 27 EU member states with both ISO-2 (for ESS) and ISO-3 (for World Bank)

eu_iso2 <- c("AT","BE","BG","HR","CY","CZ","DK","EE","FI",
             "FR","DE","GR","HU","IE","IT","LV","LT","LU",
             "MT","NL","PL","PT","RO","SK","SI","ES","SE")

eu_iso3 <- c("AUT","BEL","BGR","HRV","CYP","CZE","DNK","EST","FIN",
             "FRA","DEU","GRC","HUN","IRL","ITA","LVA","LTU","LUX",
             "MLT","NLD","POL","PRT","ROU","SVK","SVN","ESP","SWE")

# 3. LOAD DATA
# Individual-level survey data on immigration attitudes.
# Expects ESS11e04_1.csv and persons_of_concern.csv in a local data/ folder;
# run this script from the project root, or edit the paths below.
ESS11e04_1 <- read_csv("data/ESS11e04_1.csv")

# UNHCR refugee population data (Ukrainian refugees by host country)
persons_of_concern <- read_csv("data/persons_of_concern.csv")

# Quick inspection
table(ESS11e04_1$cntry)        # Confirm country coverage
names(persons_of_concern)      # Confirm UNHCR column structure

# 4. PULL WORLD BANK DATA
# Country-level controls: unemployment, population, GDP per capita

unemployment <- wb_data("SL.UEM.TOTL.ZS", country = eu_iso3,
                        start_date = 2023, end_date = 2023)

population <- wb_data("SP.POP.TOTL", country = eu_iso3,
                      start_date = 2023, end_date = 2023)

gdp_percap <- wb_data("NY.GDP.PCAP.CD", country = eu_iso3,
                      start_date = 2023, end_date = 2023)

# 5. CLEAN ESS DATA
# - Filter to EU member states and adults aged 20+
# - Remove non-response codes (7, 8, 9 for attitudes; 77, 88, 99 for scales)
# - Build composite immigration attitude index (DV)
# - Create binary and ordinal age variables (IV)
# - Add ISO-3 country code for merging

df <- ESS11e04_1 %>%
  filter(cntry %in% eu_iso2,
         agea >= 20 & agea <= 100) %>%
  mutate(
    # Set non-response codes to NA on the three immigration attitude items
    imsmetn = ifelse(imsmetn %in% c(7, 8, 9), NA, imsmetn),
    imdfetn = ifelse(imdfetn %in% c(7, 8, 9), NA, imdfetn),
    impcntr = ifelse(impcntr %in% c(7, 8, 9), NA, impcntr),

    # Set non-response codes to NA on control variables
    lrscale = ifelse(lrscale %in% c(77, 88, 99), NA, lrscale),
    eduyrs  = ifelse(eduyrs  %in% c(77, 88, 99), NA, eduyrs),
    gndr    = ifelse(gndr    %in% c(9), NA, gndr),

    # DEPENDENT VARIABLE: composite of three ESS immigration items
    # Higher score = more negative attitudes (1 = most open, 4 = most restrictive)
    immig_neg = rowMeans(pick(imsmetn, imdfetn, impcntr), na.rm = TRUE),

    # INDEPENDENT VARIABLE 1 (binary): used for the initial robustness check
    age_cohort = factor(
      case_when(agea >= 20 & agea <= 40 ~ "young",
                agea > 40                ~ "older"),
      levels = c("older", "young")
    ),

    # INDEPENDENT VARIABLE 2 (ordinal, four ordered groups): main specification
    age_group = factor(
      case_when(agea >= 20 & agea <= 30 ~ "20-30",
                agea >= 31 & agea <= 40 ~ "31-40",
                agea >= 41 & agea <= 55 ~ "41-55",
                agea > 55               ~ "55+"),
      levels = c("20-30", "31-40", "41-55", "55+")
    ),

    # ISO-3 country code for merging to UNHCR and World Bank data
    iso3 = recode(cntry,
                  AT="AUT", BE="BEL", BG="BGR", HR="HRV", CY="CYP",
                  CZ="CZE", DK="DNK", EE="EST", FI="FIN", FR="FRA",
                  DE="DEU", GR="GRC", HU="HUN", IE="IRL", IT="ITA",
                  LV="LVA", LT="LTU", LU="LUX", MT="MLT", NL="NLD",
                  PL="POL", PT="PRT", RO="ROU", SK="SVK", SI="SVN",
                  ES="ESP", SE="SWE")
  )

glimpse(df)

# 6. CALCULATE REFUGEE EXPOSURE
# Ukrainian refugees per 1,000 residents in each host country

refugee_exposure <- persons_of_concern %>%
  rename(iso3       = `Country of Asylum ISO`,
         n_refugees = Refugees) %>%
  left_join(population %>% select(iso3c, SP.POP.TOTL),
            by = c("iso3" = "iso3c")) %>%
  mutate(refugees_per1000 = (n_refugees / SP.POP.TOTL) * 1000) %>%
  select(iso3, refugees_per1000)

# 7. MERGE COUNTRY-LEVEL CONTROLS AND BUILD FINAL DATASET

country_controls <- unemployment %>%
  select(iso3c, SL.UEM.TOTL.ZS) %>%
  left_join(gdp_percap %>% select(iso3c, NY.GDP.PCAP.CD),
            by = "iso3c") %>%
  rename(iso3         = iso3c,
         unemployment = SL.UEM.TOTL.ZS,
         gdp_percap   = NY.GDP.PCAP.CD)

df_final <- df %>%
  left_join(refugee_exposure, by = "iso3") %>%
  left_join(country_controls, by = "iso3")

# Sanity checks
glimpse(df_final)
summary(df_final$refugees_per1000)
summary(df_final$immig_neg)        # Should range from 1 to 4
summary(df_final$lrscale)          # Should range from 0 to 10

# 8. MODEL 1: BINARY AGE COHORT (initial specification)
model <- lm(immig_neg ~ age_cohort * refugees_per1000 +
              unemployment + gdp_percap +
              lrscale + eduyrs + gndr,
            data = df_final)

summary(model)

# 9. MODEL 2: ORDINAL AGE GROUP (main specification)
# Treats age as four ordered groups; 20-30 is the reference category
model_ordinal <- lm(immig_neg ~ age_group * refugees_per1000 +
                      unemployment + gdp_percap +
                      lrscale + eduyrs + gndr,
                    data = df_final)

summary(model_ordinal)

# 10. INTERACTION PLOT (ordinal model)
# Predicted negative attitudes by refugee exposure for each age group
plot_data_ordinal <- expand.grid(
  refugees_per1000 = seq(min(df_final$refugees_per1000, na.rm = TRUE),
                         max(df_final$refugees_per1000, na.rm = TRUE),
                         length.out = 100),
  age_group    = c("20-30", "31-40", "41-55", "55+"),
  unemployment = mean(df_final$unemployment, na.rm = TRUE),
  gdp_percap   = mean(df_final$gdp_percap,   na.rm = TRUE),
  lrscale      = mean(df_final$lrscale,      na.rm = TRUE),
  eduyrs       = mean(df_final$eduyrs,       na.rm = TRUE),
  gndr         = mean(df_final$gndr,         na.rm = TRUE)
)

plot_data_ordinal$predicted <- predict(model_ordinal, newdata = plot_data_ordinal)

ggplot(plot_data_ordinal, aes(x = refugees_per1000,
                              y = predicted,
                              color = age_group,
                              linetype = age_group)) +
  geom_line(linewidth = 1.2) +
  labs(
    title    = "Refugee Exposure Effect by Age Group",
    subtitle = "Four age cohorts across EU Member States",
    x        = "Ukrainian Refugees per 1,000 Residents",
    y        = "Predicted Negative Immigration Attitudes",
    color    = "Age Group",
    linetype = "Age Group",
    caption  = "Source: ESS Round 11 (2023), UNHCR, World Bank"
  ) +
  scale_color_manual(values = c("20-30" = "#D62728",
                                "31-40" = "#FF7F0E",
                                "41-55" = "#2E5EAA",
                                "55+"   = "#1F3A5F")) +
  scale_linetype_manual(values = c("20-30" = "dashed",
                                   "31-40" = "dotdash",
                                   "41-55" = "solid",
                                   "55+"   = "solid")) +
  theme_minimal() +
  theme(plot.title       = element_text(face = "bold", size = 14),
        legend.position  = "bottom")

# 11. COEFFICIENT PLOT (ordinal model)
# All coefficients with 95% confidence intervals
coef_df_ordinal <- data.frame(
  variable = c("Age 31-40", "Age 41-55", "Age 55+",
               "Refugees per 1,000", "Unemployment", "GDP per Capita",
               "Left-Right Scale", "Education (Years)", "Gender",
               "31-40 x Refugees", "41-55 x Refugees", "55+ x Refugees"),
  estimate = coef(model_ordinal)[-1],
  se       = summary(model_ordinal)$coefficients[-1, 2]
)

coef_df_ordinal$lower <- coef_df_ordinal$estimate - 1.96 * coef_df_ordinal$se
coef_df_ordinal$upper <- coef_df_ordinal$estimate + 1.96 * coef_df_ordinal$se

ggplot(coef_df_ordinal, aes(x = reorder(variable, estimate), y = estimate)) +
  geom_point(size = 3, color = "darkblue") +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, color = "darkblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(
    title    = "Ordinal Model Coefficients with 95% Confidence Intervals",
    subtitle = "Age treated as four ordered groups",
    x        = "",
    y        = "Coefficient Estimate"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))