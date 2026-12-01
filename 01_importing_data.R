# Fiscal Decentralization, Institutional Quality, and Economic Growth

# clearing of console in Rstudio
cat("\014")
# clearing of datasets in Rstudio Environment
rm(list = ls())
# clearing of plots in Rstudio
# dev.off()

library(readr)
library(GGally)
library(dplyr)
library(ggplot2)
library(tidyverse)
library(moderndive)
library(countrycode)
library(plm)         # panel data models
library(fixest)      # fast two-way fixed effects (preferred)
library(modelsummary) #regression tables
library(marginaleffects) # marginal effects plots for interaction

#1.0. Data

gdppc_growth <- read.csv("~/NikonovIvan_Final_Report/data/gdp_data/gdppc_growth.csv", skip = 4)

names(gdppc_growth) <- gsub("X", "", names(gdppc_growth))
gdppc_growth <- gdppc_growth[, names(gdppc_growth) != ""]
gdppc_growth <- gdppc_growth|> 
  select(-c(Indicator.Name, Indicator.Code)) |>
  pivot_longer(cols = -c(Country.Code, Country.Name),
               names_to = "year",
               values_to = "growth")

gdppc_growth <- gdppc_growth|> 
  rename(ISO = Country.Code, country = Country.Name)

decentr <- read.csv("~/NikonovIvan_Final_Report/data/consol_tax_rev.csv", na.strings = '***')

names(decentr) <- gsub("X", "", names(decentr))
decentr <- decentr|> 
  pivot_longer(cols = -c(ISO, country, level),
               names_to = "year",
               values_to = "share_of_total_tax_rev")


state_local_sum <- decentr |> 
  filter(level %in% c("State", "Local")) |> 
  group_by(ISO, country, year) |> 
  filter(all(c("State", "Local") %in% level)) |> 
  summarise(
    level = "State+Local",
    share_of_total_tax_rev = sum(share_of_total_tax_rev, na.rm = TRUE),
    .groups = "drop"
  )


decentr <- bind_rows(decentr, state_local_sum)

decentr_subnat <- decentr |> 
  group_by(ISO, country, year) |> 
  filter(
    (any(level == "State+Local") & level == "State+Local") |
      (!any(level == "State+Local") & level == "Local")
  ) |> 
  ungroup()

decentr_subnat |> 
  count(country)

goveff <- read.csv("~/NikonovIvan_Final_Report/data/government_effectiveness.csv", na.strings = '***')

goveff$year <- as.character(goveff$year)

goveff <- goveff |> 
  rename(goveff_100 = scale_to_100, goveff_raw = raw_est)

gdp_per_capita <- read.csv("~/NikonovIvan_Final_Report/data/gdp_data/gdp_per_capita.csv", skip = 4, na.strings = '***')

names(gdp_per_capita) <- gsub("X", "", names(gdp_per_capita))
gdp_per_capita <- gdp_per_capita[, names(gdp_per_capita) != ""]

gdp_per_capita <- gdp_per_capita|> 
  select(-c(Indicator.Name, Indicator.Code)) |>
  pivot_longer(cols = -c(Country.Code, Country.Name),
               names_to = "year",
               values_to = "gdp_per_capita")

gdp_per_capita <- gdp_per_capita |> 
  rename(country = Country.Name, ISO = Country.Code)

human_cap <- read.csv("~/NikonovIvan_Final_Report/data/avg_schooling.csv", na.strings = '***')

human_cap <- human_cap |> 
  rename(avg_school = Average.years.of.schooling, country = Entity, year = Year)

human_cap$ISO3 <- countrycode(human_cap$country, origin = 'country.name', destination = 'iso3c')

human_cap <- drop_na(human_cap,ISO3)

human_cap$year <- as.character(human_cap$year)

human_cap$World.regions.according.to.OWID[human_cap$World.regions.according.to.OWID == ""] <- NA

human_cap <- human_cap |> 
  group_by(country) |> 
  fill(World.regions.according.to.OWID, .direction = "downup") |> 
  ungroup()

human_cap <- human_cap |> 
  rename(ISO = ISO3)


trade_open <- read.csv("~/NikonovIvan_Final_Report/data/trade_data/trade_openness.csv", skip = 4, na.strings = '***')
#trade as % of GDP

names(trade_open) <- gsub("X", "", names(trade_open))
trade_open <- trade_open[, names(trade_open) != ""]

trade_open <- trade_open|> 
  select(-c(Indicator.Name, Indicator.Code)) |>
  pivot_longer(cols = -c(Country.Name, Country.Code),
               names_to = "year",
               values_to = "trade")

trade_open <- trade_open |> 
  rename(country = Country.Name, ISO = Country.Code)

inflation <- read.csv("~/NikonovIvan_Final_Report/data/inflation_annual.csv", skip = 4, na.strings = '***')
#Inflation, consumer prices (annual %)
names(inflation) <- gsub("X", "", names(inflation))
inflation <- inflation[, names(inflation) != ""]

inflation <- inflation|> 
  select(-c(Indicator.Name, Indicator.Code)) |>
  pivot_longer(cols = -c(Country.Name, Country.Code),
               names_to = "year",
               values_to = "inflation_annual")

inflation <- inflation |> 
  rename(country = Country.Name, ISO = Country.Code)

gov_bal <- read.csv("~/NikonovIvan_Final_Report/data/fiscal_balance.csv", na.strings = '***')
#Net lending (+) / net borrowing (-) of general government in % of GDP

gov_bal <- gov_bal |> 
  select(-c(Measure, Unit.of.measure)) |> 
  rename(year = TIME_PERIOD, balance = OBS_VALUE)

gov_bal$year <- as.character(gov_bal$year)

