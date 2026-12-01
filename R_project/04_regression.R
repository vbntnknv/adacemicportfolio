# drop NAs
panel_data <- merged |>
  drop_na(growth, share_of_total_tax_rev, goveff_c, decent_x_goveff,
          lgdppc_lag, trade, inflation_annual, balance)

dim(panel_data)  # check how many obs are left


# model 1: Partial OLS (no fixed effects, no control variables) — two main regressors + interaction term
m1 <- lm(growth ~ share_of_total_tax_rev + goveff_c + share_of_total_tax_rev * goveff_c, data = panel_data)

# model 2: Pooled OLS (no fixed effects) — baseline, usually biased
m2 <- lm(growth ~ share_of_total_tax_rev + goveff_c + trade +
           inflation_annual + balance + lgdppc_lag,
         data = panel_data)

# model 3: Country FE only
m3 <- feols(growth ~ share_of_total_tax_rev + goveff_c + trade +
              inflation_annual + balance + lgdppc_lag | ISO,
            data = panel_data)

# model 4: Two-way FE (country + year)
m4 <- feols(growth ~ share_of_total_tax_rev + goveff_c + trade +
              inflation_annual + balance + lgdppc_lag | ISO + year,
            data = panel_data)

# MODEL 5: Two-way FE + interaction 
m5 <- feols(growth ~ share_of_total_tax_rev + goveff_c + decent_x_goveff
            + trade + inflation_annual + balance + lgdppc_lag
            | ISO + year,
            data = panel_data,
            cluster = ~ISO)  # cluster SE at country level


# results and summary tables

library(stargazer)
stargazer(m1, type = 'text')

summary(m5)

modelsummary(
  list("Partial OLS" = m1,
       "Pooled OLS" = m2,
       "Country FE" = m3,
       "Country+Year FE" = m4,
       "Country+Year FE + Interaction" = m5),
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared"),
  coef_rename = c(
    "share_of_total_tax_rev"  = "Fiscal decentralisation",
    "goveff_c"        = "Gov. effectiveness (centred)",
    "decent_x_goveff" = "Decent. x Gov. eff. (interaction)",
    "trade"           = "Trade openness",
    "inflation_annual" = "Inflation",
    "balance"         = "Fiscal balance",
    "lgdppc_lag"      = "Log GDP per capita (lagged)"
  ), 
  output = "regression_table.html"
)

#Residual Plot
merged |>
  mutate(
    fitted = fitted(m4),
    residual = residuals(m4)
  ) |>
  ggplot(aes(x = fitted, y = residual)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Fitted values",
    y = "Residuals",
    title = "Residual plot"
  )


# robustness check: five-year averages (this smooths business-cycle noise)
panel_data$year <- as.numeric(panel_data$year)
panel_5yr <- panel_data |>
  filter(year <= 2021) |> 
  mutate(period = cut(year,
                      breaks = c(1995,2000,2005,2010,2015,2021),
                      labels = c("1996-2000","2001-05","2006-10","2010-15","2016-21"))) |>
  group_by(ISO, period) |>
  summarise(across(where(is.numeric), mean, na.rm = TRUE), .groups = "drop")

panel_5yr$year <- as.character(panel_5yr$year)
panel_data$year <- as.character(panel_data$year)
m_5yr <- feols(growth ~ share_of_total_tax_rev + goveff_c + decent_x_goveff
               + trade + inflation_annual + balance + lgdppc_lag
               | ISO + period,
               data = panel_5yr, cluster = ~ISO)

modelsummary(
  list("Country+Year FE, 5-year averages" = m_5yr),
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared"),
  coef_rename = c(
    "share_of_total_tax_rev"  = "Fiscal decentralisation",
    "goveff_c"        = "Gov. effectiveness (centred)",
    "decent_x_goveff" = "Decent. x Gov. eff. (interaction)",
    "trade"           = "Trade openness",
    "inflation_annual"       = "Inflation",
    "balance"         = "Fiscal balance",
    "lgdppc_lag"      = "Log GDP per capita (lagged)"
  ), 
  output = "regression_table_5_years.html"
)
