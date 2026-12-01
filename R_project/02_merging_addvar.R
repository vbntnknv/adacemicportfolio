#1.1. Merge 

merged <- gdppc_growth |>
  select(-'country') |> 
  inner_join(gdp_per_capita, by = c("ISO", "year"))

merged <- inflation |> 
  select(-'country') |> 
  inner_join(merged, by = c('ISO','year'))


merged <- trade_open |> 
  select(-'country') |> 
  inner_join(merged, by = c('ISO','year'))

merged <- human_cap |> 
  select(-'country') |> 
  inner_join(merged, by = c('ISO','year'))

merged <- goveff |> 
  select(-'country') |> 
  inner_join(merged, by = c('ISO','year'))

merged <- decentr_subnat |> 
  select(-'country') |> 
  inner_join(merged, by = c('ISO','year'))

merged <- gov_bal |> 
  select(-'country') |> 
  inner_join(merged, by = c('ISO','year'))

merged <- merged |> 
  select(-c(region))

merged <- merged |> 
  mutate(
    share_of_total_tax_rev = ifelse(
      country == "Colombia" & share_of_total_tax_rev == 0,
      NA,
      share_of_total_tax_rev
    )
  )

str(merged)

#1.2. Construct centred moderator, log of dgp per capita, and interaction term
merged <- merged |>
  mutate(
    # Centre governance at its sample mean
    goveff_c = goveff_100 - mean(goveff_100, na.rm = TRUE),
    
    # Create the interaction term
    decent_x_goveff = share_of_total_tax_rev * goveff_c,
    
    # Create log of GDP Per Capita
    lgdppc_lag = lag(log(gdp_per_capita), 1)
  )

# Verifying that the mean of centred variable is ~0
mean(merged$goveff_c, na.rm = TRUE)

#Delete rows with duplicates (manually detected)
merged <- merged[-c(894, 898, 863), ]



