#2. EDA

#2.1. Summary Statistics

merged |> 
  select(where(is.numeric)) |> 
  summary()

merged |> 
  select(where(is.numeric)) |> 
  tidy_summary(na.rm = TRUE)      

#2.2. Histograms and Scatter Plots

merged |> 
  select(growth, share_of_total_tax_rev, goveff_100, decent_x_goveff,
         trade, inflation_annual, balance, avg_school, gdp_per_capita) |> 
  pivot_longer(cols = everything()) |>  
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30, fill = "skyblue", color = "black") + 
  facet_wrap(~ name, scales = "free") +         # Create the matrix grid
  theme_minimal()  +
  theme(axis.text.x = element_text(angle = 20, hjust = 1)) 

merged |> 
  select(growth, share_of_total_tax_rev, goveff_100, decent_x_goveff,
         trade, inflation_annual, balance, avg_school, gdp_per_capita) |>
  ggpairs(lower = list(continuous = wrap("points", alpha = 0.1, size = 0.6)))


#2.3. Correlation Matrix of the numeric variables
vars <- merged |> 
  select(where(is.numeric))
cor_matrix <- cor(vars, use = "complete.obs", method = "pearson")

library(corrplot)
corrplot(cor_matrix, method = "circle", tl.srt = 60)

