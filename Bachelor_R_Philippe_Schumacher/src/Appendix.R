
#Summary statistics

library(dplyr)
library(modelsummary)
library(flextable)
library(stargazer)
library(gt)



summary_data <- merged_dataset %>%
  transmute(
    "Inflation STA" = cpi_inflation_sta,
    "Lagged inflation STA" = lag_cpi_inflation_sta,
    "Inflation IHS" = cpi_inflation_ihs,
    "Lagged inflation IHS" = lag_cpi_inflation_ihs,
    "Inflation LOG" = cpi_inflation_log,
    "Lagged inflation LOG" = lag_cpi_inflation_log,
    "legal CBI" = lag_cbi_cbiw,
    "TOR" = turnover_10yr,
    "Democracy (Polity2)" = polity2,
    "Strict exchange-rate regime" = lag_Exchange_Rate_Regime_Dummy_Strict,
    "Log GDP per capita" = lag_GDP_per_capita_log,
    "Political stability" = lag_pol_stability_dummy,
    "Trade openness" = lag_openness
  )
desc_table <- datasummary(
  `Inflation STA` +
    `Lagged inflation STA` +
    `Inflation IHS` +
    `Lagged inflation IHS` +
    `Inflation LOG` +
    `Lagged inflation LOG` +
    `legal CBI` +
    TOR +
    `Democracy (Polity2)` +
    `Strict exchange-rate regime` +
    `Log GDP per capita` +
    `Political stability` +
    `Trade openness` ~
    N + Mean + SD + Min + P50 + Max,
  
  data = summary_data,
  fmt = 2,
  output = "flextable"
)

desc_table <- theme_booktabs(desc_table)
desc_table <- autofit(desc_table)
desc_table

#Comparison betwenn robust and non-robust SEs for pooled models (Apandix)
#######
stargazer(pooled_lm_sta, pooled_lm_sta, pooled_lm_sta_fe_c_t, pooled_lm_sta_fe_c_t,
          se=list(NULL, pooled_lm_sta.rse$SE, NULL, pooled_lm_sta_fe_c_t.rse$SE), 
          title = "Comparison of non-robust and robust SEs",
          column.labels=c("default","robust"), 
          omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
          align=TRUE, 
          type = "html", 
          out = "Tables/TableSEComp.html")

#Table with countries assigned to their region
country_region_table <- merged_dataset %>% select(cname, Region) %>% drop_na() %>%
  distinct() %>%
  arrange(Region, cname) %>%
  rename(Country = cname)%>%
  mutate(Region = recode(Region, "na" = "North America", "eap" = "East Asia and Pacific",
                         "eca" = "Europe and Central Asia", "lac" = "Latin America and Carib.",
                         "mena" = "Middle East and North Africa", "sa" = "South Asia",
                         "ssa" = "Sub-Saharan Africa"))

country_region_table %>%
  gt() %>%
  tab_header(
    title = "Countries by Region"
  )
gtsave(
  country_region_table %>%
    gt() %>%
    tab_header(title = "Countries by Region"),
  "Tables/country_region_table.html"
)
