library(readxl)
library(dplyr)
library(tidyr)
library(readr)

#CBI loading and editing for merger
CBI_web_last_version <- read_excel("Data/CBI_web_last_version.xlsx")

CBI_web_last_version <- CBI_web_last_version %>%
  rename(ccode = ccodewb,
         cbi_cbiw = lvaw_garriga,
         cbi_cbiu = lvau_garriga)

#Exchange rate regime data loading and transform in long form
Exchange_Rate_Regime_Classefication_Edit <- read_excel("Data/Exchange_Rate_Regime_Classefication_Edit.xlsx", 
                                                       sheet = "Coarse", range = "B7:GN84")
colnames(Exchange_Rate_Regime_Classefication_Edit)[1] <- "year"
Exchange_Rate_Regime_Classefication_Edit <- sapply(Exchange_Rate_Regime_Classefication_Edit, as.character)
Exchange_Rate_Regime_Classefication_Edit <- as.data.frame(Exchange_Rate_Regime_Classefication_Edit)

#Transform the ERC dataset for merging

long_Exchange_Rate_Classefication <- Exchange_Rate_Regime_Classefication_Edit %>%
  pivot_longer(
    !year,
    names_to = "ccode",
    values_to = "Ex_Rate_clafi"
  )

long_Exchange_Rate_Classefication$year <- as.double(long_Exchange_Rate_Classefication$year)
long_Exchange_Rate_Classefication$ccode <- as.double(long_Exchange_Rate_Classefication$ccode)

###Worldbank Data Import

Data_Extract_From_World_Development_Indicators <- read_excel("Data/Data_Extract_From_World_Development_Indicators.xlsx", 
                                                             col_types = c("numeric", "text", "text", 
                                                                           "text", "numeric", "numeric", "numeric", 
                                                                           "numeric", "numeric", "numeric"))
#Removing unnecessary variables for merged dataset
WorldBank_WDI_Clean <- within(Data_Extract_From_World_Development_Indicators, rm("Time Code", "Country Name"))
#WorldBank_WDI_Clean[] <- sapply(WorldBank_WDI_Clean)

#Renaming Colums to match those of the other seperate databases to merge on
WorldBank_WDI_Clean <- Data_Extract_From_World_Development_Indicators %>%
  rename(year = Time,
         WordBank_Code_A = 'Country Code')

#WorldBank_WDI_Clean$ccodealp <- as.character(WorldBank_WDI_Clean$ccodealp)

###Political Terror Scale Import

PTS_Index <- read_excel("Data/PTS_Index.xlsx")

#Drop irrelevant variables that are already in the main data and
#Human Rights Watch data due to sparcity 
PTS_Clean <- within(PTS_Index, rm("Country", "Country_OLD", "COW_Code_A", "UN_Code_N", "PTS_H", "NA_Status_H"))

PTS_Clean <- PTS_Clean %>%
  rename(year = Year,
         #ccode = UN_Code_N,
         cowcode = COW_Code_N)

PTS_Clean$year <- as.double(PTS_Clean$year)
#PTS_Clean$ccode <- as.double(PTS_Clean$ccode)
PTS_Clean$cowcode <- as.double(PTS_Clean$cowcode)

PTS_Clean$PTS_A <- as.double(PTS_Clean$PTS_A)
PTS_Clean$PTS_S <- as.double(PTS_Clean$PTS_S)

#Turnover data import
library(readxl)
cbg_turnover_v23upload <- read_excel("Data/cbg_turnover_v23upload.xlsx", 
                                     sheet = "data v2023")

cbg_turnover_v23upload <- cbg_turnover_v23upload %>%
  rename(WordBank_Code_A = codewdi)
library(slider)
cbg_turnover_v23upload$year <- as.double(cbg_turnover_v23upload$year)
cbg_turnover_v23upload$`time in office` <- as.double(cbg_turnover_v23upload$`time in office`)
cbg_turnover_v23upload$`number of actual turnovers` <- as.double(cbg_turnover_v23upload$`number of actual turnovers`)


#reappointment's dont count as turnover (-77X)
#First appointment after establishment of CB does not count as a turnover (-88X)
cbg_turnover_v23upload <- cbg_turnover_v23upload %>%
  mutate(`number of actual turnovers` = case_when(
    `number of actual turnovers` %in% c(-771, -772, -773, -774, -775, -776, -777, -881, -882) ~ 0,
    `number of actual turnovers` < 0 ~ NA_real_,
    TRUE ~ `number of actual turnovers`
  ))

#Pol5 Democracy measure import
Pol5 <- read_excel("Data/Pol5.xls")

Pol5 <- Pol5 %>%
  select(ccode, democ, polity2, year) %>%
  rename(cowcode = ccode)

Pol5$democ[Pol5$democ <0] <- NA

#Monthly Inflation data import
imf_month_inflation <- read_csv("Data/imf_monthly_inflation.csv")

imf_month_inflation <- imf_month_inflation %>% select(-DATASET, -SERIES_CODE, -OBS_MEASURE)

long_imf_month_inflation <- imf_month_inflation %>%
  pivot_longer(
    cols = -COUNTRY.ID,
    names_to = c("year", "month"),
    names_pattern = "(\\d{4})-M(\\d{2})",
    values_to = "value",
    names_transform = list(
      year = as.integer,
      month = as.integer
    )
  ) %>%
  drop_na(value)

library(zoo)

rolling_sd <- long_imf_month_inflation %>%
  arrange(COUNTRY.ID, year, month) %>%
  group_by(COUNTRY.ID) %>%
  mutate(
    sd_12m = rollapplyr(
      value,
      width = 12,
      FUN = function(x) {
        if (sum(!is.na(x)) >= 2) sd(x, na.rm = TRUE) else NA_real_
      },
      fill = NA,
      partial = FALSE
    )
  ) %>%
  ungroup()
#Per year rolling sd
annual_rolling_sd <- rolling_sd %>%
  group_by(COUNTRY.ID, year) %>%
  summarise(
    mean_sd_12m = mean(sd_12m, na.rm = TRUE),
    n_months = sum(!is.na(sd_12m)),
    .groups = "drop"
  ) %>%
  mutate(
    cpi_mean_sd_12m = if_else(n_months == 0, NA_real_, mean_sd_12m)
  ) %>%
  rename(WordBank_Code_A = COUNTRY.ID)






###-----Merging-----

merged_dataset <- CBI_web_last_version %>% 
  left_join(long_Exchange_Rate_Classefication,
            by = c("year", "ccode"))

merged_dataset <- merged_dataset %>% 
  left_join(Pol5,
            by = c("year", "cowcode"))

merged_dataset <- merged_dataset %>% left_join(PTS_Clean, by = c("year", "cowcode"))

merged_dataset <- merged_dataset %>% left_join(WorldBank_WDI_Clean, by = c("year", "WordBank_Code_A"))

merged_dataset <- merged_dataset %>% left_join(cbg_turnover_v23upload, by = c("year", "WordBank_Code_A"))

merged_dataset <- merged_dataset %>% left_join(annual_rolling_sd, by = c("year", "WordBank_Code_A"))

#Renaming World Bank variables
merged_dataset <- merged_dataset %>% rename("export_value" = `Exports of goods and services (constant 2015 US$) [NE.EXP.GNFS.KD]`,
                                            "cpi_inflation" = `Inflation, consumer prices (annual %) [FP.CPI.TOTL.ZG]`,
                                            "import_value" = `Imports of goods and services (constant 2015 US$) [NE.IMP.GNFS.KD]`,
                                            "gov_dept_GDP" = `Central government debt, total (% of GDP) [GC.DOD.TOTL.GD.ZS]`,
                                            "GDP" = `GDP (constant 2015 US$) [NY.GDP.MKTP.KD]`,
                                            "GDP_per_capita" = `GDP per capita (constant 2015 US$) [NY.GDP.PCAP.KD]`)

#adding dummy variables and computed properties for regression
# Dummy only 1 if the exchange rate is very effectively pegged to another
merged_dataset$Exchange_Rate_Regime_Dummy_Strict <- if_else(merged_dataset$Ex_Rate_clafi == 1, 1, 0)
# Dummy 1 when the exchange rate is somewhat effectively pegged
merged_dataset$Exchange_Rate_Regime_Dummy_Relaxed <- if_else((merged_dataset$Ex_Rate_clafi == 1) | (merged_dataset$Ex_Rate_clafi == 2) | (merged_dataset$Ex_Rate_clafi == 3), 1, 0)
#proxy for political stability; only using data from state department
merged_dataset$pol_stability_dummy <- (rowMeans(merged_dataset[, c("PTS_S", "PTS_A")], na.rm = TRUE) - 1 ) / 5
#Coding Na correctly
merged_dataset$pol_stability_dummy[is.nan(merged_dataset$pol_stability_dummy)] <- NA

#includes regionals
merged_dataset_with_regionals <- merged_dataset
#No regional CBs in base data set
merged_dataset <- merged_dataset %>%
  filter(regional == 0)

merged_dataset$GDP_per_capita_1000 <- 
  merged_dataset$GDP_per_capita / 1000
merged_dataset$GDP_per_capita_log <- 
  log(merged_dataset$GDP_per_capita)

#Inflation Transformations
merged_dataset$cpi_inflation_log <- log(merged_dataset$cpi_inflation)

merged_dataset <- merged_dataset %>%
  mutate(cpi_inflation_sta = cpi_inflation/(100+cpi_inflation))

merged_dataset$cpi_inflation_ihs <- asinh(merged_dataset$cpi_inflation)


merged_dataset <- merged_dataset %>%
  group_by(year) %>%
  mutate(
    mean_world_cpi_inflation_log = mean(cpi_inflation_log, na.rm = TRUE)
  ) %>%
  ungroup()

#cbi centering based on model output warning
merged_dataset$cbi_cbiw_c <- scale(
  merged_dataset$cbi_cbiw,
  center = TRUE,
  scale = FALSE
)

#Openness
merged_dataset <- merged_dataset %>%
  mutate(openness = (export_value + import_value) / GDP) %>%
  ungroup()


#TOR
merged_dataset <- merged_dataset %>%
  arrange(cname, year) %>%
  group_by(cname) %>%
  mutate(
    #turnover = ifelse(`time in office` < lag(`time in office`), 1, 0),
    #turnover = ifelse(is.na(turnover), 0, turnover),
    turnover_10yr = slide_index_dbl(
      `number of actual turnovers`,
      year,
      sum,
      .before = 10,
      .complete = TRUE
    ) / 10
  ) %>%
  ungroup()



#For Mundlak
merged_dataset <- merged_dataset %>%
  group_by(cname) %>%
  mutate(
    mean_cbi_cbiw = mean(cbi_cbiw, na.rm = TRUE),
    mean_cbi_cbiw_c = mean(cbi_cbiw_c, na.rm = TRUE),
    mean_turnover_10yr = mean(turnover_10yr, na.rm = TRUE),
    mean_exchange_regime = mean(Exchange_Rate_Regime_Dummy_Strict, na.rm = TRUE),
    mean_GDP_per_capita_1000 = mean(GDP_per_capita_1000, na.rm = TRUE),
    mean_pol_stability = mean(pol_stability_dummy, na.rm = TRUE),
    mean_gov_dept_GDP = mean(gov_dept_GDP, na.rm = TRUE),
    mean_openness = mean(openness, na.rm = TRUE)
  ) %>%
  ungroup()

year_mean_inflation_cbi_dataset <- merged_dataset %>%
  group_by(year) %>%
  summarise(mean_world_wdi_inflation_log = mean(cpi_inflation_log, na.rm = TRUE),
            mean_world_cbi_cbiw = mean(cbi_cbiw, na.rm = TRUE))

year_mean_inflation_cbi_dataset_by_region <- merged_dataset %>%
  group_by(year, Region) %>%
  summarise(mean_world_wdi_inflation_log = mean(cpi_inflation_log, na.rm = TRUE),
            mean_world_cbi_cbiw = mean(cbi_cbiw, na.rm = TRUE)) %>% drop_na()

year_mean_inflation_cbi_dataset_by_region <- year_mean_inflation_cbi_dataset_by_region %>%
  mutate(Region = recode(Region, "na" = "North America", "eap" = "East Asia and Pacific",
                         "eca" = "Europe and Central Asia", "lac" = "Latin America and Carib.",
                         "mena" = "Middle East and North Africa", "sa" = "South Asia",
                         "ssa" = "Sub-Saharan Africa"))

#lag
merged_dataset <- merged_dataset %>%
  group_by(cname) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(lag_cbi_cbiw = dplyr::lag(cbi_cbiw, 1),
         lag_cbi_within = lag_cbi_cbiw - mean_cbi_cbiw,
         lag_cbi_cbiw_c = dplyr::lag(cbi_cbiw_c, 1),
         lag_Exchange_Rate_Regime_Dummy_Strict = dplyr::lag(Exchange_Rate_Regime_Dummy_Strict, 1),
         lag_GDP_per_capita_1000 = dplyr::lag(GDP_per_capita_1000, 1),
         lag_GDP_per_capita_log = dplyr::lag(GDP_per_capita_log, 1),
         lag_pol_stability_dummy = dplyr::lag(pol_stability_dummy, 1),
         lag_cpi_inflation_log = dplyr::lag(cpi_inflation_log, 1),
         lag_cpi_inflation_sta = dplyr::lag(cpi_inflation_sta, 1),
         lag_cpi_inflation_ihs = dplyr::lag(cpi_inflation_ihs, 1),
         lag_cpi_mean_sd_12m = dplyr::lag(cpi_mean_sd_12m, 1),
         lag_openness = dplyr::lag(openness, 1),
         lag_gov_dept_GDP = dplyr::lag(gov_dept_GDP, 1),
         lag_turnover_10yr = dplyr::lag(turnover_10yr, 1),
         lag_polity2 = dplyr::lag(polity2, 1)) %>%
  ungroup()



#library(labelled)

variable_labels <- c(
  lag_cbi_cbiw_c = "De-jure CBI, centered",
  lag_cbi_cbiw = "De-jure CBI",
  lag_Exchange_Rate_Regime_Dummy_Strict = "Exchange rate regime",
  lag_GDP_per_capita_1000 = "GDP per capita",
  lag_GDP_per_capita_log = "GDP per capita, log",
  lag_pol_stability_dummy = "Political stability",
  lag_openness = "Trade Openness",
  lag_gov_dept_GDP = "External Debt to GDP",
  
  mean_cbi_cbiw = "Central bank independence, country mean",
  mean_exchange_regime = "Exchange rate regime, country mean",
  mean_GDP_per_capita_1000 = "GDP per capita, country mean",
  mean_pol_stability = "Political stability, country mean",
  mean_gov_dept_GDP = "External Debt to GDP",
  mean_world_cpi_inflation_log = "World CPI inflation, logged mean"
)




