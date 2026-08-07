library(lmerTest)
library(dplyr)
library(tidyr)
library(plm)
library(lmtest)
library(clubSandwich)
library(lme4)

merged_dataset_sta <- merged_dataset %>% 
  drop_na(lag_cpi_inflation_sta,
          lag_Exchange_Rate_Regime_Dummy_Strict,
          lag_GDP_per_capita_log, lag_pol_stability_dummy,
          lag_openness, lag_turnover_10yr)

dejure.merged_dataset_sta <- merged_dataset %>% 
  drop_na(lag_cpi_inflation_sta,
          lag_Exchange_Rate_Regime_Dummy_Strict,
          lag_GDP_per_capita_log, lag_pol_stability_dummy,
          lag_openness, lag_cbi_cbiw)






#Models pooled first table
#####
pooled_lm_sta_debt <- plm(cpi_inflation_sta ~ 
                            lag_cpi_inflation_sta +
                            lag_turnover_10yr + 
                            lag_Exchange_Rate_Regime_Dummy_Strict + 
                            lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                            lag_openness + lag_gov_dept_GDP, data = merged_dataset_sta,
                          model = "pooling", index = c("cname", "year"))

pooled_lm_sta_debt.rse <- coef_test(pooled_lm_sta_debt, vcov = "CR2", 
                                    cluster = merged_dataset_sta$cname, test = "Satterthwaite")



pooled_lm_sta <- plm(cpi_inflation_sta ~ 
                       lag_cpi_inflation_sta +
                       lag_turnover_10yr + 
                       lag_Exchange_Rate_Regime_Dummy_Strict + 
                       lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                       lag_openness, data = merged_dataset_sta,
                     model = "pooling", index = c("cname", "year"))

pooled_lm_sta.rse <- coef_test(pooled_lm_sta, vcov = "CR2", 
                               cluster = merged_dataset_sta$cname, test = "Satterthwaite")


pooled_lm_sta_fe_c <- plm(cpi_inflation_sta ~ 
                            lag_cpi_inflation_sta +
                            lag_turnover_10yr + 
                            lag_Exchange_Rate_Regime_Dummy_Strict + 
                            lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                            lag_openness + factor(cname), data = merged_dataset_sta,
                          model = "pooling", index = c("cname", "year"))

pooled_lm_sta_fe_c.rse <- coef_test(pooled_lm_sta_fe_c, vcov = "CR2", 
                                    cluster = merged_dataset_sta$cname, test = "Satterthwaite")



pooled_lm_sta_fe_c_t <- plm(cpi_inflation_sta ~ 
                              lag_cpi_inflation_sta +
                              lag_turnover_10yr + 
                              lag_Exchange_Rate_Regime_Dummy_Strict + 
                              lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                              lag_openness + factor(cname) + factor(year), data = merged_dataset_sta,
                            model = "pooling", index = c("cname", "year"))

pooled_lm_sta_fe_c_t.rse <- coef_test(pooled_lm_sta_fe_c_t, vcov = "CR2", 
                                      cluster = merged_dataset_sta$cname, test = "Satterthwaite")


list.pooled_lms <- list("LM Model 1"=pooled_lm_sta_debt,
                        "LM Model 2"=pooled_lm_sta,
                        "LM Model 3"=pooled_lm_sta_fe_c,
                        "LM Model 4"=pooled_lm_sta_fe_c_t)






#De jure cbi pooled models (TABLE 2)
#####
dejure.pooled_lm_sta <- lm(cpi_inflation_sta ~ lag_cpi_inflation_sta +
                             lag_cbi_cbiw + 
                             lag_Exchange_Rate_Regime_Dummy_Strict + 
                             lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                             lag_openness, data = dejure.merged_dataset_sta)

dejure.pooled_lm_sta.rse <- coef_test(dejure.pooled_lm_sta, vcov = "CR2", 
                                      cluster = dejure.merged_dataset_sta$cname, test = "Satterthwaite")


dejure.pooled_lm_sta_fe_c <- lm(cpi_inflation_sta ~ lag_cpi_inflation_sta +
                                  lag_cbi_cbiw + 
                                  lag_Exchange_Rate_Regime_Dummy_Strict + 
                                  lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                                  lag_openness + factor(cname), data = dejure.merged_dataset_sta)

dejure.pooled_lm_sta_fe_c.rse <- coef_test(dejure.pooled_lm_sta_fe_c, vcov = "CR2", 
                                           cluster = dejure.merged_dataset_sta$cname, test = "Satterthwaite")


dejure.pooled_lm_sta_fe_c_t <- lm(cpi_inflation_sta ~ lag_cpi_inflation_sta +
                                    lag_cbi_cbiw + 
                                    lag_Exchange_Rate_Regime_Dummy_Strict + 
                                    lag_GDP_per_capita_log +  lag_pol_stability_dummy +
                                    lag_openness + factor(cname) + factor(year), data = dejure.merged_dataset_sta)

dejure.pooled_lm_sta_fe_c_t.rse <- coef_test(dejure.pooled_lm_sta_fe_c_t, vcov = "CR2", 
                                             cluster = dejure.merged_dataset_sta$cname, test = "Satterthwaite")








#####
#All Singular with tor (TABLE 3)
RCM_sta_slope_intr <- lme4::lmer(cpi_inflation_sta ~ lag_cpi_inflation_sta+
                                   lag_turnover_10yr + 
                                   lag_Exchange_Rate_Regime_Dummy_Strict + 
                                   lag_GDP_per_capita_log + 
                                   lag_pol_stability_dummy + 
                                   lag_openness +
                                   (0 + lag_turnover_10yr | cname), 
                                 data = merged_dataset,
                                 REML = FALSE)


RCM_sta_slope_intr.rse <- coef_test(RCM_sta_slope_intr, vcov = "CR2", 
                                    cluster = model.frame(RCM_sta_slope_intr)$cname, test = "Satterthwaite")

RCM_sta_slope_intr_nodynamic <- lme4::lmer(cpi_inflation_sta ~ 
                                             lag_turnover_10yr + 
                                             lag_Exchange_Rate_Regime_Dummy_Strict + 
                                             lag_GDP_per_capita_log + 
                                             lag_pol_stability_dummy + 
                                             lag_openness + 
                                             factor(year) +
                                             (0 + lag_turnover_10yr | cname), 
                                           data = merged_dataset,
                                           REML = FALSE)

RCM_sta_slope_intr_nodynamic.rse <- coef_test(RCM_sta_slope_intr_nodynamic, vcov = "CR2", 
                                              cluster = model.frame(RCM_sta_slope_intr_nodynamic)$cname, test = "Satterthwaite")

#Singular
RCM_sta_slope_intr_te <- lme4::lmer(cpi_inflation_sta ~ lag_cpi_inflation_sta+
                                      lag_turnover_10yr + 
                                      lag_Exchange_Rate_Regime_Dummy_Strict + 
                                      lag_GDP_per_capita_log + 
                                      lag_pol_stability_dummy + 
                                      lag_openness + 
                                      factor(year) +
                                      (0 + lag_turnover_10yr | cname), 
                                    data = merged_dataset,
                                    REML = FALSE)


RCM_sta_slope_intr_te.rse <- coef_test(RCM_sta_slope_intr_te, vcov = "CR2", 
                                       cluster = model.frame(RCM_sta_slope_intr_te)$cname, test = "Satterthwaite")

RCM_sta_slope_intr_nocontrols <- lme4::lmer(cpi_inflation_sta ~ lag_cpi_inflation_sta+
                                              lag_turnover_10yr + 
                                              
                                              (0 + lag_turnover_10yr | cname), 
                                            data = merged_dataset,
                                            REML = FALSE)

RCM_sta_slope_intr_nocontrols.rse <- coef_test(RCM_sta_slope_intr_nocontrols, vcov = "CR2", 
                                               cluster = model.frame(RCM_sta_slope_intr_nocontrols)$cname, test = "Satterthwaite")

#Exploration of singularity 
vars <- c(
  "cpi_inflation_sta",
  "lag_cpi_inflation_sta",
  "lag_turnover_10yr",
  "cname"
)

dat_same <- merged_dataset_sta[
  complete.cases(merged_dataset_sta[, vars]),
]

m_without_lag <- lme4::lmer(
  cpi_inflation_sta ~ lag_turnover_10yr +
    (0 + lag_turnover_10yr | cname),
  data = dat_same,
  REML = FALSE
)

m_with_lag <- lme4::lmer(
  cpi_inflation_sta ~ lag_cpi_inflation_sta +
    lag_turnover_10yr +
    (0 + lag_turnover_10yr | cname),
  data = dat_same,
  REML = FALSE
)

lme4::VarCorr(m_without_lag)
lme4::VarCorr(m_with_lag)

pr <- profile(m_with_lag, which = "theta_", alpha = 0.05)
plot(pr)

pr <- profile(m_without_lag, which = "theta_", alpha = 0.05)
plot(pr)

confint(m_with_lag, method = "profile")

#IHS inflation and dejure cbi TABLE 4

# Variables used by either model
model_vars <- c(
  "cpi_inflation_ihs",
  "lag_cpi_inflation_ihs",
  "lag_cbi_cbiw",
  "lag_Exchange_Rate_Regime_Dummy_Strict",
  "lag_GDP_per_capita_log",
  "lag_pol_stability_dummy",
  "lag_openness",
  "year",
  "cname"
)

# Keep ALL original columns, but retain only rows complete on model variables
dat_cc <- merged_dataset[
  complete.cases(merged_dataset[, model_vars]),
]

# Clean factor levels after row removal
dat_cc$cname <- droplevels(factor(dat_cc$cname))
dat_cc$year  <- droplevels(factor(dat_cc$year))

dejure.RCM_ihs_slope_intr <- lme4::lmer(cpi_inflation_ihs ~ lag_cpi_inflation_ihs+
                                          lag_cbi_cbiw + 
                                          lag_Exchange_Rate_Regime_Dummy_Strict + 
                                          lag_GDP_per_capita_log + 
                                          lag_pol_stability_dummy + 
                                          lag_openness + 
                                          
                                          (0 + lag_cbi_cbiw | cname), 
                                        data = dat_cc,
                                        REML = FALSE)
dejure.RCM_ihs_slope_intr.rse <- coef_test(dejure.RCM_ihs_slope_intr, vcov = "CR2", 
                                           cluster = model.frame(dejure.RCM_ihs_slope_intr)$cname, test = "Satterthwaite")


dejure.RCM_ihs_slope_intr_t <- lme4::lmer(cpi_inflation_ihs ~ lag_cpi_inflation_ihs+
                                            lag_cbi_cbiw + 
                                            lag_Exchange_Rate_Regime_Dummy_Strict + 
                                            lag_GDP_per_capita_log + 
                                            lag_pol_stability_dummy + 
                                            lag_openness + 
                                            factor(year) +
                                            (0 + lag_cbi_cbiw | cname), 
                                          data = dat_cc,
                                          REML = FALSE)
dejure.RCM_ihs_slope_intr_t.rse <- coef_test(dejure.RCM_ihs_slope_intr_t, vcov = "CR2", 
                                             cluster = model.frame(dejure.RCM_ihs_slope_intr_t)$cname, test = "Satterthwaite")

dejure.RCM_ihs_slope_intr_t_intercept <- lme4::lmer(cpi_inflation_ihs ~ lag_cpi_inflation_ihs+
                                                      lag_cbi_cbiw + 
                                                      lag_Exchange_Rate_Regime_Dummy_Strict + 
                                                      lag_GDP_per_capita_log + 
                                                      lag_pol_stability_dummy + 
                                                      lag_openness + 
                                                      factor(year) +
                                                      (1 + lag_cbi_cbiw | cname), 
                                                    data = dat_cc,
                                                    REML = FALSE)
dejure.RCM_ihs_slope_intr_t_intercept.rse <- coef_test(dejure.RCM_ihs_slope_intr_t_intercept, vcov = "CR2", 
                                                       cluster = model.frame(dejure.RCM_ihs_slope_intr_t_intercept)$cname, test = "Satterthwaite")
####Singular 
dejure.RCM_sta_slope_intr <- lme4::lmer(cpi_inflation_sta ~ lag_cpi_inflation_sta+
                                          lag_cbi_cbiw + 
                                          lag_Exchange_Rate_Regime_Dummy_Strict + 
                                          lag_GDP_per_capita_log + 
                                          lag_pol_stability_dummy + 
                                          lag_openness + 
                                          
                                          (0 + lag_cbi_cbiw | cname), 
                                        data = dat_cc,
                                        REML = FALSE)
dejure.RCM_sta_slope_intr.rse <- coef_test(dejure.RCM_sta_slope_intr, vcov = "CR2", 
                                           cluster = model.frame(dejure.RCM_sta_slope_intr)$cname, test = "Satterthwaite")

mixed_models_final_spec <- c(dejure.RCM_sta_slope_intr, dejure.RCM_ihs_slope_intr, dejure.RCM_ihs_slope_intr_t, dejure.RCM_ihs_slope_intr_t_intercept)
mixed_models_final_spec.rse <- c(dejure.RCM_sta_slope_intr.rse$SE, dejure.RCM_ihs_slope_intr.rse$SE, dejure.RCM_ihs_slope_intr_t.rse$SE, dejure.RCM_ihs_slope_intr_t_intercept.rse$SE)


anova(dejure.RCM_ihs_slope_intr_t, dejure.RCM_ihs_slope_intr_t_intercept)







#Mundlak specifications
library(dplyr)
library(lme4)
library(pbkrtest)

# Variables needed by BOTH models
vars_needed <- c(
  "cpi_inflation_ihs",
  "lag_cpi_inflation_ihs",
  "lag_cbi_cbiw",
  #"lag_polity2",
  "lag_Exchange_Rate_Regime_Dummy_Strict",
  "lag_GDP_per_capita_log",
  "lag_pol_stability_dummy",
  "lag_openness",
  "year",
  "cname"
)

mundlak_data <- merged_dataset %>%
  filter(if_all(all_of(vars_needed), ~ !is.na(.))) %>%
  group_by(cname) %>%
  mutate(
    mean_cbi_cbiw = mean(lag_cbi_cbiw),
    mean_cbi_cbiw_c = mean(lag_cbi_cbiw_c),
    lag_cbi_within = lag_cbi_cbiw - mean_cbi_cbiw,
    mean_polity = mean(lag_polity2)
  ) %>%
  ungroup()

base_nomundlak <- lme4::lmer(
  cpi_inflation_ihs ~
    lag_cpi_inflation_ihs +
    lag_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log +
    lag_pol_stability_dummy +
    lag_openness +
    factor(year) +
    (1 + lag_cbi_cbiw | cname), 
  data = mundlak_data,
  REML = FALSE)
base_nomundlak.rse <- coef_test(base_nomundlak, vcov = "CR2", 
                                cluster = model.frame(base_nomundlak)$cname, test = "Satterthwaite")


mundlak_RI <- lme4::lmer(
  cpi_inflation_ihs ~
    lag_cpi_inflation_ihs +
    lag_cbi_cbiw +
    mean_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log +
    lag_pol_stability_dummy +
    lag_openness +
    factor(year) +
    (1 | cname),
  data = mundlak_data,
  REML = FALSE
)

mundlak_RI.rse <- coef_test(mundlak_RI, vcov = "CR2", 
                            cluster = model.frame(mundlak_RI)$cname, test = "Satterthwaite")

anova(base_nomundlak,mundlak_RI)

mundlak_RSO <- lme4::lmer(
  cpi_inflation_ihs ~
    lag_cpi_inflation_ihs +
    lag_cbi_cbiw +
    mean_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log +
    lag_pol_stability_dummy +
    lag_openness +
    factor(year) +
    (0 + lag_cbi_cbiw | cname),
  data = mundlak_data,
  REML = FALSE
)

mundlak_RSO.rse <- coef_test(mundlak_RSO, vcov = "CR2", 
                             cluster = model.frame(mundlak_RSO)$cname, test = "Satterthwaite")

mundlak_RS <- lme4::lmer(
  cpi_inflation_ihs ~
    lag_cpi_inflation_ihs +
    lag_cbi_cbiw +
    mean_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log +
    lag_pol_stability_dummy +
    lag_openness +
    factor(year) +
    (1 + lag_cbi_cbiw | cname),
  data = mundlak_data,
  REML = FALSE
)
mundlak_RS.rse <- coef_test(mundlak_RS, vcov = "CR2", 
                            cluster = model.frame(mundlak_RS)$cname, test = "Satterthwaite")
mundlak_model_list <- c(mundlak_RI, mundlak_RSO, mundlak_RS)
mundlak_model_list.rse <- list(mundlak_RI.rse$SE, mundlak_RSO.rse$SE, mundlak_RS.rse$SE)




anova(base_nomundlak,mundlak_RS)


anova(mundlak_RSO,mundlak_RI, mundlak_RS)

mundlak_RS_uncorr <- lmer(
  cpi_inflation_ihs ~ lag_cpi_inflation_ihs +
    lag_cbi_cbiw + mean_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log + lag_pol_stability_dummy +
    lag_openness + factor(year) +
    (1 + lag_cbi_cbiw || cname),
  data = mundlak_data,
  REML = FALSE
)

#####Inflation Var
mundlak_RS_VAR <- lme4::lmer(
  cpi_mean_sd_12m ~
    lag_cbi_cbiw +
    mean_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log +
    lag_pol_stability_dummy +
    lag_openness +
    factor(year) +
    (1 + lag_cbi_cbiw | cname),
  data = mundlak_data,
  REML = FALSE
)

no_mundlak_RS_VAR <- lme4::lmer(
  cpi_mean_sd_12m ~
    lag_cbi_cbiw +
    lag_Exchange_Rate_Regime_Dummy_Strict +
    lag_GDP_per_capita_log +
    lag_pol_stability_dummy +
    lag_openness +
    factor(year) +
    (1 + lag_cbi_cbiw | cname),
  data = mundlak_data,
  REML = FALSE
)

mundlak_RS_VAR.rse <- coef_test(mundlak_RS_VAR, vcov = "CR2", 
                            cluster = model.frame(mundlak_RS_VAR)$cname, test = "Satterthwaite")

no_mundlak_RS_VAR.rse <- coef_test(no_mundlak_RS_VAR, vcov = "CR2", 
                            cluster = model.frame(no_mundlak_RS_VAR)$cname, test = "Satterthwaite")
var_model_list <- c(no_mundlak_RS_VAR, mundlak_RS_VAR)
var_model_list.rse <- list(no_mundlak_RS_VAR.rse$SE, mundlak_RS_VAR.rse$SE)


