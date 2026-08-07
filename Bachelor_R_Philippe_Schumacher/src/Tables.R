library(stargazer)


########




#Pooled lm comparison table (FIRST TABLE)
#######
stargazer(pooled_lm_sta_debt, pooled_lm_sta, pooled_lm_sta_fe_c, pooled_lm_sta_fe_c_t,
          se=list(pooled_lm_sta_debt.rse$SE, pooled_lm_sta.rse$SE, 
                  pooled_lm_sta_fe_c.rse$SE, pooled_lm_sta_fe_c_t.rse$SE
          ), 
          #title = "Comparison of pooled models",
          dep.var.labels = "CPI inflation",
          
          covariate.labels = c(
            "Inflation, lag",
            "10-year TOR, lag",
            "Exchange rate regime, lag",
            "GDP per capita, lag",
            "Political stability, lag",
            "Openness, lag",
            "External Debt to GDP, lag"
          ),
          
          omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
          
          add.lines = list(
            c("Country fixed effects", "No", "No", "Yes", "Yes"),
            c("Year fixed effects",    "No", "No", "No",  "Yes")
          ),
          #column.labels=c("default","robust"), 
          align=TRUE, type = "html", 
          out = "Tables/ModelTablesLM_1.html")





######TABLE 2
stargazer(
  dejure.pooled_lm_sta, 
  dejure.pooled_lm_sta_fe_c, 
  dejure.pooled_lm_sta_fe_c_t,
  se=list(
    dejure.pooled_lm_sta.rse$SE, 
    dejure.pooled_lm_sta_fe_c.rse$SE, 
    dejure.pooled_lm_sta_fe_c_t.rse$SE
  ), 
  #title = "Pooled models with de-jure CBI",
  dep.var.labels = "CPI inflation",
  
  covariate.labels = c(
    "Inflation, lag",
    "de-jure CBI, lag",
    "Exchange rate regime, lag",
    "GDP per capita, lag",
    "Political stability, lag",
    "Openness, lag"
    
  ),
  
  omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
  
  add.lines = list(
    c("Country fixed effects", "No", "Yes", "Yes"),
    c("Year fixed effects",    "No", "No",  "Yes")
  ),
  #column.labels=c("default","robust"), 
  align=TRUE, type = "html", 
  out = "Tables/ModelTablesLM_deJure_2.html"
)
#######
#Mixed Model Compariosn
#######
####TABLE 3
stargazer(RCM_sta_slope_intr_nocontrols, RCM_sta_slope_intr, RCM_sta_slope_intr_te,
          se=list(RCM_sta_slope_intr_nocontrols.rse$SE, RCM_sta_slope_intr.rse$SE, RCM_sta_slope_intr_te.rse$SE), 
          
          title = "Comparison of Mixed Models Fixed Effects with TOR",
          dep.var.labels = "CPI inflation",
          
          covariate.labels = c(
            "Inflation, lag",
            "10-year TOR, lag",
            "Exchange rate regime, lag",
            "GDP per capita, lag",
            "Political stability, lag",
            "Openness, lag"
          ),
          
          omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
          
          add.lines = list(
            #c("Country fixed effects", "", ""),
            c("Year fixed effects", "No", "No", "Yes"),
            c("Singular?", "Yes", "Yes", "Yes")
          ),
          #column.labels=c("default","robust"), 
          align=TRUE, type = "html", 
          out = "Tables/ModelTablesMMRC_3.html")

#TABLE 4 Mixed models with other specifications
stargazer(mixed_models_final_spec,
          se= list(dejure.RCM_sta_slope_intr.rse$SE, 
                   dejure.RCM_ihs_slope_intr.rse$SE, 
                   dejure.RCM_ihs_slope_intr_t.rse$SE, 
                   dejure.RCM_ihs_slope_intr_t_intercept.rse$SE), 
          
          title = "Comparison of Mixed Models Fixed Effects with other combinations for CBI and inflation",
          dep.var.labels = c("CPI inflation STA", "CPI inflation IHS", "CPI inflation IHS", "CPI inflation IHS"),
          covariate.labels = c(           
            "Inflation STA, lag",
            "Inflation IHS, lag",
            "legal CBI, lag",
            "Exchange rate regime, lag",
            "GDP per capita, lag",
            "Political stability, lag",
            "Openness, lag"
          ),
          
          omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
          
          add.lines = list(
            #c("Country fixed effects", "", ""),
            c("Year fixed effects", "No", "No", "Yes", "Yes"),
            c("Singular?", "Yes", "No", "No", "No"),
            c("Random Intercept", "No", "No", "No", "Yes")
            
          ),
          #column.labels=c("default","robust"), 
          align=TRUE, type = "html", 
          out = "Tables/ModelTablesMMRC_4.html")

#dejure.MixedModelWithDemInteraction <- c(dejure.RCM_sta_Dem_interaction_1rc, dejure.RCM_sta_Dem_interaction_2rc, dejure.RCM_sta_Dem_interaction)


#TABLE 5 Mundlak
stargazer(mundlak_model_list,
          se=mundlak_model_list.rse, 
          
          title = "Comparison of Mundlak Models",
          dep.var.labels = c("CPI inflation IHS","CPI inflation IHS", "CPI inflation IHS"),
          covariate.labels = c(
            "Inflation IHS, lag",
            "legal CBI, lag",
            "legal CBI mean",
            "Exchange rate regime, lag",
            "GDP per capita, lag",
            "Political stability, lag",
            "Openness, lag"          
          ),
          
          omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
          
          add.lines = list(
            #c("Country fixed effects", "", ""),
            c("Year fixed effects", "Yes", "Yes", "Yes"),
            c("Random Slope?","No", "Yes, CBI-within", "Yes, CBI-within"),
            c("Random Intercept", "Yes", "No", "Yes"),
            c("Singular?", "No", "No", "No")
          ),
          #column.labels=c("default","robust"), 
          align=TRUE, type = "html", 
          out = "Tables/ModelTablesMMRC_Mundlak_5.html")

#Tab 6 variance
stargazer(var_model_list,
          se=var_model_list.rse, 
          
          title = "Variance Models",
          dep.var.labels = "CPI SD",
          covariate.labels = c(
            
            "legal CBI, lag",
            "legal CBI mean",
            "Exchange rate regime, lag",
            "GDP per capita, lag",
            "Political stability, lag",
            "Openness, lag"          
          ),
          
          omit = c("factor\\(cname\\).*", "factor\\(year\\).*"),
          
          add.lines = list(
            #c("Country fixed effects", "", ""),
            c("Year fixed effects", "Yes", "Yes", "Yes"),
            c("Random Slope?","Yes", "Yes, CBI-within", "Yes, CBI-within"),
            c("Random Intercept", "Yes", "No", "Yes"),
            c("Singular?", "Yes", "Yes", "No")
          ),
          #column.labels=c("default","robust"), 
          align=TRUE, type = "html", 
          out = "Tables/ModelTablesMMRC_Variance_6.html")










