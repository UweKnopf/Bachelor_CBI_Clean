library(ggplot2)
library(dplyr)


#Figure 1
fig1<-ggplot(year_mean_inflation_cbi_dataset, aes(x=mean_world_cbi_cbiw,
                                            y=mean_world_wdi_inflation_log, color = year, group = year)) +
  geom_point() +
  labs(#title = "Worldwide Development of CBI and Inflation", 
       dictionary = c(
    mean_world_wdi_inflation_log = "Mean worldwide log Inflation",
    mean_world_cbi_cbiw = "Mean worldwide CBI")) +
  geom_text(data=year_mean_inflation_cbi_dataset %>% filter(mean_world_wdi_inflation_log>1.75,
                                                            mean_world_cbi_cbiw>0.5),
            aes(label=year,nudge_x = 0.01, nudge_y = 0.075))

#######

#Figure 2
fig2<-ggplot(year_mean_inflation_cbi_dataset_by_region, aes(x=mean_world_cbi_cbiw,
                                                      y=mean_world_wdi_inflation_log, color = year, group = Region)) +
  geom_point() +
  facet_wrap(~Region) +
  labs(#title = "Worldwide Development of CBI and Inflation by regions", 
       dictionary = c(
    mean_world_wdi_inflation_log = "Mean regional log Inflation",
    mean_world_cbi_cbiw = "Mean regional CBI"))

#QQ Plots for pooled lms
par(mfrow = c(2, 2))
#Figure 3

res <- residuals(pooled_lm_sta_debt)
qqnorm(res, main = "Normal Q–Q Plot of Model 1.1")
qqline(res, col = "red")

res <- residuals(pooled_lm_sta)
qqnorm(res, main = "Normal Q–Q Plot of Model 1.2")
qqline(res, col = "red")

res <- residuals(pooled_lm_sta_fe_c)
qqnorm(res, main = "Normal Q–Q Plot of Model 1.3")
qqline(res, col = "red")

res <- residuals(pooled_lm_sta_fe_c_t)
qqnorm(res, main = "Normal Q–Q Plot of Model 1.4")
qqline(res, col = "red")

#Figure 4
par(mfrow = c(2, 2))
res <- residuals(dejure.pooled_lm_sta)
qqnorm(res, main = "Normal Q–Q Plot of Model 2.1")
qqline(res, col = "blue")

res <- residuals(dejure.pooled_lm_sta_fe_c)
qqnorm(res, main = "Normal Q–Q Plot of Model 2.2")
qqline(res, col = "blue")

res <- residuals(dejure.pooled_lm_sta_fe_c_t)
qqnorm(res, main = "Normal Q–Q Plot of Model 2.3")
qqline(res, col = "blue")


par(mfrow = c(1, 1))

fig5<-ggplot(merged_dataset, aes(x=cpi_inflation_sta,
                           y=cpi_inflation_ihs) ) +
  geom_point(color = "steelblue", size = 1.5) +
  labs(x="CPI STA", y = "CPI IHS")+
  
  theme_bw()


#Mixed Model Coefficient Distribution
######
library(dplyr)
library(tibble)
library(ggplot2)

# Extracting estimated coefficients by country and model
combined_slopes <- bind_rows(
  coef(dejure.RCM_ihs_slope_intr)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 4.2",
      random_slope = lag_cbi_cbiw
    ),
  
  coef(dejure.RCM_ihs_slope_intr_t)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 4.3",
      random_slope = lag_cbi_cbiw
    ),
  coef(dejure.RCM_ihs_slope_intr_t_intercept)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 4.4",
      random_slope = lag_cbi_cbiw
    ) ,
  coef(mundlak_RS)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 5.3",
      random_slope = lag_cbi_cbiw
    )
) |>
  mutate(model = factor(model, levels = c("Model 4.2", "Model 4.3", "Model 4.4", "Model 5.3")))

# Set cname order using Model 4.2 random slopes
cname_order <- combined_slopes |>
  filter(model == "Model 4.2") |>
  arrange(random_slope) |>  
  pull(cname)

combined_slopes <- combined_slopes |>
  mutate(cname = factor(cname, levels = cname_order)) |>
  arrange(cname, model)

# Population-average slopes
fixed_slope <- fixef(dejure.RCM_ihs_slope_intr)["lag_cbi_cbiw"]
fixed_slope_te <- fixef(dejure.RCM_ihs_slope_intr_t)["lag_cbi_cbiw"]
fixed_slope_te_intercept <- fixef(dejure.RCM_ihs_slope_intr_t_intercept)["lag_cbi_cbiw"]
fixed_slope_mundlak <- fixef(mundlak_RS)["lag_cbi_cbiw"]



combined_slopes_with_regions <- combined_slopes %>%
  left_join(
    merged_dataset %>%
      select(cname, Region) %>%
      drop_na()
    %>%
      distinct(cname, .keep_all = TRUE),
    by = "cname"
  ) %>%
  mutate(Region = recode(Region, "na" = "North America", "eap" = "East Asia and Pacific",
                         "eca" = "Europe and Central Asia", "lac" = "Latin America and Carib.",
                         "mena" = "Middle East and North Africa", "sa" = "South Asia",
                         "ssa" = "Sub-Saharan Africa"))




# FIGURE 5
fig5<-ggplot(combined_slopes %>% filter(model != "Model 5.3"),
       aes(x = cname, y = random_slope, group = model, colour = model)) +
  scale_colour_discrete(
    name = "Model Slopes",
    labels = c(
      "turnover_slope" = "Model 4.1",
      "turnover_slope_tec" = "Model 4.3"
    )
  ) +
  geom_hline(
    yintercept = fixed_slope,
    linetype = "dashed",
    colour = "firebrick",
    linewidth = 0.7
  ) +
  geom_hline(
    yintercept = fixed_slope_te,
    linetype = "dashed",
    colour = "green",
    linewidth = 0.7
  ) +
  geom_hline(
    yintercept = fixed_slope_te_intercept,
    linetype = "dashed",
    colour = "blue",
    linewidth = 0.7
  ) +
  geom_point(linewidth = 1) +
  coord_flip() +
  labs(
    x = "Countries",
    y = "Random slope for de-jure CBI"#,
    #title = "Country-specific coefficients for de-jure CBI",
    #subtitle = "Points are random coeffficent slopes per country; dashed lines are the population wide fixed-effect estimates;
    #models are the non-singular ones in Table 4"
    
  ) +
  theme_minimal() +
  theme(axis.text.y = element_blank())
#Figure 11
fig11 <- ggplot(combined_slopes %>% filter(model %in% c("Model 4.4", "Model 5.3")),
       aes(x = cname, y = random_slope, group = model, colour = model)) +
  scale_colour_discrete(
    name = "Model Slopes",
    labels = c(
      "turnover_slope" = "Model 4.1",
      "turnover_slope_tec" = "Model 4.3"
    )
  ) +
  geom_hline(
    yintercept = fixed_slope_mundlak,
    linetype = "dashed",
    colour = "blue",
    linewidth = 0.7
  ) +
  geom_hline(
    yintercept = fixed_slope_te_intercept,
    linetype = "dashed",
    colour = "red",
    linewidth = 0.7
  ) +
  geom_point(linewidth = 1) +
  coord_flip() +
  labs(
    x = "Countries",
    y = "Random slope for de-jure CBI"#,
    #title = "Country-specific coefficients for de-jure CBI",
    #subtitle = "Points are random coeffficent slopes per country; dashed lines are the population wide fixed-effect estimates;
    #models are the non-singular ones in Table 4"
    
  ) +
  theme_minimal() +
  theme(axis.text.y = element_blank())


#Investigating Model 4.4 based on regions (Figure 8)
set.seed(123) #For the jittering component to be reproducable
fig8<-ggplot(
  combined_slopes_with_regions %>% 
    filter(model == "Model 4.4"),
  aes(x = Region, y = random_slope, colour = Region)
) +
  geom_boxplot(
    aes(fill = Region),
    alpha = 0.25,
    outlier.shape = NA,
    colour = "grey35"
  ) +
  geom_jitter(
    width = 0.12,
    size = 2,
    alpha = 0.8
  ) +
  coord_flip() +
  labs(
    x = "Regions",
    y = "Country specific slopes (Model 4.4)",
    #title = "Country-specific coefficients for de-jure CBI",
    
    colour = "Region",
    fill = "Region"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

#Figure 12
fig12<-ggplot(
  combined_slopes_with_regions %>% 
    filter(model == "Model 5.3"),
  aes(x = Region, y = random_slope, colour = Region)
) +
  geom_boxplot(
    aes(fill = Region),
    alpha = 0.25,
    outlier.shape = NA,
    colour = "grey35"
  ) +
  geom_jitter(
    width = 0.12,
    size = 2,
    alpha = 0.8
  ) +
  coord_flip() +
  labs(
    x = "Regions",
    y = "Country specific slopes (Model 5.3)",
    #title = "Country-specific coefficients for de-jure CBI",
    
    colour = "Region",
    fill = "Region"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


library(dplyr)
library(tibble)
library(lattice)
#Figure 7

qq_data <- bind_rows(
  ranef(dejure.RCM_ihs_slope_intr)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 4.2",
      random_slope = lag_cbi_cbiw
    ),
  
  ranef(dejure.RCM_ihs_slope_intr_t)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 4.3",
      random_slope = lag_cbi_cbiw
    ),
  ranef(dejure.RCM_ihs_slope_intr_t_intercept)$cname |>
    rownames_to_column("cname") |>
    transmute(
      cname,
      model = "Model 4.4",
      random_slope = lag_cbi_cbiw
    )
)
####Mixed Model qqplots Figure 7

fig7<-qqmath(
  ~ random_slope | model,
  data = qq_data,
  layout = c(3, 1),  # 2 columns, 1 row
  #main = "QQ plots of estimated random-slope deviations",
  xlab = "Theoretical Normal quantiles",
  ylab = "Estimated random-slope deviation",
  panel = function(x, ...) {
    panel.qqmath(x, ...)
    panel.qqmathline(x, col = "red", lwd = 2, ...)
  }
)




#Mundlak hypothesis test concerning mean CBIs positive sign
country_means <- mundlak_data %>%
  distinct(cname, mean_cbi_cbiw, mean_polity)


#Figure 9
fig9<-ggplot(country_means, aes(mean_polity, mean_cbi_cbiw)) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = "steelblue") +
  theme_minimal() +
  labs(x = "Mean Polity", y = "Mean CBI"#, title = "Corelation between Democracy and de-jure mean CBI"
       )



country_reform_summary <- mundlak_data %>%
  group_by(cname) %>%
  summarise(
    mean_polity = first(mean_polity),
    total_reforms = sum(reform, na.rm = TRUE),
    n_years = n(),
    reform_rate = total_reforms / n_years,
    .groups = "drop"
  ) %>%   filter(n_years >= 10)
#Figure 10
fig10<-ggplot(country_reform_summary, aes(mean_polity, reform_rate)) +
  geom_point(size = 2.5, alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = "steelblue") +
  theme_minimal() +
  labs(x = "Mean Polity", y = "Reform Rate"#, title = "Corelation between Democracy and Reforms"
       )


print(fig1)
print(fig2)
print(fig5)
print(fig7)
print(fig8)
print(fig9)
print(fig10)
print(fig11)
print(fig12)
