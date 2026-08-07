#As these take quite a while, I put them here in a separate file
library(pbkrtest)
set.seed(1234)

#for base mixed models
PBmodcomp(
  dejure.RCM_ihs_slope_intr_t_intercept,
  dejure.RCM_ihs_slope_intr_t,            
  nsim = 5000
)

#for mundlak
PBmodcomp(
  mundlak_RS,
  base_nomundlak,
  nsim = 5000
)