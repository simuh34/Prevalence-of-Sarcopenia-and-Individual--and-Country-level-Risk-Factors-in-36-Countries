
#1.Model 1-------------------------------------------------------------------------
set.seed(1005)
model1_poisson <- glm(
  sarcopenia ~ age + Gender + education + wealth + marital_status +
    employment_status + smoking + drinking + n_chronic + physical_activity +
    country,
  weights = rescaled_weight,
  family = poisson(link = "log"),  
  data = df
)


#2.Model 2-------------------------------------------------------------------------
model2 <- glm(
  sarcopenia ~ 
    age + Gender + education + wealth + marital_status +
    employment_status + smoking + drinking + n_chronic + physical_activity + 
    Gini_std + Urban_Pop_std + GDP_std + life_exp_std + 
    Population_density_std + labor_force_rate_std + Gender_Development_Index_std,
  weights = rescaled_weight,
  family = poisson(link = "log"),  
  data = df
)

