
#1.Model 1-------------------------------------------------------------------------
model1 <- glm(
  sarcopenia ~ age + Gender + education + wealth + marital_status +
    employment_status + smoking + drinking + n_chronic + physical_activity +
    country,
  weights = rescaled_weight,
  family = poisson(link = "log"),
  data = combined_data
)

#2.Model 3-------------------------------------------------------------------------
model2 <- glm(
  sarcopenia ~ 
    age + Gender + education + wealth + marital_status +
    employment_status + smoking + drinking + n_chronic + physical_activity + 
    + GDP_std + Gini_std + Urban_Pop_std  + Gender_Development_Index_std  + 
    Population_density_std + labor_force_rate_std + life_exp_std ,
  weights = rescaled_weight,
  family = poisson(link = "log"),
  data = combined_data
)
