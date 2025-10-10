# Age and gender standardized prevalence across countries
age_groups <- cut(combined_df$age, breaks = c(50, 64, 74, 84, Inf), 
                  labels = c("50-64", "65-74", "75-84", "≥85"))
age_groups <- factor(age_groups, levels = c("50-64", "65-74", "75-84", "≥85"), ordered = TRUE)
combined_df$age_groups <- age_groups

countries <- unique(combined_df$country)
country_prevalences <- list()

for (country in countries) {
  country_data <- combined_df[combined_df$country == country, ]
  
  total_positive <- sum(country_data$sarcopenia)
  total_sample <- nrow(country_data)
  ci_result <- prop.test(total_positive, total_sample)
  
  country_total <- data.frame(
    Measure = c("Total Prevalence", "95% CI Lower", "95% CI Upper"),
    Value = c(
      ci_result$estimate,
      ci_result$conf.int[1],
      ci_result$conf.int[2]
    )
  )
  
  prevalence_ci <- country_data %>% 
    group_by(age_groups, Gender) %>% 
    summarise(
      prevalence = mean(sarcopenia),
      n = n(),
      lower_ci = prop.test(sum(sarcopenia), n())$conf.int[1],  
      upper_ci = prop.test(sum(sarcopenia), n())$conf.int[2]   
    ) %>% 
    ungroup()
  
  weights <- prevalence_ci %>% 
    mutate(weight = n / sum(n)) %>% 
    select(age_groups, Gender, weight)
  
  merged_data <- merge(prevalence_ci, weights, by = c("age_groups", "Gender")) %>% 
    arrange(age_groups)
  
  standardized_prevalence <- sum(merged_data$prevalence * merged_data$weight)
  
  country_prevalences[[country]] <- list(
    group_data = merged_data,
    standardized_prevalence = standardized_prevalence,
    total_prevalence = country_total 
  )
}

all_countries_total <- data.frame()  

for (country in names(country_prevalences)) {
  country_total <- country_prevalences[[country]]$total_prevalence
  country_wide <- country_total %>% 
    mutate(Country = country) %>%  
    pivot_wider(names_from = Measure, values_from = Value)  

  all_countries_total <- rbind(all_countries_total, country_wide)
}
