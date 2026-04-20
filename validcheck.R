library(ggplot2)
library(xtable)
library(dplyr)
library(tidyr)

#1
age_education_check <- data_sample %>%
  mutate(age_group = cut(age,
                         breaks = c(17, 20, 30, 40, 50, 69),
                         labels = c("18-20", "21-30", "31-40", "41-50", "51-69"))) %>%
  group_by(age_group) %>%
  summarise(
    n = n(),
    uni_prop = mean(university_degree == "University", na.rm = TRUE) * 100
  )

ggplot(age_education_check, aes(x = age_group, y = uni_prop, fill = age_group)) +
  geom_col(alpha = 0.8) +
  geom_text(aes(label = round(uni_prop, 1)), vjust = -0.5, size = 3.5) +
  labs(x = "Возрастная группа", 
       y = "Доля с университетским образованием, %") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5)) +
  scale_fill_brewer(palette = "Blues")


data_sample <- data_sample %>%
  filter(!(age < 21 & university_degree == "University"))



#2
edu_income_check <- data_sample %>%
  group_by(university_degree) %>%
  summarise(
    n = n(),
    mean_income = mean(as.numeric(household_income), na.rm = TRUE),
    median_income = median(as.numeric(household_income), na.rm = TRUE)
  )
print(edu_income_check)
print(xtable(edu_income_check, 
             caption = "Доход домохозяйства по уровню образования",
             label = "tab:edu_income",
             digits = c(0, 0, 0, 2, 2)),
      file = "tables/edu_income.tex",
      include.rownames = FALSE,
      tabular.environment = "tabular",
      floating = FALSE)

#3
summary(data_sample)
percent_vars <- data_sample %>%
  select(starts_with("perc_"), starts_with("share_")) %>%
  names()

validation_results <- data.frame(
  variable = percent_vars,
  min = sapply(data_sample[percent_vars], function(x) round(min(x, na.rm = TRUE), 2)),
  max = sapply(data_sample[percent_vars], function(x) round(max(x, na.rm = TRUE), 2)),
  out_of_range = sapply(data_sample[percent_vars], function(x) sum(x < 0 | x > 100, na.rm = TRUE))
)

print(validation_results)
