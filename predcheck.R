library(dplyr)
library(readr)

data <- read_excel("Immigration.xls")
data_clean <- data %>%
  select(
    respondent_ID, country,
    age, sex, university_degree, q_parent_same,
    party_voted, q_govt_imm,
    perc_share_foreign, perc_unemp_imm,
    share_foreign_lc, unemp_imm_lc,
    sector_dummy, household_income
  ) %>%
  na.omit() %>%
  mutate(
    country = factor(country, 
                     levels = c("DE", "FR", "IT", "SE", "UK", "US"),
                     labels = c("Germany", "France", "Italy", "Sweden", "UK", "USA")),
    sex = factor(sex, labels = c("Male", "Female")),
    university_degree = factor(university_degree, labels = c("No degree", "University")),
    q_parent_same = factor(q_parent_same, labels = c("Parents native", "Parents immigrant")),
    party_voted = factor(party_voted, 
                         labels = c("Other", "Right", "Right-center", "Center", 
                                    "Left-center", "Left", "Unclassified"))
  )

set.seed(42)

data_sample <- data_clean %>%
  group_by(country) %>%
  sample_n(size = 80, replace = FALSE) %>%
  ungroup()

glimpse(data_sample)
table(data_sample$country)

write_csv(data_sample, "data_sample.csv")
