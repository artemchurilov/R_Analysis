#1
h1_data <- data_sample %>%
  mutate(parent_group = recode(q_parent_same, 
                               "Parents native" = "Родители в стране",
                               "Parents immigrant" = "Хотя бы один за рубежом"))
t.test(as.numeric(q_govt_imm) ~ parent_group, data = h1_data)

#2
cor.test(h2_data$age, as.numeric(h2_data$q_govt_imm), method = "spearman", exact = FALSE)

#3
h3_data <- data_sample %>%
  mutate(party_voted = factor(party_voted, 
                              levels = c("Other", "Right", "Right-center", 
                                         "Center", "Left-center", "Left", "Unclassified")))
anova_model <- aov(as.numeric(q_govt_imm) ~ party_voted, data = h3_data)
summary(anova_model)
TukeyHSD(anova_model)

#4
data_sample <- data_sample %>%
  mutate(abs_error = abs(perc_share_foreign - share_foreign_lc))
t.test(abs_error ~ sector_dummy, data = h4_data)
