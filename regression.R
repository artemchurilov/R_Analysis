library(ggplot2)

model_simple <- lm(perc_share_foreign ~ share_foreign_lc, data = data_sample)
summary(model_simple)

coefficients <- coef(model_simple)
r_squared <- summary(model_simple)$r.squared
p_value <- summary(model_simple)$coefficients[2, 4]
summary(model_simple)

ggplot(data_sample, aes(x = share_foreign_lc, y = perc_share_foreign)) +
  geom_point(alpha = 0.3, color = "steelblue", size = 1.5) +
  geom_smooth(method = "lm", se = TRUE, color = "darkred", linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.8) +
  annotate("text", x = max(data_sample$share_foreign_lc, na.rm = TRUE) * 0.6, 
           y = max(data_sample$perc_share_foreign, na.rm = TRUE) * 0.9,
           label = sprintf("Y = %.2f %s %.3f×X\nR² = %.3f\np = %.4f", 
                           coefficients[1],
                           ifelse(coefficients[2] >= 0, "+", ""),
                           coefficients[2],
                           r_squared,
                           p_value),
           hjust = 0, size = 4, family = "mono", fill = "white", alpha = 0.8) +
  labs(x = "Фактическая доля иммигрантов в регионе, %",
       y = "Воспринимаемая доля иммигрантов, %") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))