library(ggplot2)
#1
mean_val <- mean(data_sample$perc_share_foreign, na.rm = TRUE)
median_val <- median(data_sample$perc_share_foreign, na.rm = TRUE)


ggplot(data_sample, aes(x = perc_share_foreign)) +
  geom_histogram(fill = "steelblue", alpha = 0.7, bins = 25, boundary = 0) +
  geom_vline(xintercept = mean_val, color = "red", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = median_val, color = "darkgreen", linetype = "dotted", linewidth = 1) +
  annotate("text", x = mean_val, y = Inf, label = sprintf("Среднее: %.1f%%", mean_val), 
           vjust = 2, hjust = -0.1, color = "red", size = 3.5) +
  annotate("text", x = median_val, y = Inf, label = sprintf("Медиана: %.1f%%", median_val), 
           vjust = 4.75, hjust = -0.1, color = "darkgreen", size = 3.5) +
  labs(x = "Воспринимаемая доля иммигрантов, %",
       y = "Количество респондентов") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

ggsave("figures/perc_share_histogram.png", width = 7, height = 5)


#2
ggplot(data_sample, aes(x = factor(q_govt_imm))) +
  geom_bar(fill = "steelblue", alpha = 0.7) +
  labs(x = "Ответ (1=только местные, 7=обо всех)",
       y = "Количество респондентов") +
  theme_minimal()

#3
data_sample$perception_gap <- data_sample$perc_share_foreign - data_sample$share_foreign_lc

ggplot(data_sample, aes(x = country, y = perception_gap, fill = country)) +
  geom_boxplot(alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 0.8) +
  labs(x = "Страна", 
       y = "Ошибка восприятия") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5)) +
  scale_fill_brewer(palette = "Pastel1")

