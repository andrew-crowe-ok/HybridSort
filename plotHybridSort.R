library(ggplot2)
library(tidyr)
library(dplyr)

plot_data_final <- bench_data %>%
  filter(grepl("/", Name)) %>%
  separate(Name, into = c("n", "k"), sep = "/") %>%
  mutate(
    k = as.numeric(k),
    n = factor(n, levels = sort(unique(as.numeric(n)))), 
    Mean_ms = as.numeric(as.character(Mean)) * 1000
  ) %>%
  group_by(n, k) %>%
  summarise(Mean_ms = mean(Mean_ms, na.rm = TRUE), .groups = 'drop')

ggplot(plot_data_final, aes(x = k, y = Mean_ms, color = n, group = n)) +
  geom_line(linewidth = 1.2, alpha = 0.8) +
  geom_point(size = 3) +
  scale_x_continuous(breaks = c(1, 2, 4, 8, 16, 32, 64)) + 
  theme_minimal(base_size = 14) +
  labs(
    title = "Hybrid Sort: Performance vs. Threshold k",
    subtitle = "Averaged over 5 runs per (n, k) combination",
    x = "Threshold Value (k)",
    y = "Average Runtime (ms)",
    color = "Array Size (n)"
  ) +
  theme(
    legend.position = "right",
    panel.grid.minor = element_blank()
  )