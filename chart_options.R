# Create the data with custom colors
profit_data <- data.frame(
  Strategy = c("Current Year", "Strategy Safe", "Strategy Robust", "Strategy Max"),
  Profit = c(17.9, 23.9, 33.5, 36.7),
  Color = c("gray", "blue", "green", "red")
)

# Create bar plot ordered by value ascending
profit_data |>
  mutate(Strategy = reorder(Strategy, Profit)) |>  # Order by profit value
  ggplot(aes(x = Strategy, y = Profit, fill = Strategy)) +
  geom_col(alpha = 0.8) +
  scale_fill_manual(values = c("Current Year" = "gray", 
                               "Strategy Safe" = "blue", 
                               "Strategy Robust" = "green", 
                               "Strategy Max" = "red")) +
  geom_text(aes(label = paste0("$", Profit, "M")), 
            vjust = -0.5, size = 4, fontweight = "bold") +
  labs(title = "Net Profit Comparison by Strategy",
       x = "Strategy",
       y = "Net Profit ($M)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none") +
  ylim(0, max(profit_data$Profit) * 1.1)