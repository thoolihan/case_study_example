
plot_ny_performance <- function(ny_results, spend_strategy) {
  # Define the sport order
  sport_order <- c("Golf", "Basketball", "Football", "Tennis", "Badminton", "Table Tennis")
  
  # Create first plot - Stacked Spend Strategy bar chart
  spend_plot <- data.frame(
    Sport = data$Sport,
    Spend = spend_strategy
  ) |>
    mutate(Sport = factor(Sport, levels = rev(sport_order))) |>  # Reversed for stacking
    ggplot(aes(x = 1, y = Spend / 1e6, fill = Sport)) +
    geom_col(width = 0.4) +  # Narrow bar width
    scale_fill_manual(values = setNames(data$Color, data$Sport)) +
    # Add total at the top
    annotate("text", 
             x = 1, 
             y = sum(spend_strategy / 1e6) + max(spend_strategy / 1e6) * 0.05,
             label = paste0("Total: $", round(sum(spend_strategy) / 1e6, 1), "M"),
             size = 4, fontface = "bold", hjust = 0.5) +
    labs(title = "Spend",
         x = "",
         y = "Spend ($M)") +
    theme_minimal() +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none") +
    ylim(0, sum(spend_strategy / 1e6) * 1.1) +
    coord_cartesian(xlim = c(0.7, 1.3))  # Keep same chart width
  
  # Create second plot - Stacked Revenue bar chart with reversed order and narrow bar
  revenue_plot <- ny_results |>
    mutate(Sport = factor(Sport, levels = rev(sport_order))) |>  # Reversed for stacking
    ggplot(aes(x = 1, y = NY_Revenue / 1e6, fill = Sport)) +
    geom_col(width = 0.4) +  # Narrow bar width
    scale_fill_manual(values = setNames(data$Color, data$Sport)) +
    # Add total at the top
    annotate("text", 
             x = 1, 
             y = sum(ny_results$NY_Revenue / 1e6) + max(ny_results$NY_Revenue / 1e6) * 0.05,
             label = paste0("Total: $", round(sum(ny_results$NY_Revenue) / 1e6, 1), "M"),
             size = 4, fontface = "bold", hjust = 0.5) +
    labs(title = "Revenue",
         x = "",
         y = "Revenue ($M)") +
    theme_minimal() +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none") +
    ylim(0, sum(ny_results$NY_Revenue / 1e6) * 1.1) +
    coord_cartesian(xlim = c(0.7, 1.3))  # Keep same chart width
  
  # Create third plot - Stacked Net Profit bar chart with reversed order and narrow bar
  profit_plot <- ny_results |>
    mutate(Sport = factor(Sport, levels = rev(sport_order))) |>  # Reversed for stacking
    ggplot(aes(x = 1, y = Net_Profit / 1e6, fill = Sport)) +
    geom_col(width = 0.4) +  # Narrow bar width
    scale_fill_manual(values = setNames(data$Color, data$Sport)) +
    # Add total at the top
    annotate("text", 
             x = 1, 
             y = sum(ny_results$Net_Profit / 1e6) + max(abs(ny_results$Net_Profit) / 1e6) * 0.1,
             label = paste0("Total: $", round(sum(ny_results$Net_Profit) / 1e6, 1), "M"),
             size = 4, fontface = "bold", hjust = 0.5) +
    labs(title = "Net Profit",
         x = "",
         y = "Net Profit ($M)") +
    theme_minimal() +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          legend.position = "none") +
    # Handle potential negative values
    ylim(min(0, min(ny_results$Net_Profit / 1e6) * 1.1), 
         sum(pmax(ny_results$Net_Profit, 0) / 1e6) * 1.1) +
    coord_cartesian(xlim = c(0.7, 1.3))  # Keep same chart width
  
  # Create fourth plot - Market Share horizontal bar chart with fixed order
  market_share_plot <- ny_results |>
    mutate(Sport = factor(Sport, levels = rev(sport_order))) |>  # Reverse for y-axis
    ggplot(aes(x = NY_Market_Share, y = Sport, fill = Sport)) +
    geom_col() +
    scale_fill_manual(values = setNames(data$Color, data$Sport)) +
    scale_x_continuous(labels = percent_format()) +
    geom_text(aes(label = paste0(round(NY_Market_Share * 100, 1), "%")), 
              hjust = -0.1, size = 3) +
    labs(title = "Market Share",
         x = "Market Share",
         y = "Sport") +
    theme_minimal() +
    theme(legend.position = "none") +
    xlim(0, max(ny_results$NY_Market_Share) * 1.15)
  
  # Combine plots side by side with four columns
  combined_plot <- spend_plot + revenue_plot + profit_plot + market_share_plot + 
    plot_layout(ncol = 4, widths = c(0.5, 0.5, 0.5, 1.5))  # Four panels
  
  return(combined_plot)
}

calculate_ny_performance <- function(spend_strategy, market_size_ny_forecasted = data$Market_Size_NY) {
  # Validate input
  if (!is.numeric(spend_strategy) || length(spend_strategy) != nrow(data)) {
    stop("spend_strategy must be a numeric vector with length equal to number of sports")
  }
  
  if (!is.numeric(market_size_ny_forecasted) || length(market_size_ny_forecasted) != nrow(data)) {
    stop("market_size_ny_forecasted must be a numeric vector with length equal to number of sports")
  }
  
  # Calculate projected NY revenue based on new spend and existing ROI
  ny_revenue <- spend_strategy * data$ROI
  
  # Calculate NY market share (Revenue / Forecasted Market Size)
  ny_market_share <- ny_revenue / market_size_ny_forecasted
  
  # Calculate competitor revenue (remaining market size)
  ny_competitor_revenue <- market_size_ny_forecasted - ny_revenue
  
  # Calculate net profit
  net_profit <- ny_revenue - spend_strategy
  
  # Create result tibble
  result <- tibble(
    Sport = data$Sport,
    NY_Revenue = ny_revenue,
    NY_Competitor_Revenue = ny_competitor_revenue,
    NY_Market_Size = market_size_ny_forecasted,
    NY_Market_Share = ny_market_share,
    Net_Profit = net_profit
  )
  
  # Calculate totals
  total_revenue <- sum(ny_revenue)
  total_net_profit <- sum(net_profit)
  
  # Return list with three objects
  return(list(
    Total_Revenue = total_revenue,
    Total_Net_Profit = total_net_profit,
    Results = result
  ))
}


show_spend_strategy <- function(results, strategy_type = "Optimal") {
  
  # Handle different result structures
  if ("Spend_by_Sport" %in% names(results)) {
    # For deterministic optimization results
    spend_data <- results$Spend_by_Sport
    sport_col <- "Sport"
    spend_col <- "Optimal_Spend"
  } else if ("Summary_Stats" %in% names(results)) {
    # For Monte Carlo results
    spend_data <- results$Summary_Stats
    sport_col <- "Sport"
    spend_col <- "Median_Spend"
  } else if ("Robust_Strategy" %in% names(results)) {
    # For Monte Carlo results using robust strategy directly
    spend_data <- data.frame(
      Sport = data$Sport,
      Spend = results$Robust_Strategy
    )
    sport_col <- "Sport"
    spend_col <- "Spend"
  } else {
    stop("Unknown result structure")
  }
  
  # Create clean table
  strategy_table <- spend_data %>%
    select(all_of(c(sport_col, spend_col))) %>%
    mutate(
      Spend_Rounded = round(!!sym(spend_col) / 1000) * 1000,  # Round to nearest thousand
      Spend_Display = paste0("$", format(Spend_Rounded / 1e6, nsmall = 1), "M"),
      Percentage = round(Spend_Rounded / sum(Spend_Rounded) * 100, 1)
    ) %>%
    select(Sport = !!sym(sport_col), 
           Spend = Spend_Display,
           Percentage = Percentage) %>%
    arrange(desc(parse_number(Spend)))  # Sort by spend amount descending
  
  # Add total row
  total_spend <- sum(spend_data[[spend_col]])
  total_row <- data.frame(
    Sport = "TOTAL",
    Spend = paste0("$", format(total_spend / 1e6, nsmall = 1), "M"),
    Percentage = 100.0
  )
  
  strategy_table <- bind_rows(strategy_table, total_row)
  
  # Print with title
  cat("\n=== ", strategy_type, " SPEND STRATEGY ===\n")
  print(strategy_table, row.names = FALSE)
  
  # Return invisibly for further use
  invisible(strategy_table)
}
