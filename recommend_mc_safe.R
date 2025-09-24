# First, let's see what's happening with your data
cat("ROI values:", data$ROI, "\n")
cat("ROI - 1 (profit multiplier):", data$ROI - 1, "\n")
cat("Market sizes:", data$Market_Size_NY / 1e6, "M\n")
cat("Prior year spend:", data$Spend / 1e6, "M\n")

# Monte Carlo that keeps prior year spend as minimums and optimizes additional $3M
monte_carlo_optimize_incremental <- function(base_spend = data$Spend,  # Prior year spend as minimums
                                             additional_budget = 3e6,     # Additional $3M to allocate
                                             growth_variation = 0.3,
                                             roi_variation = 0.15,
                                             n_simulations = 200,
                                             max_market_share = 0.9) {
  
  set.seed(123)
  total_budget <- sum(base_spend) + additional_budget
  results_matrix <- matrix(nrow = n_simulations, ncol = nrow(data))
  profit_vector <- numeric(n_simulations)
  additional_spend_matrix <- matrix(nrow = n_simulations, ncol = nrow(data))
  
  cat("Base spend (prior year):", base_spend / 1e6, "M\n")
  cat("Additional budget to allocate:", additional_budget / 1e6, "M\n")
  cat("Running", n_simulations, "Monte Carlo simulations with incremental optimization...\n")
  
  for (i in 1:n_simulations) {
    # Vary both market size AND ROI
    growth_multipliers <- runif(nrow(data), 1 - growth_variation, 1 + growth_variation)
    roi_multipliers <- runif(nrow(data), 1 - roi_variation, 1 + roi_variation)
    
    simulated_market_size <- data$Market_Size_NY * growth_multipliers
    simulated_roi <- data$ROI * roi_multipliers
    
    # Allocate additional budget on top of base spend
    result <- allocate_incremental_budget(base_spend,
                                          additional_budget,
                                          simulated_market_size,
                                          simulated_roi,
                                          max_market_share)
    
    results_matrix[i, ] <- result$total_spend_strategy
    additional_spend_matrix[i, ] <- result$additional_spend
    profit_vector[i] <- result$net_profit
    
    if (i %% 50 == 0) cat("Completed", i, "simulations\n")
  }
  
  # Calculate statistics for total spend
  mean_total_spend <- colMeans(results_matrix)
  median_total_spend <- apply(results_matrix, 2, median)
  sd_total_spend <- apply(results_matrix, 2, sd)
  
  # Calculate statistics for additional spend only
  mean_additional_spend <- colMeans(additional_spend_matrix)
  median_additional_spend <- apply(additional_spend_matrix, 2, median)
  sd_additional_spend <- apply(additional_spend_matrix, 2, sd)
  
  names(mean_total_spend) <- data$Sport
  names(median_total_spend) <- data$Sport
  names(sd_total_spend) <- data$Sport
  names(mean_additional_spend) <- data$Sport
  names(median_additional_spend) <- data$Sport
  names(sd_additional_spend) <- data$Sport
  
  robust_strategy <- mean_total_spend
  robust_results <- calculate_ny_performance(robust_strategy, data$Market_Size_NY)
  
  return(list(
    Robust_Strategy = robust_strategy,
    Mean_Total_Strategy = mean_total_spend,
    Mean_Additional_Strategy = mean_additional_spend,
    Base_Spend = base_spend,
    Strategy_StdDev = sd_total_spend,
    Robust_Results = robust_results,
    Profit_Distribution = profit_vector,
    All_Strategies = results_matrix,
    All_Additional_Spend = additional_spend_matrix,
    Summary_Stats = data.frame(
      Sport = data$Sport,
      Base_Spend = base_spend,
      Mean_Additional_Spend = mean_additional_spend,
      Mean_Total_Spend = mean_total_spend,
      Median_Total_Spend = median_total_spend,
      StdDev_Total_Spend = sd_total_spend,
      Total_Spend_Percentage = mean_total_spend / sum(mean_total_spend) * 100,
      Additional_Spend_Percentage = mean_additional_spend / additional_budget * 100
    )
  ))
}

# Allocation function for incremental budget
allocate_incremental_budget <- function(base_spend, additional_budget, market_sizes, roi_values, max_market_share) {
  
  # Start with base spend (prior year minimums)
  total_spend_strategy <- base_spend
  remaining_additional <- additional_budget
  
  # Maximum total spend per sport based on market share constraint
  max_total_spend_per_sport <- (market_sizes * max_market_share) / roi_values
  
  # Available capacity for additional spend
  available_capacity <- pmax(0, max_total_spend_per_sport - base_spend)
  
  # Greedy allocation of additional budget: add to sport with highest marginal profit
  while (remaining_additional > 1000 && sum(available_capacity) > 0) {  # $1K tolerance
    
    # Calculate marginal profit for each sport (ROI - 1)
    marginal_profit <- roi_values - 1
    
    # Only consider sports that have available capacity
    can_allocate <- available_capacity > 0
    
    if (!any(can_allocate)) break
    
    # Find sport with highest marginal profit that can still receive money
    eligible_profits <- ifelse(can_allocate, marginal_profit, -Inf)
    best_sport <- which.max(eligible_profits)
    
    # Allocate a chunk to the best sport (but don't exceed available capacity)
    allocation_size <- min(remaining_additional, 
                           available_capacity[best_sport],
                           500000)  # Max $500K per iteration for smoother allocation
    
    total_spend_strategy[best_sport] <- total_spend_strategy[best_sport] + allocation_size
    available_capacity[best_sport] <- available_capacity[best_sport] - allocation_size
    remaining_additional <- remaining_additional - allocation_size
  }
  
  # Distribute any remaining small amount proportionally to available capacity
  if (remaining_additional > 0 && sum(available_capacity) > 0) {
    proportional_allocation <- remaining_additional * (available_capacity / sum(available_capacity))
    total_spend_strategy <- total_spend_strategy + proportional_allocation
  }
  
  # Calculate additional spend (what was added beyond base)
  additional_spend <- total_spend_strategy - base_spend
  
  # Calculate net profit using original ROI (for fair comparison)
  net_profit <- sum(total_spend_strategy * (data$ROI - 1))
  
  return(list(
    total_spend_strategy = total_spend_strategy,
    additional_spend = additional_spend,
    net_profit = net_profit,
    success = TRUE
  ))
}

# Enhanced show function for incremental results
show_incremental_spend_strategy <- function(results, strategy_type = "Incremental") {
  
  strategy_table <- results$Summary_Stats %>%
    mutate(
      Base_Spend_Display = paste0("$", format(Base_Spend / 1e6, nsmall = 1), "M"),
      Additional_Spend_Display = paste0("$", format(Mean_Additional_Spend / 1e6, nsmall = 1), "M"),
      Total_Spend_Display = paste0("$", format(Mean_Total_Spend / 1e6, nsmall = 1), "M"),
      Additional_Pct = round(Additional_Spend_Percentage, 1),
      Total_Pct = round(Total_Spend_Percentage, 1)
    ) %>%
    select(Sport, 
           Base_Spend = Base_Spend_Display,
           Additional_Spend = Additional_Spend_Display,
           Total_Spend = Total_Spend_Display,
           Additional_Pct,
           Total_Pct) %>%
    arrange(desc(parse_number(Total_Spend)))
  
  # Add total row
  total_base <- sum(results$Base_Spend)
  total_additional <- sum(results$Mean_Additional_Strategy)
  total_spend <- sum(results$Mean_Total_Strategy)
  
  total_row <- data.frame(
    Sport = "TOTAL",
    Base_Spend = paste0("$", format(total_base / 1e6, nsmall = 1), "M"),
    Additional_Spend = paste0("$", format(total_additional / 1e6, nsmall = 1), "M"),
    Total_Spend = paste0("$", format(total_spend / 1e6, nsmall = 1), "M"),
    Additional_Pct = 100.0,
    Total_Pct = 100.0
  )
  
  strategy_table <- bind_rows(strategy_table, total_row)
  
  cat("\n=== ", strategy_type, " SPEND STRATEGY (Base + Additional) ===\n")
  print(strategy_table, row.names = FALSE)
  
  invisible(strategy_table)
}

# Run the incremental version
mc_results_incremental <- monte_carlo_optimize_incremental()

# Show results
show_incremental_spend_strategy(mc_results_incremental, "Monte Carlo Incremental")

# Debug
debug_monte_carlo(mc_results_incremental)

# Plot
plot_ny_performance(mc_results_incremental$Robust_Results$Results, mc_results_incremental$Robust_Strategy)