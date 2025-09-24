# First, let's see what's happening with your data
cat("ROI values:", data$ROI, "\n")
cat("ROI - 1 (profit multiplier):", data$ROI - 1, "\n")
cat("Market sizes:", data$Market_Size_NY / 1e6, "M\n")

# The problem is likely that Basketball has ROI=3 while others are much lower
# So it always gets priority regardless of market size changes

# Let's create a Monte Carlo that varies ROI as well as market size
monte_carlo_optimize_v3 <- function(total_budget = 24e6, 
                                    growth_variation = 0.3,
                                    roi_variation = 0.15,  # Vary ROI by ±15%
                                    n_simulations = 200,
                                    max_market_share = 0.9,
                                    min_spend_per_sport = 800000) {
  
  set.seed(123)
  results_matrix <- matrix(nrow = n_simulations, ncol = nrow(data))
  profit_vector <- numeric(n_simulations)
  
  cat("Running", n_simulations, "Monte Carlo simulations with ROI variation...\n")
  
  for (i in 1:n_simulations) {
    # Vary both market size AND ROI
    growth_multipliers <- runif(nrow(data), 1 - growth_variation, 1 + growth_variation)
    roi_multipliers <- runif(nrow(data), 1 - roi_variation, 1 + roi_variation)
    
    simulated_market_size <- data$Market_Size_NY * growth_multipliers
    simulated_roi <- data$ROI * roi_multipliers
    
    # Allocate based on simulated ROI and market constraints
    result <- allocate_with_varied_roi(total_budget, 
                                       simulated_market_size,
                                       simulated_roi,
                                       max_market_share,
                                       min_spend_per_sport)
    
    results_matrix[i, ] <- result$spend_strategy
    profit_vector[i] <- result$net_profit
    
    if (i %% 50 == 0) cat("Completed", i, "simulations\n")
  }
  
  # Calculate statistics
  mean_spend <- colMeans(results_matrix)
  median_spend <- apply(results_matrix, 2, median)
  sd_spend <- apply(results_matrix, 2, sd)
  
  names(mean_spend) <- data$Sport
  names(median_spend) <- data$Sport
  names(sd_spend) <- data$Sport
  
  robust_strategy <- mean_spend
  robust_results <- calculate_ny_performance(robust_strategy, data$Market_Size_NY)
  
  return(list(
    Robust_Strategy = robust_strategy,
    Mean_Strategy = mean_spend,
    Strategy_StdDev = sd_spend,
    Robust_Results = robust_results,
    Profit_Distribution = profit_vector,
    All_Strategies = results_matrix,
    Summary_Stats = data.frame(
      Sport = data$Sport,
      Mean_Spend = mean_spend,
      Median_Spend = median_spend,
      StdDev_Spend = sd_spend,
      Spend_Percentage = mean_spend / total_budget * 100,
      Min_Spend = apply(results_matrix, 2, min),
      Max_Spend = apply(results_matrix, 2, max)
    )
  ))
}

# Allocation function that uses varied ROI
allocate_with_varied_roi <- function(total_budget, market_sizes, roi_values, max_market_share, min_spend) {
  
  # Start with minimum spend
  spend_strategy <- rep(min_spend, length(roi_values))
  remaining_budget <- total_budget - sum(spend_strategy)
  
  # Maximum spend per sport based on market share constraint
  max_spend_per_sport <- (market_sizes * max_market_share) / roi_values
  max_spend_per_sport <- pmax(max_spend_per_sport, min_spend)  # Ensure at least min_spend
  
  # Greedy allocation: keep adding to the sport with highest marginal profit
  while (remaining_budget > 10000) {  # $10K tolerance
    # Calculate marginal profit for each sport (ROI - 1)
    marginal_profit <- roi_values - 1
    
    # Only consider sports that haven't hit their constraint
    can_allocate <- spend_strategy < max_spend_per_sport
    
    if (!any(can_allocate)) break
    
    # Find sport with highest marginal profit that can still receive money
    eligible_profits <- ifelse(can_allocate, marginal_profit, -Inf)
    best_sport <- which.max(eligible_profits)
    
    # Allocate a chunk to the best sport (but don't exceed constraint)
    allocation_size <- min(remaining_budget, 
                           max_spend_per_sport[best_sport] - spend_strategy[best_sport],
                           1000000)  # Max $1M per iteration
    
    spend_strategy[best_sport] <- spend_strategy[best_sport] + allocation_size
    remaining_budget <- remaining_budget - allocation_size
  }
  
  # Distribute any remaining small amount proportionally
  if (remaining_budget > 0) {
    available_capacity <- pmax(0, max_spend_per_sport - spend_strategy)
    if (sum(available_capacity) > 0) {
      proportional_allocation <- remaining_budget * (available_capacity / sum(available_capacity))
      spend_strategy <- spend_strategy + proportional_allocation
    }
  }
  
  # Calculate net profit using original ROI (for fair comparison)
  net_profit <- sum(spend_strategy * (data$ROI - 1))
  
  return(list(
    spend_strategy = spend_strategy,
    net_profit = net_profit,
    success = TRUE
  ))
}

# Run the new version
mc_results_v3 <- monte_carlo_optimize_v3()

# Debug the new results
debug_monte_carlo(mc_results_v3)

# Show strategy
show_spend_strategy(mc_results_v3, "Monte Carlo with ROI Variation")
plot_ny_performance(mc_results_v3$Robust_Results$Results, mc_results_v3$Robust_Strategy)
