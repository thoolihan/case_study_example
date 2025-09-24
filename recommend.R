library(tidyverse)
library(scales)
library(patchwork)
library(nloptr)


options(scipen = 999)

source("load_data.R")

source("shared.R")

# test with last year
current_year <- calculate_ny_performance(data$Spend, data$Market_Size)
plot_ny_performance(current_year$Results, data$Spend)

optimize_spend_strategy <- function(total_budget = 24e6, market_size_ny_forecasted = data$Market_Size_NY) {
  
  # Objective function to maximize (we minimize the negative)
  objective_function <- function(spend_strategy) {
    # Calculate net profit: (spend * ROI) - spend = spend * (ROI - 1)
    net_profit <- spend_strategy * (data$ROI - 1)
    total_net_profit <- sum(net_profit)
    return(-total_net_profit)  # Negative because we're minimizing
  }
  
  # Gradient of objective function
  objective_gradient <- function(spend_strategy) {
    # Gradient is just -(ROI - 1) for each sport
    return(-(data$ROI - 1))
  }
  
  # Equality constraint: sum of spend must equal total budget
  equality_constraint <- function(spend_strategy) {
    return(sum(spend_strategy) - total_budget)
  }
  
  # Gradient of equality constraint
  equality_gradient <- function(spend_strategy) {
    return(rep(1, length(spend_strategy)))
  }
  
  # Inequality constraint: market share <= 100% for each sport
  inequality_constraint <- function(spend_strategy) {
    # Revenue for each sport
    revenue <- spend_strategy * data$ROI
    # Market share for each sport (should be <= 1.0)
    market_share <- revenue / market_size_ny_forecasted
    # Return negative values (nloptr expects g(x) <= 0)
    return(market_share - 1.0)
  }
  
  # Gradient of inequality constraint
  inequality_gradient <- function(spend_strategy) {
    # Gradient of market_share - 1 = (ROI * spend_strategy) / market_size - 1
    # d/d(spend) = ROI / market_size for each sport
    grad_matrix <- diag(data$ROI / market_size_ny_forecasted)
    return(grad_matrix)
  }
  
  # Initial guess (equal allocation)
  initial_spend <- rep(total_budget / nrow(data), nrow(data))
  
  # Lower bounds (can't spend negative)
  lower_bounds <- rep(0, nrow(data))
  
  # Upper bounds (maximum spend that gives 100% market share)
  upper_bounds <- market_size_ny_forecasted / data$ROI
  
  # Solve optimization
  result <- nloptr(
    x0 = initial_spend,
    eval_f = objective_function,
    eval_grad_f = objective_gradient,
    eval_g_eq = equality_constraint,
    eval_jac_g_eq = equality_gradient,
    eval_g_ineq = inequality_constraint,
    eval_jac_g_ineq = inequality_gradient,
    lb = lower_bounds,
    ub = upper_bounds,
    opts = list(
      algorithm = "NLOPT_LD_SLSQP",
      maxeval = 1000,
      xtol_rel = 1e-8
    )
  )
  
  optimal_spend <- result$solution
  names(optimal_spend) <- data$Sport
  
  # Get the performance results for this optimal strategy
  optimal_results <- calculate_ny_performance(optimal_spend, market_size_ny_forecasted)
  
  # Return comprehensive results
  return(list(
    Optimal_Spend_Strategy = optimal_spend,
    Optimal_Results = optimal_results,
    Total_Net_Profit = optimal_results$Total_Net_Profit,
    Total_Revenue = optimal_results$Total_Revenue,
    Convergence_Status = result$status,
    Max_Possible_Spend_Per_Sport = upper_bounds,
    Spend_by_Sport = data.frame(
      Sport = data$Sport,
      Optimal_Spend = optimal_spend,
      ROI = data$ROI,
      Spend_Percentage = optimal_spend / total_budget * 100,
      Market_Share = optimal_results$Results$NY_Market_Share * 100
    )
  ))
}
# Find optimal strategy
optimal_solution <- optimize_spend_strategy()

# View results
print("Optimal Spend Strategy:")
print(optimal_solution$Spend_by_Sport)

cat("\nTotal Net Profit:", scales::dollar(optimal_solution$Total_Net_Profit))
cat("\nTotal Revenue:", scales::dollar(optimal_solution$Total_Revenue))

# Plot the optimal results
plot_ny_performance(optimal_solution$Optimal_Results$Results, optimal_solution$Spend_by_Sport$Optimal_Spend)

show_spend_strategy(optimal_solution, "Extreme Strategy")