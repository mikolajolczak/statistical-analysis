require(ggplot2)

# Function to calculate the power of a two-sample t-test (assuming equal variances)
calculate_ttest_power <- function(sample_size, delta, sigma_x, sigma_y, alpha = 0.05, n_simulations = 10000) {
  
  significant_results <- 0
  
  for (i in 1:n_simulations) {
    
    x <- rnorm(sample_size, mean = 0, sd = sigma_x)
    y <- rnorm(sample_size, mean = delta, sd = sigma_y)
    
    test_result <- t.test(x, y, var.equal = TRUE)
    
    if (test_result$p.value < alpha) {
      significant_results <- significant_results + 1
    }
  }
  
  power <- significant_results / n_simulations
  return(power)
}

# Function to calculate the power of the Wilcoxon rank-sum test
calculate_wilcoxon_power <- function(sample_size, delta, sigma_x, sigma_y, alpha = 0.05, n_simulations = 10000) {
  
  significant_results <- 0
  
  for (i in 1:n_simulations) {
    
    x <- rnorm(sample_size, mean = 0, sd = sigma_x)
    y <- rnorm(sample_size, mean = delta, sd = sigma_y)
    
    test_result <- wilcox.test(x, y)
    
    if (test_result$p.value < alpha) {
      significant_results <- significant_results + 1
    }
  }
  
  power <- significant_results / n_simulations
  return(power)
}

# Parameters
sample_size_list <- c(30, 50, 70)
sigma_x_list <- c(0.5, 0.75, 1, 1.25, 1.5)
sigma_y_list <- c(0.5, 0.75, 1, 1.25, 1.5)
delta_values <- seq(-1, 1, by = 0.05)

# Analyze how power changes with sample size
analyze_sample_size_change <- function(sample_size_list, sigma_x, sigma_y) {
  for (sample_size in sample_size_list) {
    
    wilcoxon_power <- sapply(delta_values, function(delta) calculate_wilcoxon_power(sample_size, delta, sigma_x, sigma_y))
    ttest_power <- sapply(delta_values, function(delta) calculate_ttest_power(sample_size, delta, sigma_x, sigma_y))
    
    results <- data.frame(
      delta = delta_values,
      power_ttest = ttest_power,
      power_wilcoxon = wilcoxon_power
    )
    
    # Find minimum delta for reaching ~80% power
    min_delta_ttest <- delta_values[which.min(abs(results$power_ttest - 0.8))]
    min_delta_wilcox <- delta_values[which.min(abs(results$power_wilcoxon - 0.8))]
    
    print(paste("Min delta (t-test), sample size =", sample_size, "σ_x =", sigma_x, "σ_y =", sigma_y, ":", min_delta_ttest))
    print(paste("Min delta (Wilcoxon), sample size =", sample_size, "σ_x =", sigma_x, "σ_y =", sigma_y, ":", min_delta_wilcox))
    
    plot_title <- paste("Power comparison: t-test vs Wilcoxon\nSample size =", sample_size, "σ_x =", sigma_x, "σ_y =", sigma_y) 
    
    plot <- ggplot(results, aes(x = delta)) +
      geom_line(aes(y = power_ttest, color = "t-test")) +
      geom_line(aes(y = power_wilcoxon, color = "Wilcoxon")) +
      labs(title = plot_title,
           x = "delta (difference in means)",
           y = "Test power") +
      scale_color_manual("", values = c("t-test" = "red", "Wilcoxon" = "blue")) +
      theme_minimal()
    
    print(plot)
  }
}

# Analyze how power changes when σ_x = σ_y and varies together
analyze_equal_sigma_change <- function(sample_size, sigma_list) {
  for (sigma in sigma_list) {
    
    wilcoxon_power <- sapply(delta_values, function(delta) calculate_wilcoxon_power(sample_size, delta, sigma, sigma))
    ttest_power <- sapply(delta_values, function(delta) calculate_ttest_power(sample_size, delta, sigma, sigma))
    
    results <- data.frame(
      delta = delta_values,
      power_ttest = ttest_power,
      power_wilcoxon = wilcoxon_power
    )
    
    min_delta_ttest <- delta_values[which.min(abs(results$power_ttest - 0.8))]
    min_delta_wilcox <- delta_values[which.min(abs(results$power_wilcoxon - 0.8))]
    
    print(paste("Min delta (t-test), sample size =", sample_size, "σ_x =", sigma, "σ_y =", sigma, ":", min_delta_ttest))
    print(paste("Min delta (Wilcoxon), sample size =", sample_size, "σ_x =", sigma, "σ_y =", sigma, ":", min_delta_wilcox))
    
    plot_title <- paste("Power comparison: t-test vs Wilcoxon\nSample size =", sample_size, "σ_x =", sigma, "σ_y =", sigma) 
    
    plot <- ggplot(results, aes(x = delta)) +
      geom_line(aes(y = power_ttest, color = "t-test")) +
      geom_line(aes(y = power_wilcoxon, color = "Wilcoxon")) +
      labs(title = plot_title,
           x = "delta (difference in means)",
           y = "Test power") +
      scale_color_manual("", values = c("t-test" = "red", "Wilcoxon" = "blue")) +
      theme_minimal()
    
    print(plot)
  }
}

# Analyze how power changes when σ_x ≠ σ_y
analyze_unequal_sigma_change <- function(sample_size, sigma_x_list, sigma_y_list) {
  processed_combinations <- list()
  
  for (sigma_x in sigma_x_list) {
    for (sigma_y in sigma_y_list) {
      if (sigma_x == sigma_y) {
        next
      }
      
      combo <- paste(sigma_x, sigma_y, sep = "-")
      reverse_combo <- paste(sigma_y, sigma_x, sep = "-")
      
      if (combo %in% processed_combinations || reverse_combo %in% processed_combinations) {
        next
      }
      
      processed_combinations <- c(processed_combinations, combo)
      
      wilcoxon_power <- sapply(delta_values, function(delta) calculate_wilcoxon_power(sample_size, delta, sigma_x, sigma_y))
      ttest_power <- sapply(delta_values, function(delta) calculate_ttest_power(sample_size, delta, sigma_x, sigma_y))
      
      results <- data.frame(
        delta = delta_values,
        power_ttest = ttest_power,
        power_wilcoxon = wilcoxon_power
      )
      
      min_delta_ttest <- delta_values[which.min(abs(results$power_ttest - 0.8))]
      min_delta_wilcox <- delta_values[which.min(abs(results$power_wilcoxon - 0.8))]
      
      print(paste("Min delta (t-test), sample size =", sample_size, "σ_x =", sigma_x, "σ_y =", sigma_y, ":", min_delta_ttest))
      print(paste("Min delta (Wilcoxon), sample size =", sample_size, "σ_x =", sigma_x, "σ_y =", sigma_y, ":", min_delta_wilcox))
      
      plot_title <- paste("Power comparison: t-test vs Wilcoxon\nSample size =", sample_size, "σ_x =", sigma_x, "σ_y =", sigma_y) 
      
      plot <- ggplot(results, aes(x = delta)) +
        geom_line(aes(y = power_ttest, color = "t-test")) +
        geom_line(aes(y = power_wilcoxon, color = "Wilcoxon")) +
        labs(title = plot_title,
             x = "delta (difference in means)",
             y = "Test power") +
        scale_color_manual("", values = c("t-test" = "red", "Wilcoxon" = "blue")) +
        theme_minimal()
      
      print(plot)
    }
  }
}


# Run analyses
analyze_sample_size_change(sample_size_list, sigma_x_list[3], sigma_y_list[3])
analyze_equal_sigma_change(sample_size_list[1], sigma_x_list)
analyze_unequal_sigma_change(sample_size_list[1], sigma_x_list, sigma_y_list)
