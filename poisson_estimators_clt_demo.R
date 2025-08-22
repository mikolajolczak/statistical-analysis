sample_size_list <- c(3, 100, 1000)

analyze_estimators <- function(sample_size_list) {
  for (sample_size in sample_size_list) {
    
    n_replications <- 100   # number of repetitions
    lambda <- 2             # Poisson distribution parameter
    
    # Generate Poisson samples (each column = one replication)
    X <- replicate(n_replications, rpois(sample_size, lambda))
    
    # Calculate sample means (estimator of lambda)
    estimators <- colMeans(X)
    
    # Apply Central Limit Theorem standardization
    Y <- sqrt(sample_size * 1 / lambda) * (estimators - lambda)
    
    # Plot histogram of standardized estimators
    plot_title <- paste("Histogram of standardized estimators, sample size =", sample_size, sep = " ")
    hist(Y, breaks = 15, probability = TRUE, col = "blue",
         main = plot_title, xlab = "x", ylab = "Density", xlim = c(-5, 5))
    
    # Overlay standard normal distribution
    curve(dnorm(x, mean = 0, sd = 1), col = "red", lwd = 2, add = TRUE)
  }
}

# Run the analysis
analyze_estimators(sample_size_list)
