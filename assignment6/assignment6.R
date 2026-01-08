# used gpt to help debug
# function to calculate bootstrap standard error of a statistic
calculate_bootstrap_se <- function(data, statistic_func, nboot=1000) {
  n <- length(data)
  boot_stats <- replicate(nboot, {
    boot_sample <- sample(data, replace=TRUE)
    statistic_func(boot_sample)
  })
  sqrt(var(boot_stats))
}

# original bootstrap confidence interval function (from assignment 3)
original_bootstrapci <- function(data, nboot=10000, alpha=0.05) {
  n <- length(data)
  mean0 <- mean(data)
  sd0 <- sqrt(var(data))
  
  # generate t-statistics
  bootvec <- replicate(nboot, {
    vecb <- sample(data, replace=TRUE)
    meanb <- mean(vecb)
    sdb <- sqrt(var(vecb))
    (meanb - mean0) / (sdb / sqrt(n))
  })
  
  # calculate quantiles
  lq <- quantile(bootvec, alpha/2)
  uq <- quantile(bootvec, 1-alpha/2)
  
  # confidence intervals
  LB <- mean0 - (sd0 / sqrt(n)) * uq
  UB <- mean0 - (sd0 / sqrt(n)) * lq
  
  return(c(lower=LB, upper=UB))
}

# enhanced bootstrap confidence interval function with user-provided statistic
advanced_bootstrapci <- function(data, statistic_func=mean, nboot=10000, alpha=0.05) {
  n <- length(data)
  stat0 <- statistic_func(data)
  
  # calculate standard error using nested bootstrap
  se0 <- calculate_bootstrap_se(data, statistic_func)
  
  # generate bootstrap t-statistics
  bootvec <- replicate(nboot, {
    boot_sample <- sample(data, replace=TRUE)
    stat_b <- statistic_func(boot_sample)
    se_b <- calculate_bootstrap_se(boot_sample, statistic_func)
    (stat_b - stat0) / se_b
  })
  
  # calculate quantiles for confidence interval
  lq <- quantile(bootvec, alpha/2)
  uq <- quantile(bootvec, 1-alpha/2)
  
  # calculate confidence intervals
  LB <- stat0 - se0 * uq
  UB <- stat0 - se0 * lq
  
  return(c(lower=LB, upper=UB))
}

# load the data from xy.pck
source("Desktop/statlearning/assignment6/xy.pck")

# calculate 95% confidence intervals using original method (mean only)
original_ci <- original_bootstrapci(special.sample, alpha=0.05)

# calculate 95% confidence intervals using new method (both mean and median)
mean_ci <- advanced_bootstrapci(special.sample, mean, alpha=0.05)
median_ci <- advanced_bootstrapci(special.sample, median, alpha=0.05)

# display all results
results <- list(
  original_mean_confidence_interval = original_ci,
  new_mean_confidence_interval = mean_ci,
  new_median_confidence_interval = median_ci
)

print(results)