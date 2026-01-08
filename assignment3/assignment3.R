# updated bootstrap function using function from slideshow
my.bootstrapci <- function(vec0, nboot=10000, alpha=0.1) {
  n0 <- length(vec0)
  mean0 <- mean(vec0)
  sd0 <- sqrt(var(vec0))
  
  # generate t-statistics
  bootvec <- replicate(nboot, {
    vecb <- sample(vec0, replace=TRUE)
    meanb <- mean(vecb)
    sdb <- sqrt(var(vecb))
    (meanb - mean0) / (sdb / sqrt(n0))
  })
  
  # calculate bootstrap CI
  lq <- quantile(bootvec, alpha/2)
  uq <- quantile(bootvec, 1-alpha/2)
  
  # confidence intervals
  LB <- mean0 - (sd0 / sqrt(n0)) * uq
  UB <- mean0 - (sd0 / sqrt(n0)) * lq
  NLB <- mean0 - (sd0 / sqrt(n0)) * qt(1 - alpha / 2, n0 - 1)
  NUB <- mean0 + (sd0 / sqrt(n0)) * qt(1 - alpha / 2, n0 - 1)
  
  list(bootstrap.confidence.interval = c(LB, UB),
       normal.confidence.interval = c(NLB, NUB))
}

# simulation function from slideshow
Simfunc <- function(mu.val = 3, n, alpha = 0.1, nsim = 1000) {
  cvec.boot <- numeric(nsim)
  cvec.norm <- numeric(nsim)
  mulnorm <- exp(mu.val + 1 / 2)  # true mean of the lognormal distribution
  
  for (i in 1:nsim) {
    vec.sample <- rlnorm(n, mu.val)
    boot.list <- my.bootstrapci(vec.sample, alpha = alpha)
    
    boot.conf <- boot.list$bootstrap.confidence.interval
    norm.conf <- boot.list$normal.confidence.interval
    
    cvec.boot[i] <- (boot.conf[1] < mulnorm) && (boot.conf[2] > mulnorm)
    cvec.norm[i] <- (norm.conf[1] < mulnorm) && (norm.conf[2] > mulnorm)
  }
  
  list(boot.coverage = mean(cvec.boot),
       norm.coverage = mean(cvec.norm))
}

# run the simulations for different n and alpha values
results <- list()

for (n in c(3, 10, 30, 100)) {
  for (alpha in c(0.1, 0.05)) {
    sim_result <- Simfunc(mu.val = 3, n = n, alpha = alpha, nsim = 1000)
    results[[paste0("n=", n, "_alpha=", alpha)]] <- sim_result
  }
}

# display the results in a readable format 
results
