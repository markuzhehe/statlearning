fdr_analysis <- function(p_values, Q, independent = TRUE) {
  # sort P values
  sorted_p <- sort(p_values)
  
  # count tests
  m <- length(p_values)
  
  # calculate the line
  if (independent) {
    line <- Q * (1:m) / m
  } else {
    line <- Q * (1:m) / (m * sum(1 / (1:m)))
  }
  
  # find P* (largest P value < line)
  P_star <- max(sorted_p[sorted_p <= line])
  
  # identify interesting tests
  interesting <- p_values <= P_star
  
  # debugging information
  cat("Length of sorted_p:", length(sorted_p), "\n")
  cat("Length of line:", length(line), "\n")
  cat("P_star:", P_star, "\n")
  cat("Number of interesting p-values:", sum(interesting), "\n")
  
  # create the plot
  plot(1:m, sorted_p, main = "FDR Analysis", 
       xlab = "Rank", ylab = "P-value", 
       pch = 20, col = "black",
       ylim = c(0, max(sorted_p[sorted_p < 1])))  # Adjust y-axis limits
  
  # add Q-line
  lines(1:m, line, col = "blue", lty = 2)
  
  # add line for interesting p-values
  interesting_indices <- which(sorted_p <= P_star)
  lines(interesting_indices, sorted_p[interesting_indices], col = "red", lwd = 2)
  
  legend("topleft", legend = c("P-values", "Q-line", "Interesting"),
         col = c("black", "blue", "red"), pch = c(20, NA, NA), lty = c(NA, 2, 1))
  
  # return results
  list(
    interesting = which(interesting),
    independence_assumed = independent,
    P_star = P_star
  )
}

# test the function with provided vectors
psmall.renal <- c(0.0001, 0.0004, 0.0019, 0.0095, 0.0201, 0.0278, 0.0298, 0.0344, 0.0459, 0.3240, 0.4262, 0.5719, 0.6528, 0.7590, 1.000)
plarge.renal <- c(0.000005, 0.000008, 0.000024, 0.000028, 0.000048, 0.000048, 0.000055, 0.000057, 0.000089, 0.000127, 0.000217, 0.000251, 0.000269, 0.000288, 0.000345, 0.000361, 0.000436, 0.000449, 0.000482, 0.000569, 0.000579, 0.000669, 0.000704, 0.000992, 0.001148, 0.001197, 0.001321, 0.001479, 0.001572, 0.001819, 0.002143, 0.002662, 0.002809, 0.003087, 0.003941, 0.004714, 0.005533, 0.006193, 0.006536, 0.007805, 0.008042, 0.008389, 0.008542, 0.009350, 0.009876)

# run analysis for psmall.renal
cat("Results for psmall.renal:\n")
result_small <- fdr_analysis(psmall.renal, Q = 0.05, independent = TRUE)
print(result_small)

# run analysis for plarge.renal
cat("\nResults for plarge.renal:\n")
result_large <- fdr_analysis(plarge.renal, Q = 0.05, independent = TRUE)
print(result_large)