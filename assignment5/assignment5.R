# used chatgpt to debug and optimize
# setting up the environment
library(readr)
library(ggplot2)
library(dplyr)
source("Desktop/statlearning/assignment5/smoother.pck")

NOAAnew <- read_csv("Desktop/statlearning/assignment5/NOAAnew.csv")

# assign x and y
x <- NOAAnew$year
y <- NOAAnew$delta.temp

# basic scatter plot
plot(x, y, main = "Temperature Change Over Time", xlab = "Year", ylab = "Delta Temperature")

# bin Mean Smoothing
bin_result <- bin.mean(x, y, nbin = 10)

# gaussian Mean Smoothing
gauss_mean_result <- gauss.mean(x, y, lambda = 5)

# gaussian Regression Smoothing
gauss_reg_result <- gauss.reg(x, y, lambda = 5)

# add smoothed lines
lines(x[order(x)], bin_result$pred[order(x)], col = "red")
lines(x[order(x)], gauss_mean_result$pred[order(x)], col = "blue")
lines(x[order(x)], gauss_reg_result$pred[order(x)], col = "green")

# add legend to scatter
legend("topright", legend = c("Original", "Bin Mean", "Gaussian Mean", "Gaussian Regression"),
       col = c("black", "red", "blue", "green"), lty = c(NA, 1, 1, 1), pch = c(1, NA, NA, NA))

# calculate and print PRESS statistics
bin_press <- calculate_press(bin_result)
gauss_mean_press <- calculate_press(gauss_mean_result)
gauss_reg_press <- calculate_press(gauss_reg_result)

print(paste("Bin Mean PRESS:", bin_press))
print(paste("Gaussian Mean PRESS:", gauss_mean_press))
print(paste("Gaussian Regression PRESS:", gauss_reg_press))

greedy_random_search <- function(x, y, method, num_iterations = 100, 
                                 initial_param = 10, step_size = 1) {
  best_param <- initial_param
  best_press <- Inf
  
  for (i in 1:num_iterations) {
    # generate a random step
    step <- sample(c(-step_size, step_size), 1)
    new_param <- max(1, best_param + step)  
    
    # apply the smoothing method and calculate PRESS
    if (method == "bin.mean") {
      result <- bin.mean(x, y, nbin = new_param)
    } else if (method == "gauss.mean") {
      result <- gauss.mean(x, y, lambda = new_param)
    } else if (method == "gauss.reg") {
      result <- gauss.reg(x, y, lambda = new_param)
    } else {
      stop("Invalid method specified")
    }
    
    new_press <- calculate_press(result)
    
    # if the new PRESS is better, update the best parameter
    if (new_press < best_press) {
      best_param <- new_param
      best_press <- new_press
    }
  }
  
  return(list(best_param = best_param, best_press = best_press))
}

# find best parameters
set.seed(123)  # for reproducibility

best_bin <- greedy_random_search(x, y, "bin.mean", num_iterations = 100, initial_param = 10)
best_gauss_mean <- greedy_random_search(x, y, "gauss.mean", num_iterations = 100, initial_param = 5)
best_gauss_reg <- greedy_random_search(x, y, "gauss.reg", num_iterations = 100, initial_param = 5)

# print results
print(paste("Best nbin for bin.mean:", best_bin$best_param, "with PRESS:", best_bin$best_press))
print(paste("Best lambda for gauss.mean:", best_gauss_mean$best_param, "with PRESS:", best_gauss_mean$best_press))
print(paste("Best lambda for gauss.reg:", best_gauss_reg$best_param, "with PRESS:", best_gauss_reg$best_press))

# apply smoothing methods with best parameters
best_bin_result <- bin.mean(x, y, nbin = best_bin$best_param)
best_gauss_mean_result <- gauss.mean(x, y, lambda = best_gauss_mean$best_param)
best_gauss_reg_result <- gauss.reg(x, y, lambda = best_gauss_reg$best_param)

# plot results with optimized parameters
plot(x, y, main = "Temperature Change Over Time (Optimized)", xlab = "Year", ylab = "Delta Temperature")
lines(x[order(x)], best_bin_result$pred[order(x)], col = "red")
lines(x[order(x)], best_gauss_mean_result$pred[order(x)], col = "blue")
lines(x[order(x)], best_gauss_reg_result$pred[order(x)], col = "green")
legend("topright", legend = c("Original", "Bin Mean", "Gaussian Mean", "Gaussian Regression"),
       col = c("black", "red", "blue", "green"), lty = c(NA, 1, 1, 1), pch = c(1, NA, NA, NA))

# create a data frame for ggplot with optimized results
optimized_data <- data.frame(
  Year = rep(x, 4),
  Temperature = c(y, best_bin_result$pred, best_gauss_mean_result$pred, best_gauss_reg_result$pred),
  Method = factor(rep(c("Original", "Bin Mean", "Gaussian Mean", "Gaussian Regression"), each = length(x)))
)

# create a ggplot with optimized results
ggplot(optimized_data, aes(x = Year, y = Temperature, color = Method)) +
  geom_point(data = subset(optimized_data, Method == "Original")) +
  geom_line(data = subset(optimized_data, Method != "Original")) +
  theme_minimal() +
  labs(title = "Temperature Change Over Time with Optimized Smoothing Methods",
       x = "Year",
       y = "Delta Temperature") +
  scale_color_manual(values = c("Original" = "black", "Bin Mean" = "red", 
                                "Gaussian Mean" = "blue", "Gaussian Regression" = "green"))