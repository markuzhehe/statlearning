#I USED CHATGPT AND STACKED OVERFLOW TO HELP DEBUG, I DIDNT USE CODEDAY3/4 FOR BOOTSTRAPPING BECAUSE IT CONFUSED ME BUT I DID USE THEM AS A GUIDE****

#setting up the environment
library(readr)
source("Desktop/statlearning/assignment2/codeday2.pck")
source("Desktop/statlearning/assignment2/codeday3.pck")
source("Desktop/statlearning/assignment2/codeday4.pck")



NOAA <- read_csv("Desktop/statlearning/assignment2/NOAAnew.csv")
NOAA.mat<-as.matrix(NOAA)
NOAA.mat


#building a function
plot_spline_with_ci <- function(data, x_col, y_col, apply_sqrt = FALSE, conf_interval_type = "residual", conf_level = 0.95, num_bootstrap = 1000) {
  
  #choose x and y
  x <- data[[x_col]]
  y <- data[[y_col]]
  
  #sqrt parameters
  if (apply_sqrt) {
    y <- sqrt(y)
  }
  
  #plot the original data
  plot(x, y, xlab = colnames(data)[x_col], ylab = colnames(data)[y_col], main = "Fitted Spline and Confidence Intervals")
  
  #fit smoothing spline
  spline_default <- smooth.spline(x, y)
  
  #fit smoothing spline w 2 dof
  spline_df2 <- smooth.spline(x, y, df = 2)
  
  #plot the default smoothing spline
  lines(spline_default, col = "red")
  
  #plot the smoothing spline w 2 dof
  lines(spline_df2, col = "blue")
  
  #f test
  rss_default <- sum((y - predict(spline_default, x)$y) ^ 2)
  rss_df2 <- sum((y - predict(spline_df2, x)$y) ^ 2)
  
  #dof for models
  df_default <- spline_default$df
  df_df2 <- spline_df2$df
  
  #F-statistic
  f_stat <- ((rss_df2 - rss_default) / (df_default - df_df2)) / (rss_default / (length(x) - df_default))
  
  #p-value 
  p_value <- pf(f_stat, df1 = (df_default - df_df2), df2 = (length(x) - df_default), lower.tail = FALSE)
  
  cat("F-statistic:", f_stat, "\nP-value:", p_value, "\n")
  
  #create a df to store bootstrap
  bootstrap_results <- matrix(NA, nrow = num_bootstrap, ncol = length(x))
  
  #perform bootstrap resampling
  for (i in 1:num_bootstrap) {
    #resample data
    indices <- sample(1:length(x), replace = TRUE)
    x_boot <- x[indices]
    y_boot <- y[indices]
    
    #fit the smoothing spline for bootstrap 
    spline_boot <- smooth.spline(x_boot, y_boot)
    
    #predict the spline values on the original x-values
    bootstrap_results[i, ] <- predict(spline_boot, x)$y
  }
  
  #ci for each point
  lower_ci <- apply(bootstrap_results, 2, quantile, probs = (1 - conf_level) / 2)
  upper_ci <- apply(bootstrap_results, 2, quantile, probs = 1 - (1 - conf_level) / 2)
  
  #plot ci
  matlines(x, cbind(lower_ci, upper_ci), lty = 2, col = "green")
  
  return(list(spline_default = spline_default, spline_df2 = spline_df2, f_stat = f_stat, p_value = p_value))
  
}

plot_spline_with_ci(NOAA, x_col = 3, y_col = 2, apply_sqrt = TRUE)
