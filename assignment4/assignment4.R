# load necessary libraries
library(ISLR)
library(leaps)
library(lars)
library(caret)
library(dplyr)

# load the Auto dataset
data(Auto)

# function to remove constant and non-numeric predictors (i was having a big issue w this so chatgpt helped with)
remove_constant_and_non_numeric <- function(data) {
  data <- data %>%
    select(where(~ is.numeric(.) & length(unique(.)) > 1))
  return(data)
}

# function to convert columns to numeric and handle NAs (this too)
convert_to_numeric <- function(data) {
  data[] <- lapply(data, function(x) as.numeric(as.character(x)))
  return(data)
}

# leaps model selector based on Cp and PRESS
leaps_model_selector <- function(data, response, k = 5) {
  if (nrow(data) < 2) return(NULL)  # Not enough data for model fitting
  
  data <- na.omit(data)  # remove null data
  if (nrow(data) < 2) return(NULL)  # not enough data after NAs removed
  
  # run leaps model selection
  leaps_result <- regsubsets(as.formula(paste(response, "~ .")), data = data, nvmax = k, method = "exhaustive", really.big = TRUE)
  
  # check if there are valid models
  if (length(leaps_result$which) == 0) return(NULL)
  
  # find best k models using Cp
  summary_leaps <- summary(leaps_result)
  best_models_cp <- order(summary_leaps$cp)[1:min(k, length(summary_leaps$cp))]
  
  # calculate PRESS for the best k models
  press_values <- sapply(best_models_cp, function(model_num) {
    model_vars <- which(summary_leaps$which[model_num, ])
    formula <- as.formula(paste(response, "~", paste(names(data)[model_vars], collapse = " + ")))
    model <- lm(formula, data = data)
    residuals <- residuals(model)
    press <- sum((residuals / (1 - hatvalues(model)))^2)
    return(press)
  })
  
  best_press_model <- best_models_cp[which.min(press_values)]
  return(best_press_model)
}

# LARS model selector based on Cp and cross-validated MSE
lars_model_selector <- function(data, response, k = 5) {
  if (nrow(data) < 2) return(NULL)  # Not enough data for model fitting
  
  x <- model.matrix(as.formula(paste(response, "~ .")), data = data)[, -1]
  y <- data[[response]]
  
  # check if there are valid predictors
  if (ncol(x) == 0 || length(y) == 0) return(NULL)
  
  lars_result <- lars(x, y)
  
  # best k models using Cp
  cp_values <- summary(lars_result)$Cp
  best_cp_models <- order(cp_values)[1:min(k, length(cp_values))]
  
  # cross-validation for MSE
  cv_result <- cv.lars(x, y)
  best_cv_model <- which.min(cv_result$cv)
  
  return(list(best_cp_model = best_cp_models, best_cv_model = best_cv_model))
}

# combined model selector function for each country
combined_model_selector <- function(data, response, k = 5) {
  # remove constant and non-numeric predictors (issues )
  data <- remove_constant_and_non_numeric(data)
  
  # ensure data types are correct
  data <- convert_to_numeric(data)
  
  # select best models from both selectors
  best_leaps_model <- leaps_model_selector(data, response, k)
  lars_results <- lars_model_selector(data, response, k)
  
  return(list(best_leaps_model = best_leaps_model, best_lars_model = lars_results$best_cv_model))
}

# function to compute model selection for each country
compute_country_models <- function(data, response, country_col, k = 5) {
  results <- list()
  
  # define specific countries you want to analyze (1, 2, 3)
  specific_countries <- unique(data[[country_col]])
  
  for (country in specific_countries) {
    cat("Processing country:", country, "\n")
    
    # subset data for the specific country
    country_data <- subset(data, data[[country_col]] == country)
    
    # check if there is enough data for the country
    if (nrow(country_data) < 2) {
      cat("Not enough data for country:", country, "\n")
      next
    }
    
    # remove the country column from the dataset
    country_data <- country_data[, !(names(country_data) %in% country_col), drop = FALSE]
    
    # split into training and test sets
    set.seed(123)
    trainIndex <- createDataPartition(country_data[[response]], p = .8, list = FALSE)
    train_data <- country_data[trainIndex, , drop = FALSE]
    test_data <- country_data[-trainIndex, , drop = FALSE]
    
    # combine model selection for the country
    combined_result <- combined_model_selector(train_data, response, k)
    
    # store results
    results[[as.character(country)]] <- combined_result
  }
  
  return(results)
}

# example usage for model selection by country
model_results <- compute_country_models(Auto, "mpg", "origin", k = 5)
print(model_results)

# Observations:
# Smaller Sample Sizes: Bootstrap performs better when the sample size is small.
# Medium Sample Sizes: Bootstrap and normal methods are close in performance.
# Large Sample Sizes: Both methods provide highly accurate coverage, with bootstrap slightly outperforming normal.