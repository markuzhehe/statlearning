# debugged w gpt because i kept getting errors due to the data structure
# import necessary libraries
library(readr)

# load NOAA data files
NOAAnew <- read_csv("Desktop/statlearning/assignment7/NOAAnew.csv")
NOAAnewA <- read_csv("Desktop/statlearning/assignment7/NOAAnewA.csv")

# activation function using the logistic function
my.logistic <- function(z) { exp(z) / (1 + exp(z)) }

# Normalize function for the year column
normalize_year <- function(year) {
  (year - min(year)) / (max(year) - min(year))
}

# slide 3 code
my.neuralnet <- function(Xrow, w0, hidden, output, num.layers) {
  input.layer.length <- length(Xrow)
  w01_size <- input.layer.length * hidden
  w01_first <- w0[1:w01_size]
  w0_remaining <- w0[-(1:w01_size)]
  w1_first <- matrix(w01_first, nrow = input.layer.length, ncol = hidden)
  z = Xrow %*% w1_first
  a_prev = my.logistic(z)
  
  start_idx <- 1
  for (l in 2:num.layers) {
    w1 <- matrix(w0_remaining[start_idx:(start_idx + hidden * hidden - 1)], 
                 nrow = hidden, ncol = hidden)
    start_idx <- start_idx + hidden * hidden
    z = a_prev %*% w1
    a_prev = my.logistic(z)
  }
  
  w_final <- w0_remaining[start_idx:(start_idx + hidden - 1)]
  out = sum(a_prev * w_final)
  
  if (output == "binary") {
    out = my.logistic(out)
  }
  
  if (is.nan(out) || is.infinite(out)) {
    out <- 0
  }
  
  return(out)
}

# evaluation function to compute loss and predictions
my.eval2.nnet.ml <- function(w0, X, Y, hidden, output, num.layers, lambda) {
  pred <- apply(X, 1, function(Xrow) {
    my.eval1.nnet.ml(Xrow, w0, hidden, output, num.layers)
  })
  
  Y <- as.numeric(Y)
  
  if (output == "binary") {
    llik <- -sum(Y * log(pmax(pred, 1e-10)) + (1 - Y) * log(pmax(1 - pred, 1e-10)))
  } else {
    llik <- sum((pred - Y)^2, na.rm = TRUE) + lambda * sum(w0^2)
  }
  
  if (is.nan(llik) || is.infinite(llik)) {
    llik <- .Machine$double.xmax
  }
  
  return(list(llik = llik, pred = pred, y = Y))
}

# slide 4 code
my.neuralnet.multilayer <- function(X1, Y, hidden = 3, output = "linear", num.layers = 1, lambda = 0) {
  X <- cbind(1, X1)
  input.layer.length <- length(X[1, ])
  w01 <- rnorm(input.layer.length * hidden + (num.layers - 1) * hidden * hidden)
  w02 <- rnorm(hidden)
  w0 <- c(w01, w02)
  
  myoptfunc <- function(w0) {
    my.eval2.nnet.ml(w0, X, Y, hidden, output, num.layers, lambda)$llik
  }
  
  dum <- optim(w0, myoptfunc, method = "CG")
  wfinal <- dum$par
  ss <- dum$val
  
  duh <- my.eval2.nnet.ml(wfinal, X, Y, hidden, output, num.layers, lambda)
  pred <- duh$pred
  y <- as.numeric(duh$y)
  
  if (length(pred) > length(y)) {
    pred <- pred[1:length(y)]
  } else if (length(pred) < length(y)) {
    y <- y[1:length(pred)]
  }
  
  plot(pred, y, main = paste("llik=", duh$llik, "\nSS=", ss), xlab = "Prediction")
  
  list(ss = ss, wfinal = wfinal, ll = duh$llik)
}

# identify the columns in NOAAnewA
common_columns <- intersect(names(NOAAnew), names(NOAAnewA))

# select the last two years from NOAAnew and ensure it matches columns of NOAAnewA
NOAAnew_last_two_years <- NOAAnew[(nrow(NOAAnewA) + 1):nrow(NOAAnew), common_columns, drop = FALSE]

# combine NOAAnewA with the selected rows from NOAAnew to create NOAAnewB
NOAAnewB <- rbind(NOAAnewA[, common_columns, drop = FALSE], NOAAnew_last_two_years)

# convert NOAAnewB to a data frame if it's not already
NOAAnewB <- as.data.frame(NOAAnewB)

# normalize the year column
NOAAnewB$year <- normalize_year(NOAAnewB$year)

# replace NaN values with NA
NOAAnewB[] <- lapply(NOAAnewB, function(x) {
  x[is.nan(as.numeric(x))] <- NA
  return(x)
})

# remove any rows with NA values
NOAAnewB <- na.omit(NOAAnewB)

# run the multi-layer neural network on the extended NOAAnewB dataset
result <- my.neuralnet.multilayer(NOAAnewB[, c(-2)], as.numeric(NOAAnewB[, 2]), hidden = 4, num.layers = 2, lambda = 0.003)

print(str(result))