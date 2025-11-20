linear_regression_custom <- function(x, y) {
  if(length(x) != length(y)) stop("Error: Vectors must have same length!")
  n <- length(x)
  
  mean_x <- mean_custom(x)
  mean_y <- mean_custom(y)
 
  numerator <- 0
  denominator <- 0
  for(i in 1:n) {
    numerator <- numerator + (x[i] - mean_x) * (y[i] - mean_y)
    denominator <- denominator + (x[i] - mean_x)^2
  }
  
  b1 <- numerator / denominator
  b0 <- mean_y - b1 * mean_x
  
  cat("Regression Equation: y =", round(b0, 4), "+", round(b1, 4), "x\n")
  cat("Intercept (b0):", round(b0, 4), "\n")
  cat("Slope (b1):", round(b1, 4), "\n")
  
  # Plot the regression line
  plot(x, y, main = "Linear Regression", xlab = "X", ylab = "Y", pch = 19)
  abline(b0, b1, col = "red")
}

chi_square_gof_custom <- function(observed, expected) {
  if(length(observed) != length(expected)) stop("Error: Vectors must have same length!")
  
  chi_sq <- 0
  for(i in 1:length(observed)) {
    chi_sq <- chi_sq + ((observed[i] - expected[i])^2 / expected[i])
  }
  
  df <- length(observed) - 1
  cat("Chi-square statistic:", chi_sq, "\n")
  cat("Degrees of freedom:", df, "\n")
  
  return(chi_sq)
}

erf_custom <- function(x) {
  sign <- ifelse(x >= 0, 1, -1)
  x <- abs(x)
  t <- 1 / (1 + 0.3275911 * x)
  result <- 1 - ((((1.061405429 * t - 1.453152027) * t + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * exp(-x * x)
  
  return(sign * result)
}

ks_test_custom <- function(x, dist_func, ...) {
  # Kolmogorov-Smirnov test
  n <- length(x)
  sorted_x <- sort(x)
  ecdf_val <- (1:n) / n
  theoretical_cdf <- sapply(sorted_x, dist_func, ...)
  D <- max(abs(ecdf_val - theoretical_cdf))
  
  cat("K-S statistic D:", D, "\n")
  cat("Sample size n:", n, "\n")
  
  return(D)
}

inferential_menu <- function() {
  cat("\nINFERENTIAL STATISTICAL FUNCTIONS:\n")
  cat("a) Linear Regression\n")
  cat("b) Chi Square Goodness of Fit\n")
  cat("c) K-S Test Statistic\n")
  
  choice <- readline(prompt = "Enter your choice (a-c): ")
  
  switch(choice,
         "a" = {
           x_str <- readline(prompt = "Enter x values (comma-separated): ")
           y_str <- readline(prompt = "Enter y values (comma-separated): ")
           
           x <- as.numeric(unlist(strsplit(x_str, ",")))
           y <- as.numeric(unlist(strsplit(y_str, ",")))
           
           x <- x[!is.na(x)]
           y <- y[!is.na(y)]
           
           if(length(x) != length(y)) {
             cat("Error: X and Y must have same length!\n")
             return()
           }
           
           linear_regression_custom(x, y)
         },
         "b" = {
           obs_str <- readline(prompt = "Enter observed frequencies (comma-separated): ")
           exp_str <- readline(prompt = "Enter expected frequencies (comma-separated): ")
           
           observed <- as.numeric(unlist(strsplit(obs_str, ",")))
           expected <- as.numeric(unlist(strsplit(exp_str, ",")))
           
           observed <- observed[!is.na(observed)]
           expected <- expected[!is.na(expected)]
           
           if(length(observed) != length(expected)) {
             cat("Error: Observed and expected must have same length!\n")
             return()
           }
           
           chi_square_gof_custom(observed, expected)
         },
         "c" = {
           data_str <- readline(prompt = "Enter data values (comma-separated): ")
           data <- as.numeric(unlist(strsplit(data_str, ",")))
           data <- data[!is.na(data)]
           
           cat("Available distributions:\n")
           cat("1) Normal\n")
           cat("2) Uniform\n")
           
           dist_choice <- readline(prompt = "Choose distribution (1-2): ")
           
           if(dist_choice == "1") {
             mean_val <- as.numeric(readline(prompt = "Enter mean: "))
             sd_val <- as.numeric(readline(prompt = "Enter standard deviation: "))
             
             normal_cdf <- function(x, mean, sd) {
               # Simple approximation of normal CDF
               z <- (x - mean) / sd
               return(0.5 * (1 + erf_custom(z / sqrt(2))))
             }
             
             ks_test_custom(data, normal_cdf, mean = mean_val, sd = sd_val)
           } else if(dist_choice == "2") {
             a <- as.numeric(readline(prompt = "Enter lower bound a: "))
             b <- as.numeric(readline(prompt = "Enter upper bound b: "))
             
             uniform_cdf <- function(x, a, b) {
               ifelse(x < a, 0, ifelse(x > b, 1, (x - a) / (b - a)))
             }
             
             ks_test_custom(data, uniform_cdf, a = a, b = b)
           } else {
             cat("Invalid distribution choice!\n")
           }
         },
         cat("Invalid choice!\n")
  )
}