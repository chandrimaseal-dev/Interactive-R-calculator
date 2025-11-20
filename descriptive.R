mean_custom <- function(x) {
  n <- length(x)
  if(n == 0) stop("Error: Empty vector!")
  sum <- 0
  for(i in 1:n) {
    sum <- sum + x[i]
  }
  return(sum / n)
}

median_custom <- function(x) {
  n <- length(x)
  if(n == 0) stop("Error: Empty vector!")
  sorted_x <- sort(x)
  
  if(n %% 2 == 1) {
    # Odd number of elements
    return(sorted_x[(n + 1) %/% 2])
  } else {
    # Even number of elements
    mid <- n %/% 2
    return((sorted_x[mid] + sorted_x[mid + 1]) / 2)
  }
}

mode_custom <- function(x) {
  if(length(x) == 0) stop("Error: Empty vector!")
  
  freq <- table(x)
  max_freq <- max(freq)
  modes <- as.numeric(names(freq[freq == max_freq]))
  
  if(length(modes) == length(x)) {
    return("No mode - all values are unique")
  } else {
    return(modes)
  }
}

variance_custom <- function(x) {
  n <- length(x)
  if(n < 2) stop("Error: Need at least 2 observations!")
  
  mean_val <- mean_custom(x)
  sum_sq <- 0
  for(i in 1:n) {
    sum_sq <- sum_sq + (x[i] - mean_val)^2
  }
  return(sum_sq / (n - 1))  
}

std_dev_custom <- function(x) {
  return(sqrt(variance_custom(x)))
}

skewness_custom <- function(x) {
  n <- length(x)
  if(n < 3) stop("Error: Need at least 3 observations!")
  
  mean_val <- mean_custom(x)
  std_val <- std_dev_custom(x)
  
  sum_cubes <- 0
  for(i in 1:n) {
    sum_cubes <- sum_cubes + ((x[i] - mean_val) / std_val)^3
  }
  
  return((n / ((n - 1) * (n - 2))) * sum_cubes)
}

kurtosis_custom <- function(x) {
  n <- length(x)
  if(n < 4) stop("Error: Need at least 4 observations!")
  
  mean_val <- mean_custom(x)
  std_val <- std_dev_custom(x)
  
  sum_quads <- 0
  for(i in 1:n) {
    sum_quads <- sum_quads + ((x[i] - mean_val) / std_val)^4
  }
  
  kurt <- (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum_quads - 
    (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  return(kurt)
}

bar_graph_custom <- function(x) {
  freq <- table(x)
  barplot(freq, main = "Bar Graph", xlab = "Categories", ylab = "Frequency")
}

pie_chart_custom <- function(x) {
  freq <- table(x)
  pie(freq, main = "Pie Chart")
}

scatter_plot_custom <- function(x, y) {
  if(length(x) != length(y)) stop("Error: Vectors must have same length!")
  plot(x, y, main = "Scatter Plot", xlab = "X", ylab = "Y", pch = 19)
}

descriptive_menu <- function() {
  cat("\nDESCRIPTIVE STATISTICAL FUNCTIONS:\n")
  cat("a) Mean\n")
  cat("b) Median\n")
  cat("c) Mode\n")
  cat("d) Variance\n")
  cat("e) Standard Deviation\n")
  cat("f) Skewness\n")
  cat("g) Kurtosis\n")
  cat("h) Bar Graph\n")
  cat("i) Pie Chart\n")
  cat("j) Scatter Plot\n")
  
  choice <- readline(prompt = "Enter your choice (a-j): ")
  data_str <- readline(prompt = "Enter data values (comma-separated): ")
  data <- as.numeric(unlist(strsplit(data_str, ",")))
  data <- data[!is.na(data)]
  
  if(length(data) == 0) {
    cat("Error: No valid data entered!\n")
    return()
  }
  
  switch(choice,
         "a" = {
           result <- mean_custom(data)
           cat("Mean:", result, "\n")
         },
         "b" = {
           result <- median_custom(data)
           cat("Median:", result, "\n")
         },
         "c" = {
           result <- mode_custom(data)
           cat("Mode:", result, "\n")
         },
         "d" = {
           result <- variance_custom(data)
           cat("Variance:", result, "\n")
         },
         "e" = {
           result <- std_dev_custom(data)
           cat("Standard Deviation:", result, "\n")
         },
         "f" = {
           result <- skewness_custom(data)
           cat("Skewness:", result, "\n")
         },
         "g" = {
           result <- kurtosis_custom(data)
           cat("Kurtosis:", result, "\n")
         },
         "h" = {
           bar_graph_custom(data)
         },
         "i" = {
           pie_chart_custom(data)
         },
         "j" = {
           y_str <- readline(prompt = "Enter y values (comma-separated): ")
           y_data <- as.numeric(unlist(strsplit(y_str, ",")))
           y_data <- y_data[!is.na(y_data)]
           
           if(length(data) != length(y_data)) {
             cat("Error: X and Y must have same length!\n")
             return()
           }
           scatter_plot_custom(data, y_data)
         },
         cat("Invalid choice!\n")
  )
}