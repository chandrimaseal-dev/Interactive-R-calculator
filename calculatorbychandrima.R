library(shiny)
library(shinydashboard)


addition <- function(a, b) return(a + b)
subtraction <- function(a, b) return(a - b)
multiplication <- function(a, b) return(a * b)
division <- function(a, b) {
  if(b == 0) stop("Error: Division by zero!")
  return(a / b)
}
exponent <- function(base, power) {
  result <- 1
  for(i in 1:power) result <- result * base
  return(result)
}
square_root <- function(x) {
  if(x < 0) stop("Error: Cannot calculate square root of negative number!")
  guess <- x / 2
  tolerance <- 1e-10
  while(TRUE) {
    new_guess <- (guess + x / guess) / 2
    if(abs(new_guess - guess) < tolerance) break
    guess <- new_guess
  }
  return(guess)
}
factorial_custom <- function(n) {
  if(n < 0) stop("Error: Factorial not defined for negative numbers!")
  if(n == 0 || n == 1) return(1)
  result <- 1
  for(i in 2:n) result <- result * i
  return(result)
}
trigonometric <- function(angle, type) {
  rad <- angle * pi / 180
  switch(type,
         "sin" = {
           result <- 0
           for(n in 0:10) {
             term <- ((-1)^n * rad^(2*n + 1)) / factorial_custom(2*n + 1)
             result <- result + term
           }
           return(result)
         },
         "cos" = {
           result <- 0
           for(n in 0:10) {
             term <- ((-1)^n * rad^(2*n)) / factorial_custom(2*n)
             result <- result + term
           }
           return(result)
         },
         "tan" = {
           sin_val <- trigonometric(angle, "sin")
           cos_val <- trigonometric(angle, "cos")
           if(abs(cos_val) < 1e-10) stop("Error: Tangent undefined for this angle!")
           return(sin_val / cos_val)
         }
  )
}
permutation <- function(n, r) {
  if(n < r || n < 0 || r < 0) stop("Error: Invalid input for permutation!")
  return(factorial_custom(n) / factorial_custom(n - r))
}
combination <- function(n, r) {
  if(n < r || n < 0 || r < 0) stop("Error: Invalid input for combination!")
  return(factorial_custom(n) / (factorial_custom(r) * factorial_custom(n - r)))
}

# DESCRIPTIVE STATISTICS FUNCTIONS
mean_custom <- function(x) {
  n <- length(x)
  if(n == 0) stop("Error: Empty vector!")
  sum <- 0
  for(i in 1:n) sum <- sum + x[i]
  return(sum / n)
}
median_custom <- function(x) {
  n <- length(x)
  if(n == 0) stop("Error: Empty vector!")
  sorted_x <- sort(x)
  if(n %% 2 == 1) return(sorted_x[(n + 1) %/% 2])
  else return((sorted_x[n %/% 2] + sorted_x[n %/% 2 + 1]) / 2)
}
mode_custom <- function(x) {
  if(length(x) == 0) stop("Error: Empty vector!")
  freq <- table(x)
  max_freq <- max(freq)
  modes <- as.numeric(names(freq[freq == max_freq]))
  if(length(modes) == length(x)) return("No mode - all values are unique")
  else return(modes)
}
variance_custom <- function(x) {
  n <- length(x)
  if(n < 2) stop("Error: Need at least 2 observations!")
  mean_val <- mean_custom(x)
  sum_sq <- 0
  for(i in 1:n) sum_sq <- sum_sq + (x[i] - mean_val)^2
  return(sum_sq / (n - 1))
}
std_dev_custom <- function(x) return(sqrt(variance_custom(x)))
skewness_custom <- function(x) {
  n <- length(x)
  if(n < 3) stop("Error: Need at least 3 observations!")
  mean_val <- mean_custom(x)
  std_val <- std_dev_custom(x)
  sum_cubes <- 0
  for(i in 1:n) sum_cubes <- sum_cubes + ((x[i] - mean_val) / std_val)^3
  return((n / ((n - 1) * (n - 2))) * sum_cubes)
}
kurtosis_custom <- function(x) {
  n <- length(x)
  if(n < 4) stop("Error: Need at least 4 observations!")
  mean_val <- mean_custom(x)
  std_val <- std_dev_custom(x)
  sum_quads <- 0
  for(i in 1:n) sum_quads <- sum_quads + ((x[i] - mean_val) / std_val)^4
  kurt <- (n * (n + 1) / ((n - 1) * (n - 2) * (n - 3))) * sum_quads - 
    (3 * (n - 1)^2 / ((n - 2) * (n - 3)))
  return(kurt)
}
bar_graph_custom <- function(x) barplot(table(x), main = "Bar Graph", xlab = "Categories", ylab = "Frequency")
pie_chart_custom <- function(x) pie(table(x), main = "Pie Chart")
scatter_plot_custom <- function(x, y) {
  if(length(x) != length(y)) stop("Error: Vectors must have same length!")
  plot(x, y, main = "Scatter Plot", xlab = "X", ylab = "Y", pch = 19)
}

# INFERENTIAL STATISTICS FUNCTIONS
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
  plot(x, y, main = "Linear Regression", xlab = "X", ylab = "Y", pch = 19)
  abline(b0, b1, col = "red")
  return(list(intercept = b0, slope = b1, equation = paste("y =", round(b0, 4), "+", round(b1, 4), "x")))
}
chi_square_gof_custom <- function(observed, expected) {
  if(length(observed) != length(expected)) stop("Error: Vectors must have same length!")
  chi_sq <- 0
  for(i in 1:length(observed)) chi_sq <- chi_sq + ((observed[i] - expected[i])^2 / expected[i])
  df <- length(observed) - 1
  return(list(chi_square = chi_sq, df = df))
}
erf_custom <- function(x) {
  sign <- ifelse(x >= 0, 1, -1)
  x <- abs(x)
  t <- 1 / (1 + 0.3275911 * x)
  result <- 1 - ((((1.061405429 * t - 1.453152027) * t + 1.421413741) * t - 0.284496736) * t + 0.254829592) * t * exp(-x * x)
  return(sign * result)
}
ks_test_custom <- function(x, dist_func, ...) {
  n <- length(x)
  sorted_x <- sort(x)
  ecdf_val <- (1:n) / n
  theoretical_cdf <- sapply(sorted_x, dist_func, ...)
  D <- max(abs(ecdf_val - theoretical_cdf))
  return(list(D = D, n = n))
}

# NUMERICAL ANALYSIS FUNCTIONS
bisection_method <- function(f, x0, x1, tolerance, max_iter = 100) {
  if(f(x0) * f(x1) >= 0) stop("Error: f(x0) and f(x1) must have opposite signs!")
  x_mid_old <- x0
  for(i in 1:max_iter) {
    x_mid <- (x0 + x1) / 2
    f_mid <- f(x_mid)
    error <- if(i == 1) abs(x_mid - x0) else abs(x_mid - x_mid_old)
    if(abs(f_mid) < tolerance || error < tolerance) return(list(root = x_mid, iterations = i, error = error))
    if(f(x0) * f_mid < 0) x1 <- x_mid else x0 <- x_mid
    x_mid_old <- x_mid
  }
  return(list(root = x_mid, iterations = max_iter, error = error, note = "Maximum iterations reached"))
}
secant_method <- function(f, x0, x1, tolerance, max_iter = 100) {
  for(i in 1:max_iter) {
    f_x0 <- f(x0)
    f_x1 <- f(x1)
    if(abs(f_x1 - f_x0) < 1e-15) return(list(root = x1, iterations = i, error = NA, note = "Division by zero warning"))
    x2 <- x1 - f_x1 * (x1 - x0) / (f_x1 - f_x0)
    f_x2 <- f(x2)
    error <- abs(x2 - x1)
    if(abs(f_x2) < tolerance || error < tolerance) return(list(root = x2, iterations = i, error = error))
    x0 <- x1
    x1 <- x2
  }
  return(list(root = x1, iterations = max_iter, error = error, note = "Maximum iterations reached"))
}
regula_falsi_method <- function(f, x0, x1, tolerance, max_iter = 100) {
  if(f(x0) * f(x1) >= 0) stop("Error: f(x0) and f(x1) must have opposite signs!")
  x2_old <- x0
  for(i in 1:max_iter) {
    f_x0 <- f(x0)
    f_x1 <- f(x1)
    x2 <- (x0 * f_x1 - x1 * f_x0) / (f_x1 - f_x0)
    f_x2 <- f(x2)
    error <- abs(x2 - x2_old)
    if(abs(f_x2) < tolerance || error < tolerance) return(list(root = x2, iterations = i, error = error))
    if(f_x0 * f_x2 < 0) { x1 <- x2; f_x1 <- f_x2 } else { x0 <- x2; f_x0 <- f_x2 }
    x2_old <- x2
  }
  return(list(root = x2, iterations = max_iter, error = error, note = "Maximum iterations reached"))
}

# SIMULATION FUNCTIONS
buffon_needle <- function(n, l, d) {
  hits <- 0
  for(i in 1:n) {
    x <- runif(1, 0, d/2)
    theta <- runif(1, 0, pi/2)
    if(x <= (l/2) * sin(theta)) hits <- hits + 1
  }
  if(hits == 0) return(0) else return((2 * l * n) / (d * hits))
}
congruential_generator <- function(n, a, c, m, seed) {
  X <- numeric(n)
  X[1] <- seed
  for(i in 2:n) X[i] <- (a * X[i-1] + c) %% m
  return(X / m)
}
mid_square_method <- function(n, seed) {
  if(nchar(seed) != 4) stop("Seed must be a 4-digit number!")
  results <- numeric(n)
  current <- as.numeric(seed)
  for(i in 1:n) {
    square <- current^2
    square_str <- sprintf("%08d", square)
    middle <- substr(square_str, 3, 6)
    current <- as.numeric(middle)
    results[i] <- current / 10000
  }
  return(results)
}
normal_acceptance_rejection <- function(n, mu, sigma) {
  samples <- numeric(n)
  count <- 1
  for(i in 1:(n * 10)) {
    if(count > n) break
    U1 <- runif(1); U2 <- runif(1)
    candidate <- tan(pi * (U1 - 0.5))
    target_density <- exp(-candidate^2 / 2) / sqrt(2 * pi)
    proposal_density <- 1 / (pi * (1 + candidate^2))
    acceptance_prob <- target_density / (proposal_density * sqrt(2 * pi))
    if(U2 <= acceptance_prob) { samples[count] <- mu + sigma * candidate; count <- count + 1 }
  }
  return(samples[1:n])
}
gamma_acceptance_rejection <- function(n, shape, rate = 1) {
  samples <- numeric(n)
  for(i in 1:n) {
    accepted <- FALSE
    while(!accepted) {
      U1 <- runif(1); U2 <- runif(1)
      candidate <- -log(U1)
      acceptance_prob <- (candidate^(shape-1) * exp(-candidate)) / (factorial_custom(floor(shape-1)) * exp(-candidate))
      if(U2 <= acceptance_prob) { samples[i] <- candidate / rate; accepted <- TRUE }
    }
  }
  return(samples)
}
beta_distribution <- function(n, alpha, beta) {
  gamma1 <- gamma_acceptance_rejection(n, alpha, 1)
  gamma2 <- gamma_acceptance_rejection(n, beta, 1)
  return(gamma1 / (gamma1 + gamma2))
}
normal_box_muller <- function(n, mu, sigma) {
  U1 <- runif(n); U2 <- runif(n)
  Z1 <- sqrt(-2 * log(U1)) * cos(2 * pi * U2)
  Z2 <- sqrt(-2 * log(U1)) * sin(2 * pi * U2)
  Z <- c(Z1, Z2)
  X <- mu + sigma * Z
  return(X[1:n])
}
uniform_shift_operator <- function(n, a, c, m, seed) {
  X <- numeric(n)
  X[1] <- seed
  for(i in 2:n) X[i] <- (a * X[i - 1] + c) %% m
  return(X / m)
}

ui <- dashboardPage(
  dashboardHeader(title = "Scientific Calculator"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Arithmetic", tabName = "arithmetic", icon = icon("calculator")),
      menuItem("Descriptive Statistics", tabName = "descriptive", icon = icon("chart-bar")),
      menuItem("Inferential Statistics", tabName = "inferential", icon = icon("project-diagram")),
      menuItem("Numerical Analysis", tabName = "numerical", icon = icon("search")),
      menuItem("Simulation", tabName = "simulation", icon = icon("dice")),
      menuItem("Exit", tabName = "exit", icon = icon("power-off"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side { background-color: #f4f4f4; }
        .box { border-radius: 8px; }
        .result-box { 
          background-color: #e8f4fd; 
          border-left: 4px solid #2196F3; 
          padding: 15px; 
          margin: 10px 0; 
          white-space: pre-wrap;
          font-family: monospace;
        }
      "))
    ),
    
    tabItems(
      # Arithmetic Tab
      tabItem(tabName = "arithmetic",
              fluidRow(
                box(
                  title = "Arithmetic Operations", width = 4, status = "primary",
                  selectInput("arithmetic_op", "Select Operation:",
                              choices = c(
                                "Addition" = "addition",
                                "Subtraction" = "subtraction", 
                                "Multiplication" = "multiplication",
                                "Division" = "division",
                                "Exponent" = "exponent",
                                "Square Root" = "sqrt",
                                "Trigonometric" = "trig",
                                "Factorial" = "factorial",
                                "Permutation" = "permutation",
                                "Combination" = "combination"
                              )
                  ),
                  conditionalPanel(
                    condition = "input.arithmetic_op != 'sqrt' && input.arithmetic_op != 'factorial' && input.arithmetic_op != 'trig'",
                    numericInput("arith_num1", "Number 1:", value = 5),
                    numericInput("arith_num2", "Number 2:", value = 3)
                  ),
                  conditionalPanel(
                    condition = "input.arithmetic_op == 'sqrt' || input.arithmetic_op == 'factorial'",
                    numericInput("arith_single", "Number:", value = 25)
                  ),
                  conditionalPanel(
                    condition = "input.arithmetic_op == 'trig'",
                    numericInput("trig_angle", "Angle (degrees):", value = 45),
                    selectInput("trig_func", "Function:", choices = c("sin", "cos", "tan"))
                  ),
                  actionButton("calc_arith", "Calculate", class = "btn-primary")
                ),
                box(
                  title = "Result", width = 8, status = "info",
                  div(class = "result-box", verbatimTextOutput("arith_result"))
                )
              )
      ),
      
      # Descriptive Statistics Tab
      tabItem(tabName = "descriptive",
              fluidRow(
                box(
                  title = "Data Input", width = 4, status = "primary",
                  textAreaInput("desc_data", "Enter data (comma-separated):", value = "1,2,3,4,5,6,7,8,9,10", rows = 3),
                  selectInput("desc_op", "Select Operation:",
                              choices = c("Mean" = "mean", "Median" = "median", "Mode" = "mode", 
                                          "Variance" = "variance", "Standard Deviation" = "std",
                                          "Skewness" = "skewness", "Kurtosis" = "kurtosis",
                                          "Bar Graph" = "bar", "Pie Chart" = "pie", "Scatter Plot" = "scatter")
                  ),
                  conditionalPanel(
                    condition = "input.desc_op == 'scatter'",
                    textAreaInput("scatter_y", "Y values (comma-separated):", value = "2,4,6,8,10,12,14,16,18,20", rows = 3)
                  ),
                  actionButton("calc_desc", "Calculate", class = "btn-primary")
                ),
                box(
                  title = "Results", width = 8, status = "info",
                  div(class = "result-box", verbatimTextOutput("desc_result")),
                  conditionalPanel(
                    condition = "input.desc_op == 'bar' || input.desc_op == 'pie' || input.desc_op == 'scatter'",
                    plotOutput("desc_plot", height = "400px")
                  )
                )
              )
      ),
      
      # Inferential Statistics Tab
      tabItem(tabName = "inferential",
              fluidRow(
                box(
                  title = "Inferential Statistics", width = 4, status = "primary",
                  selectInput("infer_op", "Select Test:",
                              choices = c("Linear Regression" = "regression", "Chi-Square Goodness of Fit" = "chisq", "K-S Test" = "kstest")
                  ),
                  conditionalPanel(
                    condition = "input.infer_op == 'regression'",
                    textAreaInput("reg_x", "X values:", value = "1,2,3,4,5", rows = 3),
                    textAreaInput("reg_y", "Y values:", value = "2,4,5,4,5", rows = 3)
                  ),
                  conditionalPanel(
                    condition = "input.infer_op == 'chisq'",
                    textAreaInput("chisq_obs", "Observed:", value = "25,15,10", rows = 3),
                    textAreaInput("chisq_exp", "Expected:", value = "20,20,10", rows = 3)
                  ),
                  conditionalPanel(
                    condition = "input.infer_op == 'kstest'",
                    textAreaInput("ks_data", "Data:", value = "1.2,1.5,2.1,2.4,2.8", rows = 3),
                    selectInput("ks_dist", "Distribution:", choices = c("Normal" = "normal", "Uniform" = "uniform")),
                    conditionalPanel(condition = "input.ks_dist == 'normal'",
                                     numericInput("ks_mean", "Mean:", value = 0), numericInput("ks_sd", "Std Dev:", value = 1)),
                    conditionalPanel(condition = "input.ks_dist == 'uniform'",
                                     numericInput("ks_a", "Lower (a):", value = 0), numericInput("ks_b", "Upper (b):", value = 1))
                  ),
                  actionButton("calc_infer", "Calculate", class = "btn-primary")
                ),
                box(
                  title = "Results", width = 8, status = "info",
                  div(class = "result-box", verbatimTextOutput("infer_result")),
                  conditionalPanel(condition = "input.infer_op == 'regression'", plotOutput("reg_plot", height = "300px"))
                )
              )
      ),
      
      # Numerical Analysis Tab
      tabItem(tabName = "numerical",
              fluidRow(
                box(
                  title = "Numerical Methods", width = 4, status = "primary",
                  selectInput("num_method", "Select Method:",
                              choices = c("Bisection Method" = "bisection", "Secant Method" = "secant", "Regula Falsi" = "regula")
                  ),
                  textInput("num_func", "Function f(x):", value = "x^2 - 4"),
                  numericInput("num_x0", "x0:", value = 1), numericInput("num_x1", "x1:", value = 3),
                  numericInput("num_tol", "Tolerance:", value = 0.0001), actionButton("calc_num", "Find Root", class = "btn-primary")
                ),
                box(
                  title = "Results", width = 8, status = "info",
                  div(class = "result-box", verbatimTextOutput("num_result")),
                  plotOutput("num_plot", height = "300px")
                )
              )
      ),
      
      # Simulation Tab
      tabItem(tabName = "simulation",
              fluidRow(
                box(
                  title = "Simulation Methods", width = 4, status = "primary",
                  selectInput("sim_method", "Select Method:",
                              choices = c("Buffon's Needle" = "buffon", "Congruential Generator" = "congruential",
                                          "Mid-Square Method" = "midsquare", "Normal (Acceptance-Rejection)" = "normal_ar",
                                          "Gamma (Acceptance-Rejection)" = "gamma_ar", "Beta Distribution" = "beta",
                                          "Normal (Box-Muller)" = "normal_bm", "Uniform (Shift Operator)" = "uniform")
                  ),
                  numericInput("sim_n", "Number of samples:", value = 100),
                  conditionalPanel(condition = "input.sim_method == 'buffon'",
                                   numericInput("buffon_l", "Needle length:", value = 1), numericInput("buffon_d", "Line distance:", value = 2)),
                  conditionalPanel(condition = "input.sim_method == 'congruential'",
                                   numericInput("cong_a", "a:", value = 1664525), numericInput("cong_c", "c:", value = 1013904223),
                                   numericInput("cong_m", "m:", value = 2^32), numericInput("cong_seed", "Seed:", value = 12345)),
                  conditionalPanel(condition = "input.sim_method == 'midsquare'",
                                   numericInput("mid_seed", "4-digit seed:", value = 1234)),
                  conditionalPanel(condition = "input.sim_method == 'normal_ar' || input.sim_method == 'normal_bm'",
                                   numericInput("norm_mu", "μ:", value = 0), numericInput("norm_sigma", "σ:", value = 1)),
                  conditionalPanel(condition = "input.sim_method == 'gamma_ar'",
                                   numericInput("gamma_shape", "Shape:", value = 2), numericInput("gamma_rate", "Rate:", value = 1)),
                  conditionalPanel(condition = "input.sim_method == 'beta'",
                                   numericInput("beta_alpha", "Alpha:", value = 2), numericInput("beta_beta", "Beta:", value = 2)),
                  conditionalPanel(condition = "input.sim_method == 'uniform'",
                                   numericInput("unif_a", "a:", value = 1664525), numericInput("unif_c", "c:", value = 1013904223),
                                   numericInput("unif_m", "m:", value = 2^32), numericInput("unif_seed", "Seed:", value = 12345)),
                  actionButton("run_sim", "Run Simulation", class = "btn-primary")
                ),
                box(
                  title = "Results", width = 8, status = "info",
                  div(class = "result-box", verbatimTextOutput("sim_result")),
                  plotOutput("sim_plot", height = "300px")
                )
              )
      ),
      
      # Exit Tab
      tabItem(tabName = "exit",
              fluidRow(box(title = "Exit Calculator", width = 12, status = "warning",
                           h3("Thank you for using the Scientific Calculator!"), br(),
                           actionButton("exit_app", "Exit Application", class = "btn-danger btn-lg", icon = icon("power-off"))
              ))
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Arithmetic Operations
  observeEvent(input$calc_arith, {
    tryCatch({
      result <- switch(input$arithmetic_op,
                       "addition" = addition(input$arith_num1, input$arith_num2),
                       "subtraction" = subtraction(input$arith_num1, input$arith_num2),
                       "multiplication" = multiplication(input$arith_num1, input$arith_num2),
                       "division" = division(input$arith_num1, input$arith_num2),
                       "exponent" = exponent(input$arith_num1, input$arith_num2),
                       "sqrt" = square_root(input$arith_single),
                       "trig" = trigonometric(input$trig_angle, input$trig_func),
                       "factorial" = factorial_custom(input$arith_single),
                       "permutation" = permutation(input$arith_num1, input$arith_num2),
                       "combination" = combination(input$arith_num1, input$arith_num2)
      )
      output$arith_result <- renderText(paste("Result:", result))
    }, error = function(e) output$arith_result <- renderText(paste("Error:", e$message)))
  })
  
  # Descriptive Statistics
  observeEvent(input$calc_desc, {
    tryCatch({
      data <- as.numeric(unlist(strsplit(input$desc_data, ",")))
      data <- data[!is.na(data)]
      if(length(data) == 0) stop("No valid data entered!")
      
      if(input$desc_op %in% c("bar", "pie")) {
        output$desc_plot <- renderPlot({
          if(input$desc_op == "bar") bar_graph_custom(data) else pie_chart_custom(data)
        })
        output$desc_result <- renderText("Plot generated successfully")
      } else if(input$desc_op == "scatter") {
        y_data <- as.numeric(unlist(strsplit(input$scatter_y, ",")))
        y_data <- y_data[!is.na(y_data)]
        if(length(data) != length(y_data)) stop("X and Y must have same length!")
        output$desc_plot <- renderPlot(scatter_plot_custom(data, y_data))
        output$desc_result <- renderText("Scatter plot generated successfully")
      } else {
        result <- switch(input$desc_op,
                         "mean" = mean_custom(data), "median" = median_custom(data), "mode" = mode_custom(data),
                         "variance" = variance_custom(data), "std" = std_dev_custom(data),
                         "skewness" = skewness_custom(data), "kurtosis" = kurtosis_custom(data)
        )
        output$desc_result <- renderText(paste("Result:", result))
      }
    }, error = function(e) output$desc_result <- renderText(paste("Error:", e$message)))
  })
  
  # Inferential Statistics
  observeEvent(input$calc_infer, {
    tryCatch({
      result <- switch(input$infer_op,
                       "regression" = {
                         x <- as.numeric(unlist(strsplit(input$reg_x, ","))); y <- as.numeric(unlist(strsplit(input$reg_y, ",")))
                         x <- x[!is.na(x)]; y <- y[!is.na(y)]
                         if(length(x) != length(y)) stop("X and Y must have same length!")
                         output$reg_plot <- renderPlot({ linear_regression_custom(x, y) })
                         reg_result <- linear_regression_custom(x, y)
                         paste("Regression Equation:", reg_result$equation, "\nIntercept:", round(reg_result$intercept, 4), "\nSlope:", round(reg_result$slope, 4))
                       },
                       "chisq" = {
                         observed <- as.numeric(unlist(strsplit(input$chisq_obs, ","))); expected <- as.numeric(unlist(strsplit(input$chisq_exp, ",")))
                         observed <- observed[!is.na(observed)]; expected <- expected[!is.na(expected)]
                         if(length(observed) != length(expected)) stop("Observed and expected must have same length!")
                         chi_result <- chi_square_gof_custom(observed, expected)
                         paste("Chi-square statistic:", round(chi_result$chi_square, 4), "\nDegrees of freedom:", chi_result$df)
                       },
                       "kstest" = {
                         data <- as.numeric(unlist(strsplit(input$ks_data, ","))); data <- data[!is.na(data)]
                         if(input$ks_dist == "normal") {
                           normal_cdf <- function(x, mean, sd) { z <- (x - mean) / sd; return(0.5 * (1 + erf_custom(z / sqrt(2)))) }
                           ks_result <- ks_test_custom(data, normal_cdf, mean = input$ks_mean, sd = input$ks_sd)
                         } else {
                           uniform_cdf <- function(x, a, b) { ifelse(x < a, 0, ifelse(x > b, 1, (x - a) / (b - a))) }
                           ks_result <- ks_test_custom(data, uniform_cdf, a = input$ks_a, b = input$ks_b)
                         }
                         paste("K-S statistic D:", round(ks_result$D, 4), "\nSample size n:", ks_result$n)
                       }
      )
      output$infer_result <- renderText(result)
    }, error = function(e) output$infer_result <- renderText(paste("Error:", e$message)))
  })
  
  # Numerical Analysis
  observeEvent(input$calc_num, {
    tryCatch({
      func <- function(x) eval(parse(text = input$num_func))
      result <- switch(input$num_method,
                       "bisection" = bisection_method(func, input$num_x0, input$num_x1, input$num_tol),
                       "secant" = secant_method(func, input$num_x0, input$num_x1, input$num_tol),
                       "regula" = regula_falsi_method(func, input$num_x0, input$num_x1, input$num_tol)
      )
      
      output$num_result <- renderText({
        paste("Root found:", round(result$root, 6), "\nIterations:", result$iterations, 
              "\nFinal error:", round(result$error, 6), if(!is.null(result$note)) paste("\nNote:", result$note) else "")
      })
      
      output$num_plot <- renderPlot({
        x_vals <- seq(input$num_x0 - 1, input$num_x1 + 1, length.out = 100)
        y_vals <- sapply(x_vals, func)
        plot(x_vals, y_vals, type = "l", main = "Function Plot", xlab = "x", ylab = "f(x)", col = "blue")
        abline(h = 0, col = "gray", lty = 2)
        points(result$root, func(result$root), col = "red", pch = 19, cex = 2)
        legend("topright", legend = paste("Root ≈", round(result$root, 4)), col = "red", pch = 19)
      })
    }, error = function(e) output$num_result <- renderText(paste("Error:", e$message)))
  })
  
  # Simulation
  observeEvent(input$run_sim, {
    tryCatch({
      samples <- switch(input$sim_method,
                        "buffon" = buffon_needle(input$sim_n, input$buffon_l, input$buffon_d),
                        "congruential" = congruential_generator(input$sim_n, input$cong_a, input$cong_c, input$cong_m, input$cong_seed),
                        "midsquare" = mid_square_method(input$sim_n, as.character(input$mid_seed)),
                        "normal_ar" = normal_acceptance_rejection(input$sim_n, input$norm_mu, input$norm_sigma),
                        "gamma_ar" = gamma_acceptance_rejection(input$sim_n, input$gamma_shape, input$gamma_rate),
                        "beta" = beta_distribution(input$sim_n, input$beta_alpha, input$beta_beta),
                        "normal_bm" = normal_box_muller(input$sim_n, input$norm_mu, input$norm_sigma),
                        "uniform" = uniform_shift_operator(input$sim_n, input$unif_a, input$unif_c, input$unif_m, input$unif_seed)
      )
      
      output$sim_result <- renderText({
        if(input$sim_method == "buffon") {
          paste("Estimated pi:", round(samples, 4), "\nActual pi:", round(pi, 4), "\nError:", round(abs(pi - samples), 4))
        } else {
          paste("First 10 samples:", paste(round(head(samples, 10), 4), collapse = ", "),
                "\n\nSummary:\n", paste(capture.output(summary(samples)), collapse = "\n"))
        }
      })
      
      if(input$sim_method != "buffon") {
        output$sim_plot <- renderPlot({
          hist(samples, main = paste("Distribution of", input$sim_n, "Samples"), 
               xlab = "Values", col = "lightblue", border = "black", breaks = 20)
        })
      }
    }, error = function(e) output$sim_result <- renderText(paste("Error:", e$message)))
  })
  
  observeEvent(input$exit_app, stopApp())
}

shinyApp(ui = ui, server = server)