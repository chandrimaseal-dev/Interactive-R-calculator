bisection_method <- function(f, x0, x1, tolerance, max_iter = 100) {
  if(f(x0) * f(x1) >= 0) {
    stop("Error: f(x0) and f(x1) must have opposite signs!")
  }
  
  cat("\nBisection Method Iteration Table:\n")
  cat("Iteration\t x0\t\t x1\t\t x_mid\t\t f(x_mid)\t Error\n")
  cat("------------------------------------------------------------------------\n")
  
  iteration <- 0
  x_mid_old <- x0  
  
  for(i in 1:max_iter) {
    x_mid <- (x0 + x1) / 2
    f_mid <- f(x_mid)
    if(i == 1) {
      error <- abs(x_mid - x0)
    } else {
      error <- abs(x_mid - x_mid_old)
    }
    
    cat(sprintf("%d\t\t %.6f\t %.6f\t %.6f\t %.6f\t %.6f\n", 
                i, x0, x1, x_mid, f_mid, error))
    if(abs(f_mid) < tolerance || error < tolerance) {
      cat("\n✓ Root found:", x_mid, "\n")
      cat("f(root) =", f_mid, "\n")
      cat("Iterations:", i, "\n")
      cat("Final error:", error, "\n")
      return(x_mid)
    }
    if(f(x0) * f_mid < 0) {
      x1 <- x_mid
    } else {
      x0 <- x_mid
    }
    
    x_mid_old <- x_mid
  }
  
  cat("Maximum iterations reached! Returning best estimate.\n")
  return(x_mid)
}

secant_method <- function(f, x0, x1, tolerance, max_iter = 100) {
  cat("\nSecant Method Iteration Table:\n")
  cat("Iteration\t x0\t\t x1\t\t x2\t\t f(x2)\t\t Error\n")
  cat("------------------------------------------------------------------------\n")
  
  for(i in 1:max_iter) {
    f_x0 <- f(x0)
    f_x1 <- f(x1)
    if(abs(f_x1 - f_x0) < 1e-15) {
      cat("Warning: Division by zero! Function values too close.\n")
      break
    }
    
    # Secant formula
    x2 <- x1 - f_x1 * (x1 - x0) / (f_x1 - f_x0)
    f_x2 <- f(x2)
    
    error <- abs(x2 - x1)
    
    cat(sprintf("%d\t\t %.6f\t %.6f\t %.6f\t %.6f\t %.6f\n", 
                i, x0, x1, x2, f_x2, error))
    
    if(abs(f_x2) < tolerance || error < tolerance) {
      cat("\n✓ Root found:", x2, "\n")
      cat("f(root) =", f_x2, "\n")
      cat("Iterations:", i, "\n")
      cat("Final error:", error, "\n")
      return(x2)
    }
    x0 <- x1
    x1 <- x2
  }
  
  cat("Maximum iterations reached! Returning best estimate.\n")
  return(x1)
}

regula_falsi_method <- function(f, x0, x1, tolerance, max_iter = 100) {
  if(f(x0) * f(x1) >= 0) {
    stop("Error: f(x0) and f(x1) must have opposite signs!")
  }
  
  cat("\nRegula Falsi Method Iteration Table:\n")
  cat("Iteration\t x0\t\t x1\t\t x2\t\t f(x2)\t\t Error\n")
  cat("------------------------------------------------------------------------\n")
 
  x2_old <- x0
  convergence_count <- 0
  
  for(i in 1:max_iter) {
    f_x0 <- f(x0)
    f_x1 <- f(x1)
    
    # Regula Falsi formula
    x2 <- (x0 * f_x1 - x1 * f_x0) / (f_x1 - f_x0)
    f_x2 <- f(x2)
    error <- abs(x2 - x2_old)
    
    cat(sprintf("%d\t\t %.6f\t %.6f\t %.6f\t %.6f\t %.6f\n", 
                i, x0, x1, x2, f_x2, error))
    if(abs(f_x2) < tolerance || error < tolerance) {
      cat("\n✓ Root found:", x2, "\n")
      cat("f(root) =", f_x2, "\n")
      cat("Iterations:", i, "\n")
      cat("Final error:", error, "\n")
      return(x2)
    }
    if(f_x0 * f_x2 < 0) {
      x1 <- x2
      f_x1 <- f_x2
    } else {
      x0 <- x2
      f_x0 <- f_x2
    }
    
    x2_old <- x2
  }
  
  cat("Maximum iterations reached! Returning best estimate.\n")
  return(x2)
}

numerical_menu <- function() {
  cat("\nNUMERICAL ANALYSIS METHODS:\n")
  cat("a) Bisection Method\n")
  cat("b) Secant Method\n")
  cat("c) Regula Falsi Method\n")
  
  choice <- readline(prompt = "Enter your choice (a-c): ")
  
  while(TRUE) {
    func_str <- readline(prompt = "Enter function in terms of x (e.g., x^2 - 4): ")
    tryCatch({
      func <- function(x) eval(parse(text = func_str))
      # Test the function
      test_val <- func(1)
      if(!is.numeric(test_val)) stop("Function must return numeric values")
      break
    }, error = function(e) {
      cat("Invalid function! Please enter a valid mathematical expression.\n")
      cat("Error:", e$message, "\n")
    })
  }
  
  x0 <- as.numeric(readline(prompt = "Enter initial guess x0: "))
  x1 <- as.numeric(readline(prompt = "Enter initial guess x1: "))
  tolerance <- as.numeric(readline(prompt = "Enter error tolerance (e.g., 0.0001): "))
  
  if(is.na(x0) || is.na(x1) || is.na(tolerance)) {
    cat("Error: Invalid numeric input!\n")
    return()
  }
  
  if(tolerance <= 0) {
    cat("Error: Tolerance must be positive!\n")
    return()
  }
  result <- switch(choice,
                   "a" = {
                     cat("\n=== BISECTION METHOD ===\n")
                     # Verify bracketing for bisection
                     if(func(x0) * func(x1) >= 0) {
                       cat("Warning: f(x0) and f(x1) have same sign.\n")
                       cat("f(x0) =", func(x0), ", f(x1) =", func(x1), "\n")
                       cat("Bisection method requires opposite signs for convergence.\n")
                       response <- readline("Continue anyway? (y/n): ")
                       if(tolower(response) != "y") return()
                     }
                     bisection_method(func, x0, x1, tolerance)
                   },
                   "b" = {
                     cat("\n=== SECANT METHOD ===\n")
                     secant_method(func, x0, x1, tolerance)
                   },
                   "c" = {
                     cat("\n=== REGULA FALSI METHOD ===\n")
                     # Verify bracketing for regula falsi
                     if(func(x0) * func(x1) >= 0) {
                       cat("Warning: f(x0) and f(x1) have same sign.\n")
                       cat("f(x0) =", func(x0), ", f(x1) =", func(x1), "\n")
                       cat("Regula Falsi method requires opposite signs for convergence.\n")
                       response <- readline("Continue anyway? (y/n): ")
                       if(tolower(response) != "y") return()
                     }
                     regula_falsi_method(func, x0, x1, tolerance)
                   },
                   {
                     cat("Invalid choice!\n")
                     return()
                   }
  )
  
  cat("\nFinal verification:\n")
  cat("Root ≈", result, "\n")
  cat("f(root) ≈", func(result), "\n")
  

}