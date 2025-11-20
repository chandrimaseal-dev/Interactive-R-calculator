addition <- function(a, b) {
  return(a + b)
}

subtraction <- function(a, b) {
  return(a - b)
}

multiplication <- function(a, b) {
  return(a * b)
}

division <- function(a, b) {
  if(b == 0) {
    stop("Error: Division by zero!")
  }
  return(a / b)
}

exponent <- function(base, power) {
  result <- 1
  for(i in 1:power) {
    result <- result * base
  }
  return(result)
}

square_root <- function(x) {
  if(x < 0) {
    stop("Error: Cannot calculate square root of negative number!")
  }
  return(sqrt(x))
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
           if(abs(cos_val) < 1e-10) {
             stop("Error: Tangent undefined for this angle!")
           }
           return(sin_val / cos_val)
         }
  )
}

factorial_custom <- function(n) {
  if(n < 0) {
    stop("Error: Factorial not defined for negative numbers!")
  }
  if(n == 0 || n == 1) {
    return(1)
  }
  result <- 1
  for(i in 2:n) {
    result <- result * i
  }
  return(result)
}

permutation <- function(n, r) {
  if(n < r || n < 0 || r < 0) {
    stop("Error: Invalid input for permutation!")
  }
  return(factorial_custom(n) / factorial_custom(n - r))
}

combination <- function(n, r) {
  if(n < r || n < 0 || r < 0) {
    stop("Error: Invalid input for combination!")
  }
  return(factorial_custom(n) / (factorial_custom(r) * factorial_custom(n - r)))
}

arithmetic_menu <- function() {
  cat("\nARITHMETIC FUNCTIONS:\n")
  cat("a) Addition\n")
  cat("b) Subtraction\n")
  cat("c) Multiplication\n")
  cat("d) Division\n")
  cat("e) Exponent\n")
  cat("f) Square Root\n")
  cat("g) Trigonometric Function\n")
  cat("h) Factorial\n")
  cat("i) Permutation\n")
  cat("j) Combination\n")
  
  choice <- readline(prompt = "Enter your choice (a-j): ")
  
  switch(choice,
         "a" = {
           a <- as.numeric(readline(prompt = "Enter first number: "))
           b <- as.numeric(readline(prompt = "Enter second number: "))
           result <- addition(a, b)
           cat("Result:", result, "\n")
         },
         "b" = {
           a <- as.numeric(readline(prompt = "Enter first number: "))
           b <- as.numeric(readline(prompt = "Enter second number: "))
           result <- subtraction(a, b)
           cat("Result:", result, "\n")
         },
         "c" = {
           a <- as.numeric(readline(prompt = "Enter first number: "))
           b <- as.numeric(readline(prompt = "Enter second number: "))
           result <- multiplication(a, b)
           cat("Result:", result, "\n")
         },
         "d" = {
           a <- as.numeric(readline(prompt = "Enter numerator: "))
           b <- as.numeric(readline(prompt = "Enter denominator: "))
           result <- division(a, b)
           cat("Result:", result, "\n")
         },
         "e" = {
           base <- as.numeric(readline(prompt = "Enter base: "))
           power <- as.numeric(readline(prompt = "Enter exponent: "))
           result <- exponent(base, power)
           cat("Result:", result, "\n")
         },
         "f" = {
           x <- as.numeric(readline(prompt = "Enter number: "))
           result <- square_root(x)
           cat("Square Root:", result, "\n")
         },
         "g" = {
           angle <- as.numeric(readline(prompt = "Enter angle in degrees: "))
           type <- readline(prompt = "Enter function (sin/cos/tan): ")
           result <- trigonometric(angle, type)
           cat("Result:", result, "\n")
         },
         "h" = {
           n <- as.integer(readline(prompt = "Enter number: "))
           result <- factorial_custom(n)
           cat("Factorial:", result, "\n")
         },
         "i" = {
           n <- as.integer(readline(prompt = "Enter n: "))
           r <- as.integer(readline(prompt = "Enter r: "))
           result <- permutation(n, r)
           cat("Permutation:", result, "\n")
         },
         "j" = {
           n <- as.integer(readline(prompt = "Enter n: "))
           r <- as.integer(readline(prompt = "Enter r: "))
           result <- combination(n, r)
           cat("Combination:", result, "\n")
         },
         cat("Invalid choice!\n")
  )
}