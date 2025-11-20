buffon_needle <- function(n, l, d) {
  if(l > d) {
    cat("Warning: Needle length should be <= distance between lines for better results\n")
  }
  
  hits <- 0
  for(i in 1:n) {
    x <- runif(1, 0, d/2)
    theta <- runif(1, 0, pi/2)

    if(x <= (l/2) * sin(theta)) {
      hits <- hits + 1
    }
  }
  
  if(hits == 0) {
    pi_estimate <- 0
  } else {
    pi_estimate <- (2 * l * n) / (d * hits)
  }
  
  cat("Number of needles:", n, "\n")
  cat("Number of hits:", hits, "\n")
  cat("Estimated pi:", pi_estimate, "\n")
  cat("Actual pi:", pi, "\n")
  cat("Error:", abs(pi - pi_estimate), "\n")
  
  return(pi_estimate)
}

congruential_generator <- function(n, a, c, m, seed) {
  # Linear Congruential Generator
  X <- numeric(n)
  X[1] <- seed
  for(i in 2:n) {
    X[i] <- (a * X[i-1] + c) %% m
  }
  U <- X / m
  return(U)
}

mid_square_method <- function(n, seed) {
  # Middle-square method
  if(nchar(seed) != 4) {
    stop("Seed must be a 4-digit number!")
  }
  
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
  # Normal distribution using Acceptance-Rejection method
  samples <- numeric(n)
  count <- 1
  max_attempts <- n * 100  # Safety limit
  
  for(i in 1:max_attempts) {
    if(count > n) break
    U1 <- runif(1)
    U2 <- runif(1)
    
    # Generate Cauchy random variable
    candidate <- tan(pi * (U1 - 0.5))
    
    # Acceptance probability
    target_density <- exp(-candidate^2 / 2) / sqrt(2 * pi)
    proposal_density <- 1 / (pi * (1 + candidate^2))
    acceptance_prob <- target_density / (proposal_density * sqrt(2 * pi))
    
    if(U2 <= acceptance_prob) {
      samples[count] <- mu + sigma * candidate
      count <- count + 1
    }
  }
  
  if(count <= n) {
    warning("Could not generate all requested samples!")
    samples <- samples[1:(count-1)]
  }
  
  return(samples)
}

gamma_acceptance_rejection <- function(n, shape, rate = 1) {
  # Gamma distribution using Acceptance-Rejection
  if(shape < 1) {
    stop("This method works for shape >= 1")
  }
  
  samples <- numeric(n)
  a <- shape
  b <- 1  
  
  for(i in 1:n) {
    accepted <- FALSE
    while(!accepted) {
      U1 <- runif(1)
      U2 <- runif(1)
      candidate <- -log(U1)
      
      # Acceptance probability
      acceptance_prob <- (candidate^(a-1) * exp(-candidate)) / 
        (factorial_custom(floor(a-1)) * exp(-candidate))
      
      if(U2 <= acceptance_prob) {
        samples[i] <- candidate / rate
        accepted <- TRUE
      }
    }
  }
  return(samples)
}

beta_distribution <- function(n, alpha, beta) {
  # Beta distribution using transformation from Gamma
  gamma1 <- gamma_acceptance_rejection(n, alpha, 1)
  gamma2 <- gamma_acceptance_rejection(n, beta, 1)
  
  beta_samples <- gamma1 / (gamma1 + gamma2)
  return(beta_samples)
}

normal_box_muller <- function(n, mu, sigma) {
  # Normal distribution using Box-Muller approach
  U1 <- runif(n)
  U2 <- runif(n)
  
  Z1 <- sqrt(-2 * log(U1)) * cos(2 * pi * U2)
  Z2 <- sqrt(-2 * log(U1)) * sin(2 * pi * U2)
  
  Z <- c(Z1, Z2)
  X <- mu + sigma * Z
  
  return(X[1:n])
}

uniform_shift_operator <- function(n, a, c, m, seed) {
  # Uniform distribution using Shift Operator
  X <- numeric(n)
  X[1] <- seed
  for(i in 2:n) {
    X[i] <- (a * X[i - 1] + c) %% m
  }
  U <- X / m
  return(U)
}

simulation_menu <- function() {
  cat("\nSIMULATION METHODS:\n")
  cat("a) Buffon Needle\n")
  cat("b) Congruential Generator\n")
  cat("c) Mid Square Method\n")
  cat("d) Normal Distribution (Acceptance-Rejection)\n")
  cat("e) Gamma Distribution (Acceptance-Rejection)\n")
  cat("f) Beta Distribution\n")
  cat("g) Normal Distribution (Box-Muller)\n")
  cat("h) Uniform Distribution (Shift Operator)\n")
  
  choice <- readline(prompt = "Enter your choice (a-h): ")
  
  switch(choice,
         "a" = {
           n <- as.integer(readline(prompt = "Enter number of needles: "))
           l <- as.numeric(readline(prompt = "Enter needle length: "))
           d <- as.numeric(readline(prompt = "Enter distance between lines: "))
           buffon_needle(n, l, d)
         },
         "b" = {
           n <- as.integer(readline(prompt = "Enter how many random numbers to generate: "))
           a <- as.integer(readline(prompt = "Enter value of a: "))
           c <- as.integer(readline(prompt = "Enter value of c: "))
           m <- as.integer(readline(prompt = "Enter value of m: "))
           seed <- as.integer(readline(prompt = "Enter value of seed: "))
           samples <- congruential_generator(n, a, c, m, seed)
           cat("The Random Samples are:\n", samples, "\n")
         },
         "c" = {
           n <- as.integer(readline(prompt = "Enter how many random numbers to generate: "))
           seed <- readline(prompt = "Enter 4-digit seed: ")
           samples <- mid_square_method(n, seed)
           cat("The Random Samples are:\n", samples, "\n")
         },
         "d" = {
           n <- as.integer(readline(prompt = "Enter how many Normal random variables to generate: "))
           mu <- as.numeric(readline(prompt = "Enter mu: "))
           sigma <- as.numeric(readline(prompt = "Enter sigma: "))
           samples <- normal_acceptance_rejection(n, mu, sigma)
           cat("The Random Samples are:\n", samples, "\n")
         },
         "e" = {
           n <- as.integer(readline(prompt = "Enter how many Gamma random variables to generate: "))
           shape <- as.numeric(readline(prompt = "Enter shape: "))
           rate <- as.numeric(readline(prompt = "Enter rate: "))
           samples <- gamma_acceptance_rejection(n, shape, rate)
           cat("The Random Samples are:\n", samples, "\n")
         },
         "f" = {
           n <- as.integer(readline(prompt = "Enter how many Beta random variables to generate: "))
           alpha <- as.numeric(readline(prompt = "Enter alpha: "))
           beta <- as.numeric(readline(prompt = "Enter beta: "))
           samples <- beta_distribution(n, alpha, beta)
           cat("The Random Samples are:\n", samples, "\n")
         },
         "g" = {
           n <- as.integer(readline(prompt = "Enter how many Normal random variables to generate: "))
           mu <- as.numeric(readline(prompt = "Enter mu: "))
           sigma <- as.numeric(readline(prompt = "Enter sigma: "))
           samples <- normal_box_muller(n, mu, sigma)
           cat("The Random Samples are:\n", samples, "\n")
         },
         "h" = {
           n <- as.integer(readline(prompt = "Enter how many Uniform random variables to generate: "))
           a <- as.integer(readline(prompt = "Enter value of a: "))
           c <- as.integer(readline(prompt = "Enter value of c: "))
           m <- as.integer(readline(prompt = "Enter value of m: "))
           seed <- as.integer(readline(prompt = "Enter value of seed: "))
           samples <- uniform_shift_operator(n, a, c, m, seed)
           cat("The Random Uniform samples are:\n", samples, "\n")
         },
         cat("Invalid choice!\n")
  )
}