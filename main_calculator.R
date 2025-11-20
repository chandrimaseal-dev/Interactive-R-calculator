source("arithmatic.R")
source("descriptive.R")
source("inferential.R")
source("numerical.R")
source("simulation.R")

# Main calculator function
main_calculator <- function() {
  cat("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~\n")
  cat("  R SCIENTIFIC CALCULATOR BY CHANDRIMA    \n")
  cat("~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~\n")
  
  while(TRUE) {
    cat("\nMAIN MENU:\n")
    cat("1. ARITHMETIC FUNCTIONS\n")
    cat("2. DESCRIPTIVE STATISTICAL FUNCTIONS\n")
    cat("3. INFERENTIAL STATISTICAL FUNCTIONS\n")
    cat("4. NUMERICAL ANALYSIS\n")
    cat("5. SIMULATION\n")
    cat("6. EXIT\n")
    
    choice <- as.integer(readline(prompt = "Enter your choice (1-6): "))
    
    switch(choice,
           "1" = arithmetic_menu(),
           "2" = descriptive_menu(),
           "3" = inferential_menu(),
           "4" = numerical_menu(),
           "5" = simulation_menu(),
           "6" = {
             cat("More updates coming soon! Stay tuned\n")
             break
           },
           cat("Invalid choice! Please enter a number between 1-6.\n")
    )
  }
}

# Run the calculator
main_calculator()
