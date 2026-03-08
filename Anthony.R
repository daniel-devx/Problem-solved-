set.seed(123)

# Parameters
pop_size <- 50
generations <- 100
chrom_length <- 40
pc <- 0.80
pm <- 0.25

bits_per_var <- 10

# Bounds
lower <- c(1,0,-2,0)
upper <- c(3,5,1,4)

# Decode binary chromosome
decode <- function(chrom){
  
  vars <- c()
  
  for(i in 1:4){
    start <- (i-1)*bits_per_var + 1
    end <- i*bits_per_var
    bits <- chrom[start:end]
    decimal <- sum(bits * 2^((bits_per_var-1):0))
    value <- lower[i] + decimal*(upper[i]-lower[i])/(2^bits_per_var -1)
    vars <- c(vars,value)
  }
  
  return(vars)
}

# Objective function
fitness_function <- function(x){
  x1<-x[1]; x2<-x[2]; x3<-x[3]; x4<-x[4]
  
  f <- 2*x1*x2*x3*x4 -
    4*x1*x2*x3 -
    2*x2*x3*x4 -
    x1*x2 -
    x3*x4 +
    x1^2 + x2^2 + x3^2 + x4^2 -
    2*x1 -4*x2 +4*x3 -2*x4
  
  return(f)
}

# Initialize population
population <- matrix(sample(0:1,pop_size*chrom_length,replace=TRUE),
                     nrow=pop_size)

best <- numeric(generations)
best_so_far <- numeric(generations)
avg_fitness <- numeric(generations)

global_best <- -Inf

cat("Starting GA...\n")

# CREATE CSV FILE - DEFINE FILE_PATH HERE
file_path <- "C:/Users/acer/Documents/ga_results.csv"

# Create the file with headers
cat("Generation,Best,BestSoFar,AvgFitness\n", file = file_path)

# Verify file was created
if(file.exists(file_path)) {
  cat("CSV file created successfully at:", file_path, "\n")
} else {
  cat("ERROR: Could not create CSV file!\n")
}

# Main GA loop
for(g in 1:generations){
  
  fitness <- numeric(pop_size)
  
  # Evaluate fitness
  for(i in 1:pop_size){
    vars <- decode(population[i,])
    fitness[i] <- fitness_function(vars)
  }
  
  # Store statistics
  avg_fitness[g] <- mean(fitness)
  best[g] <- max(fitness)
  
  if(best[g] > global_best){
    global_best <- best[g]
  }
  
  best_so_far[g] <- global_best
  
  # Print progress every 10 generations
  if(g %% 10 == 0 || g == 1){
    best_idx <- which.max(fitness)
    best_vars <- decode(population[best_idx,])
    cat(sprintf("Gen %d: Best = %.4f, Avg = %.4f, Global Best = %.4f\n", 
                g, best[g], avg_fitness[g], global_best))
    cat(sprintf("  Best vars: x1=%.4f, x2=%.4f, x3=%.4f, x4=%.4f\n", 
                best_vars[1], best_vars[2], best_vars[3], best_vars[4]))
    
    # Append to CSV
    cat(sprintf("%d,%.4f,%.4f,%.4f\n", 
                g, best[g], best_so_far[g], avg_fitness[g]), 
        file = file_path, append = TRUE)
  }
  
  # Selection (Roulette wheel)
  shift <- abs(min(fitness)) + 1
  fitness_shifted <- fitness + shift
  prob <- fitness_shifted / sum(fitness_shifted)
  
  new_pop <- matrix(0, pop_size, chrom_length)
  
  for(i in 1:pop_size){
    idx <- sample(1:pop_size, 1, prob=prob)
    new_pop[i,] <- population[idx,]
  }
  
  # Crossover
  for(i in seq(1, pop_size-1, 2)){
    if(runif(1) < pc){
      point <- sample(2:(chrom_length-1), 1)
      temp <- new_pop[i, point:chrom_length]
      new_pop[i, point:chrom_length] <- new_pop[i+1, point:chrom_length]
      new_pop[i+1, point:chrom_length] <- temp
    }
  }
  
  # Mutation
  for(i in 1:pop_size){
    for(j in 1:chrom_length){
      if(runif(1) < pm){
        new_pop[i,j] <- 1 - new_pop[i,j]
      }
    }
  }
  
  population <- new_pop
}

# Final results
cat("\nGA Completed!\n")
cat(sprintf("Global Best Fitness: %.4f\n", global_best))

# Find and display the best solution
final_fitness <- numeric(pop_size)
for(i in 1:pop_size){
  vars <- decode(population[i,])
  final_fitness[i] <- fitness_function(vars)
}
best_idx <- which.max(final_fitness)
best_solution <- decode(population[best_idx,])

cat("Best solution found:\n")
cat(sprintf("x1 = %.4f\n", best_solution[1]))
cat(sprintf("x2 = %.4f\n", best_solution[2]))
cat(sprintf("x3 = %.4f\n", best_solution[3]))
cat(sprintf("x4 = %.4f\n", best_solution[4]))
cat(sprintf("Fitness = %.4f\n", final_fitness[best_idx]))

# Define the file path (use your actual desired path)
file_path <- "C:/Users/acer/Documents/ga_results.csv"

# Now create the data frame and save (if you have the vectors 'best', 'best_so_far', 'avg_fitness')
ga_results <- data.frame(
  Generation = 1:generations,
  Best = best,
  BestSoFar = best_so_far,
  AvgFitness = avg_fitness
)

write.csv(ga_results, file_path, row.names = FALSE)
cat("\nResults saved to:", file_path, "\n")

