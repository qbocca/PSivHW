library(parallel)
library(optimx)

load(file="mydata.rda")

# Open a connection to a text file to save outputs
output_file <- "model_outputs.txt"
sink(output_file)

# Print the first few rows of the data frame
cat("First few rows of my_sum:\n")
print(head(my_sum))

# Constant sigma function
loglik <- function(parameters, Ht, Age) {
  B0  <- parameters["B0"]
  B1  <- parameters["B1"]
  sig <- parameters["sig"]
  
  exp.value <- B0 * exp(B1 / Age)
  
  result <- sum(dnorm(exp.value, Ht, sig, log = TRUE))
  
  return(-result)
}

inits <- c(B0 = 100, B1 = -7, sig = 3)
scaling <- round(inits, 4)

# Assuming 'my_sum' has a column 'PLOTID' that identifies each plot
unique_plots <- unique(my_sum$PLOTID)

# Define a function to fit the model for a single plot
fit_model <- function(plot) {
  plot_data <- subset(my_sum, PLOTID == plot)
  
  fit <- tryCatch({
    optimx(inits, loglik,
           Ht = plot_data$HDom,
           Age = plot_data$AGE,
           control = list(all.methods = TRUE, maxit = 10000, parscale = scaling))
  }, error = function(e) {
    return(data.frame(plot_id = plot, B0 = NA, B1 = NA, sig = NA))
  })
  
  return(data.frame(plot_id = plot, 
                    B0 = fit$par["B0"], 
                    B1 = fit$par["B1"], 
                    sig = fit$par["sig"]))
}

# Use mclapply to fit models in parallel
results_list <- mclapply(unique_plots, fit_model, mc.cores = detectCores() - 1)

# Combine results into a single data frame
coefficients_df <- do.call(rbind, results_list)

# Print summary of coefficients
cat("\nSummary of coefficients:\n")
print(summary(coefficients_df))

# Print the coefficients data frame
cat("\nCoefficients Data Frame:\n")
print(coefficients_df)

# Close the connection to the text file
sink()

# Optionally, you can also print a message to the console
cat("Outputs have been saved to", output_file, "\n")




