
# mise en place
rm(list = ls())
setwd('/Users/tatu/Desktop/startup')

# initialize parameters
alpha <- 0.5 # threat sensitivity
eta <- 0.01 # learning rate
epsilon <- 0.0001 # convergence threshold


# initial power distribution
P <- c(0.25, 0.25, 0.25, 0.25) # power for China, Russia, USA, and Europe

# function to calculate threat perception
calculate_threat <- function(P, i) { # excludes player i,
  return(sum(P[-i]^2)) # 2nd power makes big threats more pronounced
}

# function to calculate gradient of utility (U = P_i - a*sum(P_(<>i)^2))
calculate_gradient <- function(P, alpha, i) {
  return(1-2*alpha*sum(P[-i]))
}

# interation function
iterate_power <- function(P, alpha, eta, epsilon) {
  iteration <- 0
  max_change <- Inf # set initial max change to a large value
  
  while(max_change > epsilon) {
    iteration <- iteration + 1
    
    # calculate gradients for each player
    gradients <- sapply(1:length(P), function(i) calculate_gradient(P, alpha, i))
    print(gradients)
    
    #update power levels
    P_new <- pmax(0, P + eta * gradients) # ensure non-negativity
    print(P_new)
    
    # normalize power levels
    P_new <- P_new / sum(P_new)
    print(P_new)
    
    # check convergence
    max_change <- max(abs(P_new - P))
    print(max_change)
    
    # update power levels for next iteration
    P <- P_new
    
    # print progress
    cat('iteration: ', iteration, "\n")
    cat('power levels: ', round(P, 4), "\n")
    cat('max change: ', round(max_change, 6), "\n\n")
    
  }
  
  return(P)
  
}

# run the iteration
final_power <- iterate_power(P, alpha, eta, epsilon)

# display final power distribution
cat('final power distribution: ', round(final_power, 4), '\n')

