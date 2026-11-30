library(dagitty)
set.seed(42)

mod1 <- dagitty("dag { Z -> X ; Z -> Y ; X -> Y }")
mod2 <- dagitty("dag { X -> Y ; Z -> Y }")

# Check the back - door criterion ( find the minimal adjustment sets )
print(adjustmentSets(mod1, "X", "Y")) # Return { Z }
print(adjustmentSets(mod2, "X", "Y")) # Return {}

#-------------------------------------------

# For M1 ( Z -> X , Z -> Y , X -> Y )
theta_z_M1   <- runif(1, 0, 1) # P(Z = 1)
theta_x0_M1  <- runif(1, 0, 1) # P(X = 1 | Z = 0)
theta_x1_M1  <- runif(1, 0, 1) # P(X = 1 | Z = 1)
theta_y00_M1 <- runif(1, 0, 1) # P(Y = 1 | Z = 0, X = 0)
theta_y01_M1 <- runif(1, 0, 1) # P(Y = 1 | Z = 0, X = 1)
theta_y10_M1 <- runif(1, 0, 1) # P(Y = 1 | Z = 1, X = 0)
theta_y11_M1 <- runif(1, 0, 1) # P(Y = 1 | Z = 1, X = 1)

# For M2 ( X -> Y , Z -> Y )
theta_z_M2   <- runif(1, 0, 1) # P(Z = 1)
theta_x_M2   <- runif(1, 0, 1) # P(X = 1)
theta_y00_M2 <- runif(1, 0, 1) # P(Y = 1 | Z = 0, X = 0)
theta_y01_M2 <- runif(1, 0, 1) # P(Y = 1 | Z = 0, X = 1)
theta_y10_M2 <- runif(1, 0, 1) # P(Y = 1 | Z = 1, X = 0)
theta_y11_M2 <- runif(1, 0, 1) # P(Y = 1 | Z = 1, X = 1)

#-------------------------------------------

M1 <- function(n) {
  Z <- rbinom(n, size = 1, prob = theta_z_M1)
  
  prob_X <- theta_x0_M1 * (1 - Z) + theta_x1_M1 * Z
  X <- rbinom(n, size = 1, prob = prob_X)
  
  prob_Y <- theta_y00_M1 * (1 - Z) * (1 - X) +
    theta_y01_M1 * (1 - Z) * X +
    theta_y10_M1 * Z * (1 - X) +
    theta_y11_M1 * Z * X
  Y <- rbinom(n, size = 1, prob = prob_Y)
  
  # Adjustment formula:
  # P( Y = 1 | do( X = 1)) = P( Y = 1 | X = 1, Z = 0) P(Z = 0) + P( Y = 1 | X = 1, Z = 1)*P(Z = 1)
  # where P( Z = 0 ) = 1 - P( Z = 1 )
  
  prob_Z1 <- mean(Z) # P ( Z = 1 )
  prob_Z0 <- 1 - prob_Z1 # P ( Z = 0 ) = 1 = P ( Z = 1 )
  
  prob_Y_given_X1_Z1 <- mean(Y[X == 1 & Z == 1]) # P ( Y = 1 | X = 1 , Z = 1 )
  prob_Y_given_X1_Z0 <- mean(Y[X == 1 & Z == 0]) # P ( Y = 1 | X = 1 , Z = 0 )
  
  prob_Y_do_X1 <- (prob_Y_given_X1_Z1 * prob_Z1) + (prob_Y_given_X1_Z0 * prob_Z0)
  prob_Y_X1 <- mean(Y[X == 1]) # P ( Y = 1 | X = 1 )
  
  bias_M1 <- prob_Y_do_X1 - prob_Y_X1 # bias = P ( Y | do ( X = 1 )) - P ( Y | X = 1 )
  return(bias_M1)
}

#-------------------------------------------

M2 <- function(n) {
  X <- rbinom(n, size = 1, prob = theta_x_M2)
  Z <- rbinom(n, size = 1, prob = theta_z_M2)
  
  # P ( Y = 1 | Z , X ) = P ( Y = 1 | Z = 0 , X = 0 )( 1 - Z )( 1 - X ) + P ( Y = 1 | Z = 0 , X = 1 )Z( 1 - X ) + P ( Y = 1 | Z = 1 , X = 0 ) ( 1 - Z ) X + P ( Y = 1 | Z = 1 , X = 1 ) Z X 
  prob_Y <- theta_y00_M2 * (1 - Z) * (1 - X) +
    theta_y01_M2 * (1 - Z) * X +
    theta_y10_M2 * Z * (1 - X) +
    theta_y11_M2 * Z * X
  Y <- rbinom(n, size = 1, prob = prob_Y)
  
  # Adjustment formula : P ( Y = 1 | do ( X = 1 ) ) = P ( Y = 1 | X = 1 , Z = 1 ) * P ( Z = 1 ) + P ( Y = 1 | X = 1 , Z = 0 ) * P ( Z = 0 ) 
  prob_Z1 <- mean(Z) # P ( Z = 1 )
  prob_Z0 <- 1 - prob_Z1 # P ( Z = 0 )
  
  prob_Y_given_X1_Z1 <- mean(Y[X == 1 & Z == 1]) # P ( Y = 1 | X = 1 , Z = 1 )
  prob_Y_given_X1_Z0 <- mean(Y[X == 1 & Z == 0]) # P ( Y = 1 | X = 1 , Z = 0 )
  
  prob_Y_do_X1 <- (prob_Y_given_X1_Z1 * prob_Z1) + (prob_Y_given_X1_Z0 * prob_Z0)
  prob_Y_X1 <- mean(Y[X == 1]) # P ( Y = 1 | Z = 1 )
  
  bias_M2 <- prob_Y_do_X1 - prob_Y_X1 # bias = P ( Y | do ( X = 1 ) ) - P ( Y | X = 1 )
  return(bias_M2)
}

#-------------------------------------------

sample_size <- c(100, 500, 2000)
iterations <- 300

M1_bias <- numeric()
M2_bias <- numeric()

for (n in sample_size) {
  biases_1 <- numeric()
  biases_2 <- numeric()
  
  for (i in 1:iterations) {
    biases_1[i] <- M1(n)
    biases_2[i] <- M2(n)
  }
  
  M1_bias <- c(M1_bias, mean(biases_1, na.rm = TRUE))
  M2_bias <- c(M2_bias, mean(biases_2, na.rm = TRUE))
}

print(paste("M1 bias:", paste(round(M1_bias, 4), collapse = ", ")))
print(paste("M2 bias:", paste(round(M2_bias, 4), collapse = ", ")))

#-------------------------------------------

plot(sample_size, M1_bias, type = "l", col = "red",
     ylim = range(c(M1_bias, M2_bias)),
     main = "Simulation with dagitty",
     xlab = "Number of samples",
     ylab = "Average Bias")

lines(sample_size, M2_bias, col = "blue")
legend("topright", legend = c("M1", "M2"), col = c("red", "blue"), lty = 1)