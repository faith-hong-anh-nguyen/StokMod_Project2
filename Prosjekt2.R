# 1b 

#b1

# Parameters 
lambda = 5 # Birth rate, arrival 
mu = 6 # Death rate which is 60min/10min per patient  = 6 patients per hour 
tot_hours = 50 * 24 

# Variables 
X = numeric(tot_hours) # Number of patients at time t
X[1] = 0 
t = numeric(tot_hours) 
t[1] = 0 

# Simulation 

for(b in 2:tot_hours){
  i = X[b-1] # Number of patients at previous step
  
  # Drawing the increments from an exp distribution
  s = rexp(1, rate = lambda + mu) # Drawing a time increment
  t[b] = t[b-1] + s
  
  u = runif(1, 0, 1) # a birth (arrival) or death (service completion)
  
  # Determine if it is a birth or death process 
  
  if (u < lambda/(lambda+mu)){
    X[b] = i+1 # Birth 
  }
  else{
    X[b] = max(i-1,0) # Death, Non-negative
  }
}
#print(X)
plot(t, X, type="s", col="blue", xlab="Time (hours)", ylab="Number of Patients in UCC", main="Simulation of M/M/1 Queue over 50 Days")

#b2

L = mean(X) # The long-run mean number of patients 

W = L/lambda

cat("Estimated long-run mean number of patients (L):", L, "\n")
cat("Estimated time a patient spends in the UCC (W):", W, "hours\n")

# b3 95% confidence interval 
# Writing the code above as a function

simulate_queue <- function(lambda, mu, tot_hours) {
  X = numeric(tot_hours) # Number of patients at time t
  X[1] = 0 
  t = numeric(tot_hours)
  t[1] = 0
  
  for (b in 2:tot_hours) {
    i = X[b-1]
    
    # Drawing the increments from an exponential distribution
    s = rexp(1, rate = lambda + mu) # Drawing a time increment
    t[b] = t[b-1] + s
    
    u = runif(1, 0, 1) # Random number to decide birth (arrival) or death (service completion)
    
    # Determine if it is a birth or death process
    if (u < lambda / (lambda + mu)) {
      X[b] = i + 1 # Arrival of a new patient
    } else {
      X[b] = max(i-1, 0) # Completion of service (Non-negative)
    }
  }
  
  L = mean(X) # Long-run mean number of patients
  W = L / lambda # Average time spent in the UCC
  return(list(X = X, W = W))# (Return the mean time a patient spends in the UCC
}

# Repeat the simulation 30 times

result = simulate_queue(lambda, mu, 12)
X = result$X
W = result$W
n_sim = 30
W_values = numeric(n_sim)

for (i in 1:n_sim) {
  W_values[i] = simulate_queue(lambda, mu, tot_hours)
}

# Mean and standard deviation of W
mean_W = mean(W_values)
sd_W = sd(W_values)

# Calculate the 95% Confidence Interval
error_margin = 1.96 * (sd_W / sqrt(n_sim))
CI_lower = mean_W - error_margin
CI_upper = mean_W + error_margin

cat("Estimated mean time a patient spends in the UCC (W):", mean_W, "hours\n")
cat("Approximate 95% Confidence Interval for W:", CI_lower, "to", CI_upper, "hours\n")

# b4 

# Parameters and variables
lambda = 5  
mu = 6      
tot_hours = 12  

X = numeric(tot_hours + 1)
X[1] = 0     
t = numeric(tot_hours + 1)  
t[1] = 0       

# Simulation for 12 hours
time = 0

for (h in 1:tot_hours) {
  i = X[h]  # Number of patients from the previous step
  
  # Drawing the increments from an exponential distribution
  s = rexp(1, rate = lambda + mu)  # Drawing a time increment
  time = time + s   # Update time
  
  t[h+1] = time  # Append the new time to the time vector (h+1 for the next index)
  
  u = runif(1, 0, 1)  # A random number to decide birth (arrival) or death (service completion)
  
  # Determine if it is a birth or death process
  if (u < lambda / (lambda + mu)) {
    X[h + 1] = i + 1  # Birth (arrival)
  } else {
    X[h + 1] = max(i - 1, 0)  # Death (service completion), ensuring non-negative patients
  }
  
}

result = simulate_queue(lambda, mu, 12)
X = result$X
W = result$W

# Plot with a series of horizontal lines (step plot)
plot(result$t, X, type="s", col="blue", xlab="Time (hours)", ylab="Number of Patients in UCC", 
     main="Realization of {X(t)} for 12 Hours")
