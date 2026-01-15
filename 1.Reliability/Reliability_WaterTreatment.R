#LCA_1 project section 2
rm (list = ls())            #clear environment

library(expm)
library(FaultTree)
library(reshape2)
library(ggplot2)

#define states
stateNames <- c("New", "Good", "Reasonable", "Poor", "Unsatisfactory")
# probabilities of deterioration 
p <- c(0.05, .368, 0.819, 0.93, 1.0)
statesProb <- matrix(c(
  p[1], 1-p[1], 0, 0, 0,
  0, p[2], 1-p[2], 0, 0,
  0, 0, p[3], 1-p[3], 0,
  0, 0, 0, p[4], 1-p[4],
  0, 0, 0, 0, p[5]
  
), nrow = 5, byrow = TRUE)
#names for rows and columns
row.names(statesProb) <- stateNames
colnames(statesProb) <- stateNames
#output in matrix
statesProb


#simulate forcast; input condition: years
forecast <- function(years, probMatrix, initialState) {
  return(round(initialState %*% (probMatrix %^% years), 3))
}
#WS in 30 years
no.years <- 30
initialState <- matrix(c(1,0,0,0,0),nrow=1, byrow=TRUE)
years <- as.matrix(seq(1,no.years,1))
results <- t(apply(X = years, 1, FUN = forecast, statesProb, initialState))
results <- rbind(initialState, results)
colnames(results) <- stateNames
head(results)
tail(results)

#plot the results
results <- as.data.frame(results) 
results$year <- 0:no.years 
molten.results <- melt(results, id=c("year")) 
head(molten.results) 
colnames(molten.results) <- c("year", "condition", "probability")
p1 <- ggplot() + 
  geom_line(aes(y = probability, x = year, colour = condition), linewidth=1, 
            data = molten.results, stat="identity") + 
  ggtitle("Water System - Probability of states - 30 years") 
p1


# ------------------------------------------------------------
# Fault Tree
# ------------------------------------------------------------
# ------------------------------------------------------------
# Top Event: Supply of Potable Water Failure (Gate 1)
# ------------------------------------------------------------
treeWater <- ftree.make(type = "or", name = "Supply of Potable Water Failure")

# ------------------------------------------------------------
# Level 1: Major Components (Subsystems) 
# ------------------------------------------------------------
treeWater <- addLogic(treeWater, at = 1, type = "or", name = "Foundation Failure")
treeWater <- addLogic(treeWater, at = 1, type = "or", name = "Water Production/Storage Failure")
treeWater <- addLogic(treeWater, at = 1, type = "or", name = "Distribution Network Failure")

# ------------------------------------------------------------
# Foundation Subsystem
# ------------------------------------------------------------
treeWater <- addProbability(treeWater, at = 2, prob = 1e-5,
                            name = "Foundation Settlement / Geotechnical Failure")

# ------------------------------------------------------------
# Water Production/storage Failure Subsystem
# ------------------------------------------------------------
treeWater <- addLogic(treeWater, at = 3, type = "and", name = "Desalination Unit Failure")
treeWater <- addLogic(treeWater, at = 3, type = "and", name = "Water Storage Failure")


treeWater <- addProbability(treeWater, at = 6, prob = 1.84e-5,
                            name = "Instrumental Failure")
treeWater <- addProbability(treeWater, at = 6, prob = 1.22e-5,
                            name = "Electrical Failure")
treeWater <- addProbability(treeWater, at = 6, prob = 7.36e-6,
                            name = "Mechanical Failure")

# ------------------------------------------------------------
# Storage Tank Subsystem
# ------------------------------------------------------------
treeWater <- addProbability(treeWater, at = 7, prob = 1.35e-4,
                            name = "Structural Deterioration")
treeWater <- addProbability(treeWater, at = 7, prob = 2.28e-6,
                            name = "Extreme Event Failure")

# ------------------------------------------------------------
# Distribution Network Subsystem
# ------------------------------------------------------------
treeWater <- addLogic(treeWater, at = 4, type = "or", name = "Passive Equipment Failure")
treeWater <- addLogic(treeWater, at = 4, type = "or", name = "Active Equipment Failure")
treeWater <- addProbability(treeWater, at = 13, prob = 5.71e-10,
                            name = "HX Rupture")
treeWater <- addProbability(treeWater, at = 13, prob = 3.42e-10,
                            name = "Pipe Leak")
treeWater <- addProbability(treeWater, at = 14, prob = 3.42e-9,
                            name = "Pump Failure to Run")
treeWater <- addProbability(treeWater, at = 14, prob = 2.74e-9,
                            name = "Valving active failure")  
treeWater <- addProbability(treeWater, at = 4, prob = 3.00e-5,
                            name = "Instrumentation & Control Failure")
treeWater <- addProbability(treeWater, at = 4, prob = 2.74e-6,
                            name = "Human Response Failure")
treeWater <- addProbability(treeWater, at = 4, prob = 2.28e-7,
                            name = "Externally Caused Stoppage")


# ------------------------------------------------------------
# Calculate and Output Results
# ------------------------------------------------------------
treeWater <- ftree.calc(treeWater)

##-----probability with faulttree


# --- Extract top event probability (annual failure) ---
Pfa <- treeWater$PBF[1]
Pfa  # print annual probability of failure

# --- Define number of years for cumulative probability ---
no.years <- 30   # you can change this to any period (e.g., 10, 30, 100)

# --- Compute cumulative failure probability ---
Pfn <- 1 - (1 - Pfa)^no.years
Pfn  # print probability of failure over N years
##Pfa_eff <- Pfa * 1   # scale down if required - based on fault tree

statesProb2 <- matrix(c(
  p[1] - Pfa,    1 - p[1] - Pfa,  0,               0,              Pfa,
  0,             p[2] - Pfa,      1 - p[2] - Pfa,  0,              Pfa,
  0,             0,               p[3] - Pfa,      1 - p[3] - Pfa, Pfa,
  0,             0,               0,               p[4] - Pfa,     1 - p[4] + Pfa,
  0,             0,               0,               0,              1
), nrow = 5, byrow = TRUE)

# Normalize each row to sum to 1 (safeguard)
statesProb2 <- statesProb2 / rowSums(statesProb2)

row.names(statesProb2) <- stateNames
colnames(statesProb2) <- stateNames

statesProb2

#run simulation
results2 <- t(apply(X = years, 1, FUN = forecast, statesProb2, initialState))
results2 <- rbind(initialState, results2)
colnames(results2) <- stateNames

#print out results
tail(results)
tail(results2)

#plot the results
results2 <- as.data.frame(results2)
results2$year <- 0:no.years
molten.results2 <- melt(results2, id=c("year"))
colnames(molten.results2) <- c("year", "condition", "probability")
p2 <- ggplot() +
  geom_line(aes(y = probability, x = year, colour = condition), linewidth=1,
            data = molten.results2, stat="identity") +
  ggtitle("Water System - Probability of states - 30 years - including the fault tree")
p2

# ------------------------------------------------------------
# Add event E
# ------------------------------------------------------------
# Updated matrix including Event E effect
statesProb3 <- matrix(c(
  0.8*p[1] - Pfa,  1 - p[1] - Pfa,  0.2*p[1],       0,              0,
  0,                   0.8*p[2] - Pfa,  1 - p[2] - Pfa,  0.2*p[2],       0,
  0,                   0,                   0.8*p[3] - Pfa,  1 - p[3] - Pfa,  0.2*p[3] + Pfa,
  0,                   0,                   0,                   0.8*p[4] - Pfa,  1 - p[4] + 0.2*p[4] + Pfa,
  0,                   0,                   0,                   0,              p[5]
), nrow = 5, byrow = TRUE)

# Ensure rows sum to 1
statesProb3 <- statesProb3 / rowSums(statesProb3)

row.names(statesProb3) <- stateNames
colnames(statesProb3) <- stateNames
statesProb3

# Run forecast for the 30-year period with Event E
results3 <- t(apply(X = years, 1, FUN = forecast, statesProb3, initialState))
results3 <- rbind(initialState, results3)
colnames(results3) <- stateNames

# Prepare data for plotting
results3 <- as.data.frame(results3)
results3$year <- 0:no.years

molten.results3 <- melt(results3, id = c("year"))
colnames(molten.results3) <- c("year", "condition", "probability")

# Plot
p3 <- ggplot() +
  geom_line(aes(y = probability, x = year, colour = condition),
            linewidth = 1,
            data = molten.results3, stat = "identity") +
  ggtitle("Water System - Probability of States - 30 Years (Including Event E)") +
  theme_minimal()

p3

# --- Updated 5x5 transition matrix including  repair actions ---

statesProb4 <- matrix(c(
  0.8*p[1] - Pfa,  1 - p[1],            0.2*p[1],         0,              Pfa,
  0.7*p[2],        0.1*p[2] - Pfa,      1 - p[2] ,        0.2*p[2],        Pfa,
  0.7*p[3],        0,                   0.1*p[3] - Pfa,  1 - p[3],        0.2*p[3] + Pfa,
  0,               0.5*p[4],            0,                 0.3*p[4] - Pfa,  1 - p[4] + 0.2*p[4] + Pfa,
  0,               0.5*p[5],        0,               0,               0.5*p[5]
), nrow = 5, byrow = TRUE)


# Assign names
row.names(statesProb4) <- stateNames
colnames(statesProb4) <- stateNames

# Inspect
statesProb4
#run forecast
results4 <- t(apply(X = years, 1, FUN = forecast, statesProb4, initialState))
results4 <- rbind(initialState, results4)
colnames(results4) <- stateNames


results4 <- as.data.frame(results4)
results4$year <- 0:no.years
molten.results4 <- melt(results4, id = "year")
colnames(molten.results4) <- c("year", "condition", "probability")

p4 <- ggplot() +
  geom_line(aes(y = probability, x = year, colour = condition),
            linewidth = 1, data = molten.results4, stat = "identity") +
  ggtitle("Water System - Probability of States (30 years, Including Repairs and Event E)") +
  theme_minimal()

p4


# ------------------------------------------------------------
# Function to compute Mean Time To Failure (MTTF)
# ------------------------------------------------------------
# This function estimates how many years it takes
# for the system to reach near-certain failure (e.g., 0.99)
# based on the given Markov transition matrix.
# ------------------------------------------------------------
compute_mttf <- function(probMatrix, threshold = 0.99, max_years = 500) {
  
  # Start in the "New" state (state 1)
  current_state <- matrix(c(1, 0, 0, 0, 0), nrow = 1, byrow = TRUE)
  
  # Initialize cumulative probability of being in the failed state
  cumulative_pfa <- 0
  
  # Loop year by year until reaching threshold
  for (year in 1:max_years) {
    
    # Compute next year's distribution
    next_state <- current_state %*% probMatrix
    
    # Add probability of being in the failure ("Unsatisfactory") state (state 5)
    cumulative_pfa <- cumulative_pfa + next_state[5]
    
    # Update state
    current_state <- next_state
    
    # Stop when failure probability threshold reached
    if (cumulative_pfa >= threshold) {
      return(year)
    }
  }
  
  # If never reaches threshold, return max_years
  return(max_years)
}


# ------------------------------------------------------------
# Compute MTTF for each scenario
# ------------------------------------------------------------
# 1. Base deterioration model (no fault tree or repair)
mttf1 <- compute_mttf(statesProb)

# 2. Model including fault-tree failure influence
mttf2 <- compute_mttf(statesProb2)

# 3. Model including external event (Event E)
mttf3 <- compute_mttf(statesProb3)

# 4. Model including deterioration + fault + repairs
mttf4 <- compute_mttf(statesProb4)


# ------------------------------------------------------------
# Combine and compare results
# ------------------------------------------------------------
mttf_results <- data.frame(
  Model = c("Base Deterioration", "With Fault Tree", "With Event E", "With Repairs"),
  MTTF_Years = c(mttf1, mttf2, mttf3, mttf4)
)

# Display results
print(mttf_results)
# ------------------------------------------------------------
# MTTF using failure rate
# ------------------------------------------------------------
#MTTFd = MTTF of the desalination unit
lambdad <-0.00002714  #units:hr
MTTFd <- 1/(lambdad * 24*365) #MTTF of desal unit in years

#MTTR using repair rate
repair_rate_desal <- 0.25 #repair rate per hour
MTTR_desal <- 1/ (repair_rate_desal*24)

repair_rate_civ <- 0.04 #repair rate per year
MTTR_civ <- 1/ (repair_rate_civ)


# ------------------------------------------------------------
#Value of information
# ------------------------------------------------------------
Oij <- c(-10000, -90000, -380000, -3000) 
Pj <- c(1-Pfn, Pfn, Pfn, 1-Pfn)
EV.repair <- sum(Oij[1:2]*Pj[1:2]) 
EV.noRepair <- sum(Oij[3:4]*Pj[3:4])
EV.perfectTest = Pj[1] * Oij[1] + Pj[3] * Oij[3]
EVPI = EV.perfectTest - max(EV.repair, EV.noRepair)
