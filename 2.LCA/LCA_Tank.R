rm(list = ls())
library(shiny)
library(readr)
library(dplyr)
library(ggplot2)
library(scales)
library(reshape2)
library(tibble)
library(lubridate)

# -------------------------------------------
# Identify materials uploaded
# -------------------------------------------
LCI.materials <- read.csv("C:/Users/kosbo/Documents/Natalie_Masters/LCA_Project_2/LCIMaterialsWS.csv")

# -------------------------------------------
# Define function for water tank LCA
# -------------------------------------------
LCA.tank <- function(tank.Option, materials) {
  
  
  # Split materials by scope
  materials.split <- split(materials, materials$scope)
  
  # Intervention frequency by material
  if (tank.Option == "HDPE") {
    interventions.wall <- 1.5
  } else if (tank.Option == "Steel") {
    interventions.wall <- 2.5
  } else if (tank.Option == "F.Tank") {
    interventions.wall <- 1.8
  } else {
    stop("Unknown tank option")
  }
  
  # Material subset
  tank_body <- dplyr::mutate(materials.split[[tank.Option]],
                             interventions = interventions.wall)
  
  # Impact calculations
  LCA.matrix <- dplyr::mutate(
    tank_body,
    TotalMaterials.Q = quantities,   # kg
    materials.LC     = TotalMaterials.Q * interventions,
    Energy.LC        = materials.LC * energy,
    CO2.LC           = materials.LC * CO2,
    NOx.LC           = materials.LC * NOX,
    SO2.LC           = materials.LC * SO2
  )
  
  # Summarize totals
  LCA.results <- list(
    Energy = sum(LCA.matrix$Energy.LC, na.rm = TRUE),
    CO2    = sum(LCA.matrix$CO2.LC, na.rm = TRUE),
    NOx    = sum(LCA.matrix$NOx.LC, na.rm = TRUE),
    SO2    = sum(LCA.matrix$SO2.LC, na.rm = TRUE)
  )
  
  return(LCA.results)
}

# -------------------------------------------
# Design options (3 materials)
# -------------------------------------------
tank.Options <- c("HDPE", "Steel", "F.Tank")

# -------------------------------------------
# LCA calculations (3 design options)
# -------------------------------------------
Option1 <- LCA.tank(tank.Options[1], LCI.materials)
Option2 <- LCA.tank(tank.Options[2], LCI.materials)
Option3 <- LCA.tank(tank.Options[3], LCI.materials)

results <- as.data.frame(rbind(
  Option1 = unlist(Option1),
  Option2 = unlist(Option2),
  Option3 = unlist(Option3)
))

# -------------------------------------------
# Bar plots for quick comparison
# -------------------------------------------
barplot(as.numeric(results$Energy), names.arg = rownames(results), las = 2,
        col = "steelblue", main = "Energy Consumption by Material", ylab = "Energy (MJ)")
barplot(results$CO2, names.arg = row.names(results), main = "CO2 Emissions", col = "lightblue")
barplot(results$NOx, names.arg = row.names(results), main = "NOx Emissions", col = "lightgreen")
barplot(results$SO2, names.arg = row.names(results), main = "VOC Emissions", col = "lightcoral")

round(results, 2)
apply(results, 2, function(x) (max(x)-min(x))/mean(x))

# -------------------------------------------
# Multi-Criteria Decision Making (AHP)
# -------------------------------------------
alternatives <- rownames(results)
indicators <- colnames(results)

getWeights <- function(mat) { 
  eigenvec <- eigen(mat)$vectors[,1] 
  w <- Re(eigenvec / sum(eigenvec)) 
  return(w)
}

AHP <- function(criteria_weights, alternatives_mats) { 
  criteria_w <- getWeights(criteria_weights) 
  alt_weights <- sapply(alternatives_mats, getWeights) 
  result <- alt_weights %*% criteria_w 
  return(result)
}

# -------------------------------------------
# --- Input values ---
vals <- c(`Option 1`=1139017.5, `Option 2`=501667.6, `Option 3`=1483205.4  )
CO2_vals <- c(`Option 1`=5512808 , `Option 2`=12828747 , `Option 3`=6908443 )
NOX_vals <- c(`Option 1`=1036.950,     `Option 2`=7335.174,     `Option 3`=2455.259  )
SO2_vals <- c(`Option 1`=4264.050,    `Option 2`=23603.144,    `Option 3`=7473.023)

# --- Pairwise matrices (lower is better) ---
energy <- outer(vals, vals, function(xi, xj) xj/xi)
CO2 <- outer(CO2_vals, CO2_vals, function(xi, xj) xj/xi)
NOX <- outer(NOX_vals, NOX_vals, function(xi, xj) xj/xi)
SO2 <- outer(SO2_vals, SO2_vals, function(xi, xj) xj/xi)

# --- Display nicely ---
round(energy, 3)
round(CO2, 3)
round(NOX, 3)
round(SO2, 3)


# Bundle criteria matrices
APCL <- list(energy = energy, CO2 = CO2, NOX = NOX, SO2 = SO2)
# Criterion comparison (4×4)
CWPC <- t(matrix(c(
  1,   4,   5,   5,
  1/4, 1,   3,   3,
  1/5, 1/3, 1,   2,
  1/5, 1/3,   1/2,   1
), nrow = length(APCL),
ncol = length(APCL),
dimnames = list(names(APCL), names(APCL))))

# -------------------------------------------
# Run AHP
# -------------------------------------------
results.AHP <- AHP(CWPC, APCL)
results.AHP <- Re(results.AHP)

# -------------------------------------------
# Pie chart for ranking visualization
# -------------------------------------------
piepercent <- round(100 * results.AHP, 1)
colors <- c("lightblue", "steelblue4", "lightgreen")

pie(results.AHP,
    labels = paste(alternatives, "-", piepercent, "%"),
    col = colors,
    radius = 1,
    main = "Ranking of Tank Material Options (AHP)")

legend("bottomleft",
       legend = alternatives,
       cex = 0.8,
       fill = colors,
       title = "Design Options")

