# =============================================================================
# CORRIDOR INTEGRATION ANALYSIS
# =============================================================================
# Life Cycle Assessment - Project 3
# Integration Type: Physical/Spatial Co-location (Shared Excavation Corridor)
# Systems: Road (Birgit) + DN300 Sewer (Yansen) + Stormwater Manholes (Mohammadreza)
#          + DN200 Water Pipe (Alya - corridor section only)
# TODO: Water TANK does NOT share the same spatial corridor and should be included
# This analysis is SEPARATE from Water Service Integration because:
# - Water Service = hydraulic dependency (tank + pipe availability)
# - Corridor = spatial co-location (minimize physical excavations)
# Last Updated: 2026-067-01 by Natalie
#
# OBJECTIVE: 
# Optimize maintenance coordination for a 100m multi-infrastructure corridor (road, sewer, manholes, water pipe) through 
# spatial bundling strategies that minimize total road disruptions and maximize service availability while evaluating 
# trade-offs between closure frequency, duration, and maintenance deferral using Pareto optimization and life cycle assessment.
# =============================================================================
#
# NOTE ON DATA SOURCES:
# All maintenance and LCA data are pulled from two CSV files for consistency and version control:
#   - SystemInterventions.csv: Event frequencies, durations, and system parameters
#   - LCImaterialsGroup.csv: Life cycle inventory data (materials, energy, emissions, costs)
# This approach replaces hardcoded values and script-based excel extraction used in earlier versions,
# ensuring a single, transparent, and easily updatable data source for all analyses.
#
#
# Total assumed length of corridor: 100m

#
# FUTURE COMPLEXITY NOTE:
# Could incorporate excavation-induced deterioration (e.g., road surface degradation
# from repeated excavations accelerates next resurfacing need, or vibration impacts
# on adjacent pipe integrity). Would require feedback loops between systems where
# intervention frequency adjusts based on bundling history.
#

# =============================================================================

# Clear environment
rm(list = ls())
#set working directory
setwd("C:/Users/kosbo/Documents/Natalie_Masters/LCA_Project_3/Code_R")
# Load required libraries
library(timelineS)
library(lubridate)
library(ggplot2)
library(dplyr)
library(reshape2)

# Open PDF device to save all plots to multi-page PDF
pdf("Corridor_Analysis_Plots.pdf", width = 10, height = 8)

# =============================================================================
# =============================================================================
# TASK 2: MAINTENANCE PLANNING
# =============================================================================
# =============================================================================

# =============================================================================
# SECTION 2.1: CORE FUNCTIONS
# =============================================================================
# Following Tutorial Structure: plot.timeline, dist.Events, combine.lifeTimelines
# =============================================================================

# -----------------------------------------------------------------------------
# Function 1: plot.timeline()
# Purpose: Visualize intervention events on a timeline
# -----------------------------------------------------------------------------
plot.timeline <- function(lifetime, events.name, start.Date, plot.Name) {
  dataP <- data.frame(Events = events.name, 
                      Event_Dates = ymd(start.Date) + years(lifetime))
  timelineS(dataP, 
            main = plot.Name, 
            labels = events.name, 
            label.direction = "up", 
            label.position = 3)
}

# -----------------------------------------------------------------------------
# Function 2: dist.Events()
# Purpose: Distribute intervention events over the system lifetime
# Following tutorial structure exactly
# -----------------------------------------------------------------------------
dist.Events <- function(lifetime, events, start.Date, option.Name) {
  # Step 1: Sort the events by frequency (descending)
  events <- sort(events, decreasing = TRUE)
  
  # Step 2: Create the distribution of the events
  distribution.events <- sapply(events, seq, from = 0, to = lifetime)
  
  # Step 3: Flatten all events into a single list
  all.events <- melt(distribution.events)
  colnames(all.events) <- c("frequency", "event")
  
  # Step 4: Sort the events ascending by year
  all.events <- all.events[order(all.events$frequency), ]
  
  # Step 5: Get the unique sequence of events
  unique.events <- all.events[!duplicated(all.events$frequency), ]
  
  # Step 6: Label year 0 as "DC" (Design/Construction)
  unique.events$event[which(unique.events$frequency == 0)] <- "DC"
  
  # Plot timeline (commented out for batch execution)
  # plot.timeline(unique.events$frequency, unique.events$event, start.Date, option.Name)
  
  return(unique.events)
}

# -----------------------------------------------------------------------------
# Function 3: combine.lifeTimelines()
# Purpose: Combine corridor systems with BUNDLING logic (MAX duration)
# Following tutorial structure - this is the corridor integration function
# -----------------------------------------------------------------------------
# CORRIDOR LOGIC (from tutorial):
# - When multiple systems need work same year = BUNDLE interventions
# - Duration = MAX (longest work duration determines road closure)
# - Goal: Open road ONCE instead of multiple times
# -----------------------------------------------------------------------------
combine.lifeTimelines <- function(product.1, product.2, p1.dur, p2.dur) {
  # Step 1: Initialize result structure
  base <- list(Names = c(), frequency = c(), duration = c())
  
  # Step 2: Combine all intervention years from both systems
  base$frequency <- sort(unique(c(product.1$frequency, product.2$frequency)), 
                         decreasing = FALSE)
  
  # Step 3: Initialize beginning and end
  base$Names[1] <- "DC"
  base$duration[1] <- 0
  base$Names[length(base$frequency)] <- "END"
  base$duration[length(base$frequency)] <- 0
  
  # Step 4: Iterate and bundle interventions
  for(index in 2:(length(base$frequency) - 1)) {
    phase.1 <- product.1$event[which(product.1$frequency == base$frequency[index])]
    phase.2 <- product.2$event[which(product.2$frequency == base$frequency[index])]
    
    # CASE 1: BOTH systems have work = BUNDLE (take maximum duration)
    if(length(phase.1) != 0 && length(phase.2) != 0) {
      base$Names[index] <- paste(phase.1, phase.2, sep=" + ")
      # Use MAX - longest work determines road closure duration
      base$duration[index] <- max(p1.dur[which(names(p1.dur) == phase.1)], 
                                   p2.dur[which(names(p2.dur) == phase.2)])
      
    # CASE 2: Only System 1 has work
    } else if(length(phase.1) != 0 && length(phase.2) == 0) {
      base$Names[index] <- phase.1
      base$duration[index] <- p1.dur[which(names(p1.dur) == phase.1)]
      
    # CASE 3: Only System 2 has work
    } else if (length(phase.1) == 0 && length(phase.2) != 0) {
      base$Names[index] <- phase.2
      base$duration[index] <- p2.dur[which(names(p2.dur) == phase.2)]
      
    # CASE 4: Neither system has work
    } else {
      base$duration[index] <- 0
    }
  }
  
  return(base)
}

# =============================================================================
# SECTION 2.2: PARAMETERS AND DATA LOADING
# =============================================================================

# Set plotting layout
par(mfrow = c(2, 1))

# Define project parameters
start.Date <- "2020-01-01"
lifetime <- 75  # years (extended to capture all system interventions)

# NOTE: Using 75 years to ensure DN200 interventions (PPR=60yr, IEPR=80yr) are captured

# -----------------------------------------------------------------------------
# Load Corridor System Intervention Data from CSV
# -----------------------------------------------------------------------------
# CSV Structure: Name, System, DesignOption, Detail, Event, EventFrequency, 
#                PipeFraction, TotalLifespan, Duration(days)
#
# DATA FILTERING STRATEGY:
# 1. Select ONE design option per system for baseline corridor analysis
# 2. EXCLUDE reactive repairs (Detail = "Reactive repair", "Leak repair", etc.)
#    → Reactive = probabilistic failures, cannot schedule for bundling
# 3. INCLUDE only planned maintenance (Detail = renewals, replacements, rehab)
#    → Planned = scheduled interventions that CAN be coordinated
# 4. Extract: Event names (abbreviations), Frequencies (years), Durations (days)
#
# WHY ONE DESIGN OPTION:
# Corridor analysis focuses on bundling LOGIC and coordination between systems.
# Design exploration (testing material alternatives) handled separately.
# Baseline uses most common/representative materials for each system.
# =============================================================================

cat("Loading corridor system data from CSV...\n\n")

csv.data <- read.csv("SystemInterventions.csv", stringsAsFactors = FALSE)

# -----------------------------------------------------------------------------
# ROAD SYSTEM (Birgit)
# -----------------------------------------------------------------------------
# CSV Pull: Name="Birgit", System="Asphalt road", DesignOption="Hot Mix Asphalt (HMA)"
# Reason: HMA is standard road surface, provides baseline for bundling analysis
# Events Included: ALL (M, MS, SDO, DR) - all are planned maintenance cycles
# Note: Road surface must be excavated/restored for any subsurface utility work
# -----------------------------------------------------------------------------
road.data <- csv.data[csv.data$Name == "Birgit" & 
                      csv.data$System == "Asphalt road" &
                      csv.data$DesignOption == "Hot Mix Asphalt (HMA) pavement", ]

events.Road <- setNames(road.data$EventFrequency, road.data$Event)
events.Road <- c(events.Road, END = lifetime)

duration.Road <- setNames(road.data$Duration..days., road.data$Event)

design.Option.Road <- "Road - Hot Mix Asphalt (HMA)"

cat("Road System (Birgit):\n")
cat("  Design Option: ", design.Option.Road, "\n")
cat("  Events: ", paste(names(events.Road), collapse=", "), "\n")
cat("  Frequencies: ", paste(events.Road, collapse=", "), " years\n")
cat("  Durations: ", paste(duration.Road, collapse=", "), " days\n\n")

# -----------------------------------------------------------------------------
# DN300 SEWER SYSTEM (Yansen)
# -----------------------------------------------------------------------------
# CSV Pull: Name="Yansen", System="DN300", DesignOption="DI/HDPE/PVC/GRP"
# Reason: Generic pipe material option representing sewer main system
# Events EXCLUDED: PI3 (Detail="Reactive repair (RR)")
#   → Reactive repairs are probabilistic failures based on annual Pfa and shock factors
#   → Cannot coordinate unscheduled emergencies with planned maintenance
# Events INCLUDED: PPR3 (Partial renewal), PRP3 (Replacement) - both PLANNED
# Note: Sewer repairs require excavation through road surface
# -----------------------------------------------------------------------------
dn300.data <- csv.data[csv.data$Name == "Yansen" & 
                       csv.data$System == "DN300" &
                       csv.data$Event != "PI3", ]  # Exclude reactive repairs

events.DN300 <- setNames(dn300.data$EventFrequency, dn300.data$Event)
events.DN300 <- c(events.DN300, END = lifetime)

duration.DN300 <- setNames(dn300.data$Duration..days., dn300.data$Event)

design.Option.DN300 <- "DN300 Sewer - DI/HDPE/PVC/GRP (Planned only)"

cat("DN300 Sewer System (Yansen - Planned maintenance only):\n")
cat("  Design Option: ", design.Option.DN300, "\n")
cat("  Events: ", paste(names(events.DN300), collapse=", "), "\n")
cat("  Frequencies: ", paste(events.DN300, collapse=", "), " years\n")
cat("  Durations: ", paste(duration.DN300, collapse=", "), " days\n\n")

# -----------------------------------------------------------------------------
# STORMWATER MANHOLES (Mohammadreza)
# -----------------------------------------------------------------------------
# CSV Pull: Name="Mohammadreza", System="Stormwater Manholes", DesignOption="Reinforced concrete"
# Reason: Standard manhole material for stormwater system
# Events EXCLUDED: MI (Inspection) - does not require road closure (0.3 days, visual only)
#   → Inspection can be performed through manhole access without disrupting traffic
# Events INCLUDED: MCL (Cleaning), MLR (Minor repair), REH (Rehab), RPL (Replacement)
#   → These events require equipment, materials, or excavation requiring road access
# Note: Manholes are access points for subsurface sewer/drainage systems
# -----------------------------------------------------------------------------
manhole.data <- csv.data[csv.data$Name == "Mohammadreza" & 
                         csv.data$System == "Stormwater Manholes" &
                         csv.data$Event != "MI", ]  # Exclude inspections

events.Manholes <- setNames(manhole.data$EventFrequency, manhole.data$Event)
events.Manholes <- c(events.Manholes, END = lifetime)

duration.Manholes <- setNames(manhole.data$Duration..days., manhole.data$Event)

design.Option.Manholes <- "Stormwater Manholes - Reinforced Concrete"

cat("Stormwater Manholes (Mohammadreza):\n")
cat("  Design Option: ", design.Option.Manholes, "\n")
cat("  Events: ", paste(names(events.Manholes), collapse=", "), "\n")
cat("  Frequencies: ", paste(events.Manholes, collapse=", "), " years\n")
cat("  Durations: ", paste(duration.Manholes, collapse=", "), " days\n\n")

# -----------------------------------------------------------------------------
# DN200 WATER PIPE (Alya) - Corridor section only
# -----------------------------------------------------------------------------
# CSV Pull: Name="Alya", System="DN200", DesignOption="Ductile Iron"
# Reason: Same material as water service integration for consistency
# Events EXCLUDED: PLR (Detail="Leak repair (corrosion-related break)")
#   → Leak repairs are reactive responses to failures (30-year frequency)
#   → Unplanned emergencies cannot be bundled with scheduled maintenance
# Events INCLUDED: PPR (Partial replacement), IEPR (Rehabilitation)
#   → Both are planned interventions that can be coordinated with other systems
# Note: Water pipe runs beneath road surface alongside sewer/drainage systems
# Distinction: Corridor section analyzed here, Water Service = tank+pipe availability
# -----------------------------------------------------------------------------
pipe.data <- csv.data[csv.data$Name == "Alya" & 
                      csv.data$System == "DN200" &
                      csv.data$DesignOption == "Ductile Iron" &
                      csv.data$Event != "PLR", ]  # Exclude reactive leak repairs

events.DN200 <- setNames(pipe.data$EventFrequency, pipe.data$Event)
events.DN200 <- c(events.DN200, END = lifetime)

duration.DN200 <- setNames(pipe.data$Duration..days., pipe.data$Event)

design.Option.DN200 <- "DN200 Water Pipe - Ductile Iron (Planned only)"

cat("DN200 Water Pipe (Alya - Corridor Section - Planned maintenance only):\n")
cat("  Design Option: ", design.Option.DN200, "\n")
cat("  Events: ", paste(names(events.DN200), collapse=", "), "\n")
cat("  Frequencies: ", paste(events.DN200, collapse=", "), " years\n")
cat("  Durations: ", paste(duration.DN200, collapse=", "), " days\n\n")

cat("All corridor systems loaded successfully!\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# SECTION 2.3: Generate Timeline
# =============================================================================
cat("Generating timeline distributions for each corridor system...\n\n")

# Set up plot layout for 4 systems (2x2 grid)
par(mfrow = c(2, 2))

# Generate distribution of interventions for Road System
cat("Generating Road System timeline...\n")
maintenance.Road <- dist.Events(lifetime, events.Road, start.Date, design.Option.Road)
plot.timeline(maintenance.Road$frequency, maintenance.Road$event, start.Date, design.Option.Road)

# Generate distribution of interventions for DN300 Sewer
cat("Generating DN300 Sewer timeline...\n")
maintenance.DN300 <- dist.Events(lifetime, events.DN300, start.Date, design.Option.DN300)
plot.timeline(maintenance.DN300$frequency, maintenance.DN300$event, start.Date, design.Option.DN300)

# Generate distribution of interventions for Manholes
cat("Generating Manholes timeline...\n")
maintenance.Manholes <- dist.Events(lifetime, events.Manholes, start.Date, design.Option.Manholes)
plot.timeline(maintenance.Manholes$frequency, maintenance.Manholes$event, start.Date, design.Option.Manholes)

# Generate distribution of interventions for DN200 Pipe
cat("Generating DN200 Pipe timeline...\n")
maintenance.DN200 <- dist.Events(lifetime, events.DN200, start.Date, design.Option.DN200)
plot.timeline(maintenance.DN200$frequency, maintenance.DN200$event, start.Date, design.Option.DN200)

# Reset plot layout
par(mfrow = c(1, 1))

cat("\nTimeline distributions generated successfully!\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# SECTION 2.4: INTERVENITON COMBINATION AND BUNDLING ANALYSIS
# =============================================================================
cat("Combining corridor system timelines to identify bundling opportunities...\n\n")

# STEP 1: Combine Road + DN300 Sewer
# These are the first two systems that share the corridor space
cat("Step 1: Combining Road + DN300 Sewer...\n")
integrated.Road.DN300 <- combine.lifeTimelines(maintenance.Road, maintenance.DN300,
                                                duration.Road, duration.DN300)

# Debug: Show sample of combined timeline
cat("  Sample of combined events (first 10):\n")
sample.df <- data.frame(
  Year = integrated.Road.DN300$frequency[1:min(10, length(integrated.Road.DN300$frequency))],
  Event = integrated.Road.DN300$Names[1:min(10, length(integrated.Road.DN300$Names))],
  Duration = integrated.Road.DN300$duration[1:min(10, length(integrated.Road.DN300$duration))]
)
print(sample.df)

cat("\n  Total Road + DN300 interruption days: ", sum(integrated.Road.DN300$duration), " days\n")
cat("  Number of intervention events: ", length(integrated.Road.DN300$duration), "\n\n")

# STEP 2: Add Manholes to the combined timeline
# Treat the integrated Road+DN300 as "product.1" and Manholes as "product.2"
cat("Step 2: Adding Manholes to Road + DN300...\n")

# Create a compatible structure by renaming 'Names' to 'event' for the combined timeline
integrated.Road.DN300.df <- data.frame(
  frequency = integrated.Road.DN300$frequency,
  event = integrated.Road.DN300$Names
)

# Create duration vector for the integrated Road+DN300 system
integrated.Road.DN300.duration <- setNames(integrated.Road.DN300$duration, 
                                           integrated.Road.DN300$Names)

# Combine with Manholes
integrated.Road.DN300.Manholes <- combine.lifeTimelines(
  product.1 = integrated.Road.DN300.df,
  product.2 = maintenance.Manholes,
  p1.dur = integrated.Road.DN300.duration,
  p2.dur = duration.Manholes
)

cat("  Total Road + DN300 + Manholes interruption days: ", 
    sum(integrated.Road.DN300.Manholes$duration), " days\n\n")

# STEP 3: Add DN200 Water Pipe to complete the corridor integration
cat("Step 3: Adding DN200 Water Pipe to complete corridor integration...\n")

# Create compatible structure for the 3-system combination
integrated.Road.DN300.Manholes.df <- data.frame(
  frequency = integrated.Road.DN300.Manholes$frequency,
  event = integrated.Road.DN300.Manholes$Names
)

# Create duration vector for the integrated Road+DN300+Manholes system
integrated.Road.DN300.Manholes.duration <- setNames(integrated.Road.DN300.Manholes$duration,
                                                     integrated.Road.DN300.Manholes$Names)

# Final combination with DN200
integrated.corridor <- combine.lifeTimelines(
  product.1 = integrated.Road.DN300.Manholes.df,
  product.2 = maintenance.DN200,
  p1.dur = integrated.Road.DN300.Manholes.duration,
  p2.dur = duration.DN200
)

cat("  Total corridor interruption days (all 4 systems): ", 
    sum(integrated.corridor$duration), " days\n\n")

# ============================================================================
# ANALYSIS: Bundling Efficiency
# ============================================================================
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("CORRIDOR INTEGRATION ANALYSIS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Count actual interventions in each system over 60-year lifetime
count.Road <- length(maintenance.Road$frequency[maintenance.Road$frequency > 0 & 
                                                 maintenance.Road$frequency < lifetime])
count.DN300 <- length(maintenance.DN300$frequency[maintenance.DN300$frequency > 0 & 
                                                   maintenance.DN300$frequency < lifetime])
count.Manholes <- length(maintenance.Manholes$frequency[maintenance.Manholes$frequency > 0 & 
                                                         maintenance.Manholes$frequency < lifetime])
count.DN200 <- length(maintenance.DN200$frequency[maintenance.DN200$frequency > 0 & 
                                                   maintenance.DN200$frequency < lifetime])

# Calculate total days if excavating separately (sum all durations)
separate.Road <- sum(maintenance.Road$frequency > 0 & maintenance.Road$frequency < lifetime) * 
                 ifelse(count.Road > 0, sum(duration.Road) / length(duration.Road), 0)
separate.DN300 <- sum(maintenance.DN300$frequency > 0 & maintenance.DN300$frequency < lifetime) *
                  ifelse(count.DN300 > 0, sum(duration.DN300) / length(duration.DN300), 0)
separate.Manholes <- sum(maintenance.Manholes$frequency > 0 & maintenance.Manholes$frequency < lifetime) *
                     ifelse(count.Manholes > 0, sum(duration.Manholes) / length(duration.Manholes), 0)
separate.DN200 <- sum(maintenance.DN200$frequency > 0 & maintenance.DN200$frequency < lifetime) *
                  ifelse(count.DN200 > 0, sum(duration.DN200) / length(duration.DN200), 0)

bundled.total <- sum(integrated.corridor$duration)
unbundled.total <- separate.Road + separate.DN300 + separate.Manholes + separate.DN200

# Calculate service level metrics
total.days <- lifetime * 365  # Total days in analysis period
bundled.closure.pct <- (bundled.total / total.days) * 100
unbundled.closure.pct <- (unbundled.total / total.days) * 100
service.level.bundled <- 100 - bundled.closure.pct
service.level.unbundled <- 100 - unbundled.closure.pct

cat("If systems are maintained INDEPENDENTLY (separate excavations):\n")
cat("  Road system:       ", count.Road, " interventions × avg duration = ~", 
    round(separate.Road, 1), " days\n")
cat("  DN300 Sewer:       ", count.DN300, " interventions × avg duration = ~", 
    round(separate.DN300, 1), " days\n")
cat("  Manholes:          ", count.Manholes, " interventions × avg duration = ~", 
    round(separate.Manholes, 1), " days\n")
cat("  DN200 Pipe:        ", count.DN200, " interventions × avg duration = ~", 
    round(separate.DN200, 1), " days\n")
cat("  -----------------------------------------\n")
cat("  Total (if unbundled): ~", round(unbundled.total, 1), " days\n\n")

cat("With BUNDLED maintenance strategy (MAX duration logic):\n")
cat("  Total road closure days: ", bundled.total, " days\n\n")

cat("ROAD SERVICE LEVEL:\n")
cat("  Analysis period: ", lifetime, " years (", format(total.days, big.mark=","), " days)\n")
cat("  \n")
cat("  If UNBUNDLED:\n")
cat("    Road closure:  ", round(unbundled.total, 1), " days (", 
    round(unbundled.closure.pct, 2), "%)\n")
cat("    Service level: ", round(service.level.unbundled, 2), "% road availability\n")
cat("  \n")
cat("  If BUNDLED:\n")
cat("    Road closure:  ", round(bundled.total, 1), " days (", 
    round(bundled.closure.pct, 2), "%)\n")
cat("    Service level: ", round(service.level.bundled, 2), "% road availability\n")
cat("  \n")
cat("  Bundling improvement: ", round(unbundled.total - bundled.total, 1), 
    " fewer closure days (", round(unbundled.closure.pct - bundled.closure.pct, 2), 
    "% reduction)\n\n")

cat(paste(rep("=", 70), collapse=""))
cat("\n\n")
# =============================================================================
# SECTION 2.5: FIXED SCENARIO COMPARISONS
# =============================================================================
# Explore different maintenance scenarios:
# Scenario 1: Original - each system on independent schedule (bundling when aligned calculated in Section 2.4)
# Scenario 2: 5-year road cycle - ALL utility work deferred to road closures
# Scenario 3: 10-year road cycle - Longer intervals with greater deferrals
# Goal: Compare independent vs forced bundling strategies
# =============================================================================
# Scenario 2: Road-Driven Bundling Strategy (5-year cycle
# =============================================================================

# Define road closure schedule (every 5 years)
road.closure.years <- seq(5, lifetime, by = 5)

# Function to defer utility interventions to nearest road closure
defer.to.road.closure <- function(maintenance.timeline, road.closures) {
  deferred <- data.frame(
    scheduled.year = numeric(),
    actual.year = numeric(),
    event = character(),
    deferral = numeric(),
    stringsAsFactors = FALSE
  )
  
  # Get all scheduled interventions (exclude year 0 and END)
  scheduled <- maintenance.timeline[maintenance.timeline$frequency > 0 & 
                                    maintenance.timeline$frequency < lifetime, ]
  
  # If no interventions, return empty dataframe
  if(nrow(scheduled) == 0) {
    return(deferred)
  }
  
  for(i in 1:nrow(scheduled)) {
    scheduled.year <- scheduled$frequency[i]
    event.name <- scheduled$event[i]
    
    # Find nearest road closure >= scheduled year (don't do work early)
    future.closures <- road.closures[road.closures >= scheduled.year]
    
    if(length(future.closures) > 0) {
      actual.year <- min(future.closures)
    } else {
      # If no future road closure, defer to lifetime
      actual.year <- lifetime
    }
    
    deferred <- rbind(deferred, data.frame(
      scheduled.year = scheduled.year,
      actual.year = actual.year,
      event = event.name,
      deferral = actual.year - scheduled.year,
      stringsAsFactors = FALSE
    ))
  }
  
  return(deferred)
}

# Apply deferral to each utility system
deferred.DN300 <- defer.to.road.closure(maintenance.DN300, road.closure.years)
deferred.Manholes <- defer.to.road.closure(maintenance.Manholes, road.closure.years)
deferred.DN200 <- defer.to.road.closure(maintenance.DN200, road.closure.years)

# Create deferred timelines (use actual years)
create.deferred.timeline <- function(deferred.df) {
  unique.years <- sort(unique(c(0, deferred.df$actual.year, lifetime)))
  timeline <- data.frame(
    frequency = unique.years,
    event = rep("", length(unique.years))
  )
  
  timeline$event[1] <- "DC"
  timeline$event[length(timeline$event)] <- "END"
  
  for(i in 2:(nrow(timeline)-1)) {
    year <- timeline$frequency[i]
    events.this.year <- deferred.df$event[deferred.df$actual.year == year]
    if(length(events.this.year) > 0) {
      timeline$event[i] <- paste(events.this.year, collapse = "+")
    }
  }
  
  return(timeline)
}

maintenance.DN300.Deferred <- create.deferred.timeline(deferred.DN300)
maintenance.Manholes.Deferred <- create.deferred.timeline(deferred.Manholes)
maintenance.DN200.Deferred <- create.deferred.timeline(deferred.DN200)

# Road timeline for 5-year cycle
events.Road.Fixed <- c(M5 = 5, END = lifetime)
duration.Road.Fixed <- c(M5 = 15)
maintenance.Road.Fixed <- dist.Events(lifetime, events.Road.Fixed, start.Date, 
                                      "Road - Fixed 5-year cycle")

# Combine deferred utility schedules with road schedule
# All utilities now happen at road closure years only
integrated.Fixed.Road.DN300 <- combine.lifeTimelines(maintenance.Road.Fixed, 
                                                      maintenance.DN300.Deferred,
                                                      duration.Road.Fixed, duration.DN300)

integrated.Fixed.Road.DN300.df <- data.frame(
  frequency = integrated.Fixed.Road.DN300$frequency,
  event = integrated.Fixed.Road.DN300$Names
)
integrated.Fixed.Road.DN300.duration <- setNames(integrated.Fixed.Road.DN300$duration, 
                                                  integrated.Fixed.Road.DN300$Names)

integrated.Fixed.Road.DN300.Manholes <- combine.lifeTimelines(
  product.1 = integrated.Fixed.Road.DN300.df,
  product.2 = maintenance.Manholes.Deferred,
  p1.dur = integrated.Fixed.Road.DN300.duration,
  p2.dur = duration.Manholes
)

integrated.Fixed.Road.DN300.Manholes.df <- data.frame(
  frequency = integrated.Fixed.Road.DN300.Manholes$frequency,
  event = integrated.Fixed.Road.DN300.Manholes$Names
)
integrated.Fixed.Road.DN300.Manholes.duration <- setNames(
  integrated.Fixed.Road.DN300.Manholes$duration,
  integrated.Fixed.Road.DN300.Manholes$Names
)

integrated.corridor.Fixed <- combine.lifeTimelines(
  product.1 = integrated.Fixed.Road.DN300.Manholes.df,
  product.2 = maintenance.DN200.Deferred,
  p1.dur = integrated.Fixed.Road.DN300.Manholes.duration,
  p2.dur = duration.DN200
)

bundled.total.Fixed <- sum(integrated.corridor.Fixed$duration)
closure.pct.Fixed <- (bundled.total.Fixed / total.days) * 100
service.level.Fixed <- 100 - closure.pct.Fixed

# Calculate deferral metrics
all.deferrals <- rbind(
  data.frame(system = "DN300", deferred.DN300),
  data.frame(system = "Manholes", deferred.Manholes),
  data.frame(system = "DN200", deferred.DN200)
)

# Handle case where no deferrals exist
if(nrow(all.deferrals) > 0) {
  num.total.interventions <- nrow(all.deferrals)
  num.deferred <- nrow(all.deferrals[all.deferrals$deferral > 0, ])
  pct.deferred <- (num.deferred / num.total.interventions) * 100
  
  deferred.only <- all.deferrals[all.deferrals$deferral > 0, ]
  if(nrow(deferred.only) > 0) {
    mean.deferral <- mean(deferred.only$deferral)
    median.deferral <- median(deferred.only$deferral)
    min.deferral <- min(deferred.only$deferral)
    max.deferral <- max(deferred.only$deferral)
    sd.deferral <- sd(deferred.only$deferral)
  } else {
    mean.deferral <- 0
    median.deferral <- 0
    min.deferral <- 0
    max.deferral <- 0
    sd.deferral <- 0
  }
} else {
  num.total.interventions <- 0
  num.deferred <- 0
  pct.deferred <- 0
  mean.deferral <- 0
  median.deferral <- 0
  min.deferral <- 0
  max.deferral <- 0
  sd.deferral <- 0
}

cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("DESIGN SPACE EXPLORATION RESULTS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Scenario 1: Original from CSV - multiple intervention types at different frequencies
# This represents typical road maintenance with varied work types (minor/medium/major/replace)
cat("Scenario 1 - Multiple intervention types:\n")
cat("  M (Minor):    3 years,  5 days\n")
cat("  MS (Medium):  8 years, 10 days\n")
cat("  SDO (Major): 12 years, 15 days\n")
cat("  DR (Replace):30 years, 30 days\n")
cat("  Total closure:  ", round(bundled.total, 1), " days (", 
    round(bundled.closure.pct, 2), "%)\n")
cat("  Service level:  ", round(service.level.bundled, 2), "%\n\n")

# Scenario 2: Road-driven bundling - all utility work deferred to road closures
# Tests perfect bundling by forcing all work to happen during planned road openings
cat("Scenario 2 - Road-driven bundling (5-year cycle):\n")
cat("  Road schedule: every 5 years, 15 days per closure\n")
cat("  Utility work: ONLY during road closures\n")
cat("  Total closure:  ", round(bundled.total.Fixed, 1), " days (", 
    round(closure.pct.Fixed, 2), "%)\n")
cat("  Service level:  ", round(service.level.Fixed, 2), "%\n\n")

cat("  Deferral metrics:\n")
cat("    Interventions deferred: ", num.deferred, " of ", num.total.interventions, 
    " (", round(pct.deferred, 1), "%)\n")
if(num.deferred > 0) {
  cat("    Mean deferral:          ", round(mean.deferral, 1), " years\n")
  cat("    Median deferral:        ", round(median.deferral, 1), " years\n")
  cat("    Range:                  ", min.deferral, " to ", max.deferral, " years\n")
  if(num.deferred > 1) {
    cat("    Std deviation:          ", round(sd.deferral, 2), " years\n")
  }
}
cat("\n")

# -----------------------------------------------------------------------------
# Scenario 3: Road-Driven Bundling Strategy (10-year cycle)
# -----------------------------------------------------------------------------
# Strategy: Road opens every 10 years for maximum-duration maintenance (30 days)
#           ALL utility work ONLY happens when road is already open
#           Tests impact of less frequent road closures on deferral

# Define road closure schedule (every 10 years)
road.closure.years.10 <- seq(10, lifetime, by = 10)

# Apply deferral to each utility system (10-year cycle)
deferred.DN300.10 <- defer.to.road.closure(maintenance.DN300, road.closure.years.10)
deferred.Manholes.10 <- defer.to.road.closure(maintenance.Manholes, road.closure.years.10)
deferred.DN200.10 <- defer.to.road.closure(maintenance.DN200, road.closure.years.10)

# Create deferred timelines
maintenance.DN300.Deferred.10 <- create.deferred.timeline(deferred.DN300.10)
maintenance.Manholes.Deferred.10 <- create.deferred.timeline(deferred.Manholes.10)
maintenance.DN200.Deferred.10 <- create.deferred.timeline(deferred.DN200.10)

# Road timeline for 10-year cycle
events.Road.10yr <- c(M10 = 10, END = lifetime)
duration.Road.10yr <- c(M10 = 30)  # Maximum duration
maintenance.Road.10yr <- dist.Events(lifetime, events.Road.10yr, start.Date, 
                                     "Road - Fixed 10-year cycle")

# Combine deferred utility schedules with 10-year road schedule
integrated.10yr.Road.DN300 <- combine.lifeTimelines(maintenance.Road.10yr, 
                                                     maintenance.DN300.Deferred.10,
                                                     duration.Road.10yr, duration.DN300)

integrated.10yr.Road.DN300.df <- data.frame(
  frequency = integrated.10yr.Road.DN300$frequency,
  event = integrated.10yr.Road.DN300$Names
)
integrated.10yr.Road.DN300.duration <- setNames(integrated.10yr.Road.DN300$duration, 
                                                 integrated.10yr.Road.DN300$Names)

integrated.10yr.Road.DN300.Manholes <- combine.lifeTimelines(
  product.1 = integrated.10yr.Road.DN300.df,
  product.2 = maintenance.Manholes.Deferred.10,
  p1.dur = integrated.10yr.Road.DN300.duration,
  p2.dur = duration.Manholes
)

integrated.10yr.Road.DN300.Manholes.df <- data.frame(
  frequency = integrated.10yr.Road.DN300.Manholes$frequency,
  event = integrated.10yr.Road.DN300.Manholes$Names
)
integrated.10yr.Road.DN300.Manholes.duration <- setNames(
  integrated.10yr.Road.DN300.Manholes$duration,
  integrated.10yr.Road.DN300.Manholes$Names
)

integrated.corridor.10yr <- combine.lifeTimelines(
  product.1 = integrated.10yr.Road.DN300.Manholes.df,
  product.2 = maintenance.DN200.Deferred.10,
  p1.dur = integrated.10yr.Road.DN300.Manholes.duration,
  p2.dur = duration.DN200
)

bundled.total.10yr <- sum(integrated.corridor.10yr$duration)
closure.pct.10yr <- (bundled.total.10yr / total.days) * 100
service.level.10yr <- 100 - closure.pct.10yr

# Calculate deferral metrics for 10-year cycle
all.deferrals.10 <- rbind(
  data.frame(system = "DN300", deferred.DN300.10),
  data.frame(system = "Manholes", deferred.Manholes.10),
  data.frame(system = "DN200", deferred.DN200.10)
)

if(nrow(all.deferrals.10) > 0) {
  num.total.interventions.10 <- nrow(all.deferrals.10)
  num.deferred.10 <- nrow(all.deferrals.10[all.deferrals.10$deferral > 0, ])
  pct.deferred.10 <- (num.deferred.10 / num.total.interventions.10) * 100
  
  deferred.only.10 <- all.deferrals.10[all.deferrals.10$deferral > 0, ]
  if(nrow(deferred.only.10) > 0) {
    mean.deferral.10 <- mean(deferred.only.10$deferral)
    median.deferral.10 <- median(deferred.only.10$deferral)
    min.deferral.10 <- min(deferred.only.10$deferral)
    max.deferral.10 <- max(deferred.only.10$deferral)
    sd.deferral.10 <- sd(deferred.only.10$deferral)
  } else {
    mean.deferral.10 <- 0
    median.deferral.10 <- 0
    min.deferral.10 <- 0
    max.deferral.10 <- 0
    sd.deferral.10 <- 0
  }
} else {
  num.total.interventions.10 <- 0
  num.deferred.10 <- 0
  pct.deferred.10 <- 0
  mean.deferral.10 <- 0
  median.deferral.10 <- 0
  min.deferral.10 <- 0
  max.deferral.10 <- 0
  sd.deferral.10 <- 0
}

# Output Scenario 3 results
cat("Scenario 3 - Road-driven bundling (10-year cycle):\n")
cat("  Road schedule: every 10 years, 30 days per closure\n")
cat("  Utility work: ONLY during road closures\n")
cat("  Total closure:  ", round(bundled.total.10yr, 1), " days (", 
    round(closure.pct.10yr, 2), "%)\n")
cat("  Service level:  ", round(service.level.10yr, 2), "%\n\n")

cat("  Deferral metrics:\n")
cat("    Interventions deferred: ", num.deferred.10, " of ", num.total.interventions.10, 
    " (", round(pct.deferred.10, 1), "%)\n")
if(num.deferred.10 > 0) {
  cat("    Mean deferral:          ", round(mean.deferral.10, 1), " years\n")
  cat("    Median deferral:        ", round(median.deferral.10, 1), " years\n")
  cat("    Range:                  ", min.deferral.10, " to ", max.deferral.10, " years\n")
  if(num.deferred.10 > 1) {
    cat("    Std deviation:          ", round(sd.deferral.10, 2), " years\n")
  }
}
cat("\n")

cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# SECTION 2.5.1: WATER SERVICE INTEGRATION 
# =============================================================================
# DN200 Water Pipe participates in TWO integration types:
# 1. SPATIAL (Corridor): Bundled with Road + DN300 + Manholes (Section 2.4)
# 2. FUNCTIONAL (Water Service): Paired with Water Tank for service availability
#
# This creates an optimization conflict:
# - Corridor bundling: DN200 should align with road work (minimize excavations)
# - Water service: DN200 should AVOID tank downtime (maximize water availability)
#
# Integration Logic Comparison:
# - combine.lifeTimelines() uses MAX duration (bundling saves excavations)
# - combine.waterService() uses ADD duration (simultaneous = critical outage)
# =============================================================================

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("WATER SERVICE INTEGRATION ANALYSIS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# -----------------------------------------------------------------------------
# SECTION 2.5.1.1: Water Tank System Parameters
# -----------------------------------------------------------------------------
# Water Tank (Natalie) - HDPE option
# NOTE: Tank is NOT located in the corridor - maintenance is independent
# However, Tank + DN200 Pipe BOTH needed for water service
# -----------------------------------------------------------------------------

cat("Loading water tank system parameters...\n\n")

# Load water tank data from CSV
tank.data <- csv.data[csv.data$Name == "Natalie" & 
                      csv.data$System == "Water Tank" &
                      csv.data$DesignOption == "HDPE ", ]  # Note trailing space in CSV

events.Tank <- setNames(tank.data$EventFrequency, tank.data$Event)
events.Tank <- c(events.Tank, END = lifetime)

duration.Tank <- setNames(tank.data$Duration..days., tank.data$Event)

design.Option.Tank <- "Water Tank - HDPE"

cat("Water Tank System (Natalie):\n")
cat("  Design Option: ", design.Option.Tank, "\n")
cat("  Events: ", paste(names(events.Tank), collapse=", "), "\n")
cat("  Frequencies: ", paste(events.Tank, collapse=", "), " years\n")
cat("  Durations: ", paste(duration.Tank, collapse=", "), " days\n")
cat("  Location: NOT in corridor (independent facility)\n\n")

# Generate tank maintenance timeline
cat("Generating water tank maintenance schedule...\n")
maintenance.Tank <- dist.Events(lifetime, events.Tank, start.Date, design.Option.Tank)

cat("Tank maintenance events:\n")
print(maintenance.Tank)
cat("\n")

# -----------------------------------------------------------------------------
# SECTION 2.5.1.2: Water Service Combination Function
# -----------------------------------------------------------------------------
# Purpose: Combine water service components using SERVICE AVAILABILITY logic
# KEY DIFFERENCE from corridor: ADD durations when both systems down
# -----------------------------------------------------------------------------

combine.waterService <- function(product.1, product.2, p1.dur, p2.dur) {
  # WATER SERVICE LOGIC:
  # - When both tank AND pipe are down = NO WATER SERVICE
  # - Duration = SUM (tank + pipe durations) = total service outage
  # - This is OPPOSITE of corridor logic where MAX() is used
  
  # Step 1: Initialize result structure
  base <- list(Names = c(), frequency = c(), duration = c(), 
               critical_outage = c())  # Flag for simultaneous downtime
  
  # Step 2: Combine all intervention years from both systems
  base$frequency <- sort(unique(c(product.1$frequency, product.2$frequency)), 
                         decreasing = FALSE)
  
  # Step 3: Initialize beginning and end
  base$Names[1] <- "DC"
  base$duration[1] <- 0
  base$critical_outage[1] <- FALSE
  base$Names[length(base$frequency)] <- "END"
  base$duration[length(base$frequency)] <- 0
  base$critical_outage[length(base$frequency)] <- FALSE
  
  # Step 4: Iterate and determine service availability impact
  for(index in 2:(length(base$frequency) - 1)) {
    phase.1 <- product.1$event[which(product.1$frequency == base$frequency[index])]
    phase.2 <- product.2$event[which(product.2$frequency == base$frequency[index])]
    
    # CASE 1: BOTH down simultaneously = CRITICAL OUTAGE (NO WATER!)
    if(length(phase.1) != 0 && length(phase.2) != 0) {
      base$Names[index] <- paste(phase.1, phase.2, sep=" + ")
      
      # Find durations with safety check
      dur1.idx <- which(names(p1.dur) == phase.1)
      dur2.idx <- which(names(p2.dur) == phase.2)
      
      if(length(dur1.idx) > 0 && length(dur2.idx) > 0) {
        base$duration[index] <- p1.dur[dur1.idx] + p2.dur[dur2.idx]  # ADD durations!
      } else {
        base$duration[index] <- 0
      }
      base$critical_outage[index] <- TRUE  # Flag as critical
      
    # CASE 2: Only Tank down (pipe still provides flow)
    } else if(length(phase.1) != 0 && length(phase.2) == 0) {
      base$Names[index] <- phase.1
      dur1.idx <- which(names(p1.dur) == phase.1)
      if(length(dur1.idx) > 0) {
        base$duration[index] <- p1.dur[dur1.idx]
      } else {
        base$duration[index] <- 0
      }
      base$critical_outage[index] <- FALSE
      
    # CASE 3: Only Pipe down (tank operational but can't deliver)
    } else if (length(phase.1) == 0 && length(phase.2) != 0) {
      base$Names[index] <- phase.2
      dur2.idx <- which(names(p2.dur) == phase.2)
      if(length(dur2.idx) > 0) {
        base$duration[index] <- p2.dur[dur2.idx]
      } else {
        base$duration[index] <- 0
      }
      base$critical_outage[index] <- FALSE
      
    # CASE 4: Neither down
    } else {
      base$duration[index] <- 0
      base$critical_outage[index] <- FALSE
    }
  }
  
  return(base)
}

cat("Water service combination function defined successfully!\n")
cat("  Logic: ADD durations when both systems down (critical outage)\n")
cat("  Differs from corridor bundling which uses MAX duration\n\n")

# -----------------------------------------------------------------------------
# SECTION 2.5.1.3: Baseline Water Service Analysis
# -----------------------------------------------------------------------------
# Calculate water service availability using current DN200 schedule from Section 2.2
# This establishes baseline before optimization
# -----------------------------------------------------------------------------

cat("Calculating baseline water service availability...\n\n")

# Use DN200 schedule from Section 2.2 (independent maintenance)
water.service.baseline <- combine.waterService(maintenance.Tank, maintenance.DN200, 
                                                duration.Tank, duration.DN200)

# Convert to dataframe for analysis
water.service.df <- as.data.frame(water.service.baseline)

# Calculate metrics
total.water.downtime <- sum(water.service.df$duration)
critical.outages <- water.service.df[water.service.df$critical_outage == TRUE, ]
critical.downtime <- sum(critical.outages$duration)

# Service availability percentage
water.service.availability <- ((total.days - critical.downtime) / total.days) * 100

cat("BASELINE WATER SERVICE METRICS:\n")
cat("  Analysis period: ", lifetime, " years (", format(total.days, big.mark=","), " days)\n")
cat("  Total maintenance downtime: ", total.water.downtime, " days\n")
cat("  CRITICAL outages (both systems down): ", critical.downtime, " days\n")
cat("  Water service availability: ", round(water.service.availability, 2), "%\n\n")

if(nrow(critical.outages) > 0) {
  cat("CRITICAL OUTAGE EVENTS (Tank + Pipe both down):\n")
  for(i in 1:nrow(critical.outages)) {
    cat("  Year ", critical.outages$frequency[i], ": ", critical.outages$Names[i], 
        " (", critical.outages$duration[i], " days NO WATER)\n", sep="")
  }
  cat("\n")
  cat("DESIGN IMPLICATION:\n")
  cat("  These events require either:\n")
  cat("    1. Redundancy (second tank or alternate supply)\n")
  cat("    2. Schedule coordination (optimize DN200 timing)\n\n")
} else {
  cat("No critical outages - Tank and DN200 maintenance never overlap\n")
  cat("Current schedule provides excellent water service reliability!\n\n")
}

cat("DN200 DUAL ROLE CONFLICT:\n")
cat("  Corridor perspective: DN200 should bundle with road work (minimize excavations)\n")
cat("  Water service perspective: DN200 should avoid tank downtime (maximize availability)\n")
cat("  → MOO will find optimal balance between these competing objectives\n\n")

cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# SECTION 2.6: GRID-BASED DESIGN SPACE EXPLORATION (Subset Analysis)
# =============================================================================
# Author: Birgit
# This section imports the grid-based approach from Project3LCA_Birgit.R using
# ranges of interventions.
# Only Pavement (Road) and Manhole event frequencies are explored.
# This is a SUBSET of the full corridor integration and does NOT represent all systems.
# Limitations:
#   - Only two systems (Road and Manhole) are included
#   - DN300 and DN200 pipes are excluded
#   - Bundling logic is pairwise, not progressive
#   - Computationally manageable, but not comprehensive
#   - Service level and disruption results may be unrealistic (see comments)
# Methodology: review the ranges of interventions and compare which combination
# of ranges is optimized
# =============================================================================

# Define grid parameters (as in Project3LCA_Birgit.R)
n.grid <- 3
cat("\n============================================================\n")
cat("GRID-BASED DESIGN SPACE EXPLORATION (Subset: Road + Manhole)\n")
cat("============================================================\n\n")

# BIRGIT - Asphalt Highway/Pavement (pulled from CSV)
# Events: M=Maintenance, MS=Medium Service, SDO=Surface Dressing, DR=Deep Repair
pavement.data <- csv.data[csv.data$Name == "Birgit" & 
                          csv.data$System == "Asphalt road" &
                          csv.data$DesignOption == "Hot Mix Asphalt (HMA) pavement", ]

events.Pavement <- setNames(pavement.data$EventFrequency, pavement.data$Event)
events.Pavement <- c(events.Pavement, END = lifetime)

duration.Pavement <- setNames(pavement.data$Duration..days., pavement.data$Event)

# MOHAMMADREZA - Stormwater Manholes (pulled from CSV)
# Events EXCLUDED: MI (Inspection) - does not require road closure (0.3 days, visual only)
# Events INCLUDED: MCL=Cleaning, MLR=Minor Repair, REH=Rehabilitation, RPL=Replacement
manhole.grid.data <- csv.data[csv.data$Name == "Mohammadreza" & 
                              csv.data$System == "Stormwater Manholes" &
                              csv.data$Event != "MI", ]  # Exclude inspections

events.Manhole <- setNames(manhole.grid.data$EventFrequency, manhole.grid.data$Event)
events.Manhole <- c(events.Manhole, END = lifetime)

duration.Manhole <- setNames(manhole.grid.data$Duration..days., manhole.grid.data$Event)

# ALYA - DN200 Water Pipes (pulled from CSV)
# Events: PLR=Leak Repair (excluded-reactive), PPR=Partial Replacement, IEPR=Rehabilitation
dn200.grid.data <- csv.data[csv.data$Name == "Alya" & 
                            csv.data$System == "DN200" &
                            csv.data$DesignOption == "Ductile Iron" &
                            csv.data$Event != "PLR", ]  # Exclude reactive leak repairs

events.DN200 <- setNames(dn200.grid.data$EventFrequency, dn200.grid.data$Event)
events.DN200 <- c(events.DN200, END = lifetime)

duration.DN200 <- setNames(dn200.grid.data$Duration..days., dn200.grid.data$Event)

# YANSEN - DN300 Pipes (pulled from CSV)
# Events: PI3=Reactive Repair (excluded), PPR3=Partial Renewal, PRP3=Replacement
dn300.grid.data <- csv.data[csv.data$Name == "Yansen" & 
                            csv.data$System == "DN300" &
                            csv.data$Event != "PI3", ]  # Exclude reactive repairs

events.DN300 <- setNames(dn300.grid.data$EventFrequency, dn300.grid.data$Event)
events.DN300 <- c(events.DN300, END = lifetime)

duration.DN300 <- setNames(dn300.grid.data$Duration..days., dn300.grid.data$Event)

# NATALIE - Water Tank (pulled from CSV)
# Events: CL=Chemical Cleaning, TLR=Leak Patch, TFR=Tank Replacement
watertank.grid.data <- csv.data[csv.data$Name == "Natalie" & 
                                csv.data$System == "Water Tank" &
                                csv.data$DesignOption == "HDPE ", ]  # HDPE option (note trailing space in CSV)

events.WaterTank <- setNames(watertank.grid.data$EventFrequency, watertank.grid.data$Event)
events.WaterTank <- c(events.WaterTank, END = lifetime)

duration.WaterTank <- setNames(watertank.grid.data$Duration..days., watertank.grid.data$Event)

design.Options <- list(
  pavement = "Hot Mix Asphalt Pavement",
  manhole = "RC Stormwater Manholes",
  dn200 = "DN200 Drainage Pipes",
  dn300 = "DN300 Water Main",
  watertank = "HDPE Water Tank"
)
# Generate maintenance schedules
maint.Pavement <- dist.Events(lifetime, events.Pavement, start.Date, design.Options$pavement)
maint.Manhole <- dist.Events(lifetime, events.Manhole, start.Date, design.Options$manhole)
maint.DN200 <- dist.Events(lifetime, events.DN200, start.Date, design.Options$dn200)
maint.DN300 <- dist.Events(lifetime, events.DN300, start.Date, design.Options$dn300)
maint.WaterTank <- dist.Events(lifetime, events.WaterTank, start.Date, design.Options$watertank)

# Integration 1: Pavement + Manhole (main interaction)
cat("Integrating Pavement and Stormwater Manholes...\n")
integrated.PaveMH <- combine.lifeTimelines(maint.Pavement, maint.Manhole, 
                                           duration.Pavement, duration.Manhole)
total.dur.1 <- sum(integrated.PaveMH$duration)
cat("Total interruption duration (Pavement + Manhole):", total.dur.1, "days\n\n")

# Durations - updated with full pathways to match the grid. 
  dur.pave <- c(M = 2, MS = 3, SDO = 7, DR = 21)
  dur.manh <- c(I = 0.3, CL = 2, MR = 1, REH = 3, RPL = 5)

events.grid.road <- expand.grid(
  M = sample(seq(3, 8, by = 1), n.grid),
  MS = sample(seq(6, 12, by = 1), n.grid),
  SDO = sample(seq(10, 20, by = 1), n.grid),
  DR = sample(seq(25, 35, by = 1), n.grid)
)

events.grid.manhole <- expand.grid(
  I = sample(seq(3, 8, by = 1), n.grid),
  CL = sample(seq(4, 10, by = 1), n.grid),
  MR = sample(seq(12, 20, by = 1), n.grid),
  REH = sample(seq(30, 50, by = 1), n.grid),
  RPL = sample(seq(60, 75, by = 1), n.grid)
)

cat("Exploring ", nrow(events.grid.road) * nrow(events.grid.manhole), " design alternatives...\n")

design.explore <- function(events1, events2, dur1, dur2) {
  results <- c()
  for(i in 1:nrow(events1)) {
    ev1 <- unlist(events1[i, ])
    dist.1 <- dist.Events(lifetime, ev1, start.Date, "Option1")
    for(j in 1:nrow(events2)) {
      ev2 <- unlist(events2[j, ])
      dist.2 <- dist.Events(lifetime, ev2, start.Date, "Option2")
      combined <- combine.lifeTimelines(dist.1, dist.2, dur1, dur2)
      total.dur <- sum(combined$duration)
      min.dist <- min(abs(
        combined$frequency[1:(length(combined$frequency) - 1)] -
          combined$frequency[2:length(combined$frequency)]
      ))
      results <- rbind(results, c(ev1, ev2, total.dur, min.dist))
    }
  }
  return(as.data.frame(results))
}

response.space <- design.explore(events.grid.road, events.grid.manhole,
                                 dur.pave, dur.manh)

colnames(response.space) <- c(names(events.grid.road), names(events.grid.manhole),
                              "dur", "dist.inter")

# Load rPref for Pareto optimization
library(rPref)

# Define preference (minimize duration, maximize interval)
p <- low(dur) * high(dist.inter)

# Find best options
sky <- psel(response.space, p)
cat("\nBest maintenance strategy (subset):\n")
print(sky)

# Get ranked alternatives
pareto2 <- psel(response.space, p, top = nrow(response.space))

# Visualize
cat("\nGenerating Pareto frontier visualization (subset)...\n")
library(ggplot2)
plot1 <- ggplot(response.space, aes(x = dur, y = dist.inter)) + 
  geom_point(shape = 21, alpha = 0.5) +
  geom_point(data = pareto2, size = 3, aes(color = factor(pareto2$.level))) +
  labs(title = "Maintenance Strategy Trade-offs (Subset)",
       x = "Total Interruption Duration (days)",
       y = "Distance Between Interventions (years)",
       color = "Pareto Level") +
  theme_minimal()

print(plot1)

# Comment on limitations and output
cat("\nGrid based design space exploration complete!\n\n")


# =============================================================================
# SECTION 2.7: ROAD SERVICE LEVEL OPTIMIZATION (Pareto Analysis)
# =============================================================================
# Author: Natalie Lahutsky + Copilot
# This section explores the design space for corridor maintenance by varying the 
# frequency and duration of road closures. Unlike the grid-based approach (see above), 
# which examines system-specific intervention ranges (e.g., maintenance intervals for 
# pavement and manholes), this corridor approach focuses on the overall strategy 
# for coordinating all systems by adjusting:
#   - road closure frequency (how often the corridor is closed)
#   - road closure duration (how long each closure lasts)
# Each scenario represents a different combination of these two parameters, 
# and all utility work is deferred to these planned closures. This enables direct 
# analysis of trade-offs between disruption, service level, and maintenance deferral 
# for the entire corridor, rather than for individual systems.
# Methodology: expand.grid() → evaluate → psel() → visualize
# =============================================================================

cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("ROAD SERVICE LEVEL DESIGN SPACE EXPLORATION\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

cat("Generating design parameter space...\n")

# Load rPref package for Pareto optimization
library(rPref)

# -----------------------------------------------------------------------------
# Define parameter ranges for exploration
# -----------------------------------------------------------------------------
# Road closure frequency: 3-15 years (smaller = more frequent closures)
# Road closure duration: 5-30 days (larger = longer each closure)
# Validation: this incorporates real life possibilities against the 
# SystemInterventions.csv
# -----------------------------------------------------------------------------

# Create grid of parameter combinations
n.samples <- 50  # Number of samples per parameter (50x50 = 2500 combinations)

set.seed(42)  # For reproducibility
param.grid <- expand.grid(
  road.freq = seq(3, 15, length.out = n.samples), #3 to 15 with steps of 12/50
  road.dur = seq(5, 30, length.out = n.samples) #5 to 30 with steps of 25/50
)

cat("  Parameter ranges:\n")
cat("    Road closure frequency: 3-15 years\n")
cat("    Road closure duration:  5-30 days\n")
cat("  Total combinations:    ", nrow(param.grid), "\n\n")

# -----------------------------------------------------------------------------
# Function: evaluate.bundling.scenario()
# Purpose: Evaluate performance metrics for a single road-driven bundling scenario
# Validation: use the same logic as combine.lifeTimelines() 
# Why it's appropriate: it allows deferals of mainteannce to be taken into account. 
# Limitations: this does not use a range of intervention as used in the
# Grid-based appraoch, but instead creates information on deferred maintenance. 
# -----------------------------------------------------------------------------
evaluate.bundling.scenario <- function(road.freq, road.dur) {
  # Wrap in tryCatch to handle edge cases
  # tryCatch returns NA for failed scenarios which are then filtered out
  tryCatch({
    # Create road closure schedule
    closure.years <- seq(road.freq, lifetime, by = road.freq)
    
    # Apply deferral to utility systems
    def.DN300 <- defer.to.road.closure(maintenance.DN300, closure.years)
    def.Manholes <- defer.to.road.closure(maintenance.Manholes, closure.years)
    def.DN200 <- defer.to.road.closure(maintenance.DN200, closure.years)
  
  # Create deferred timelines
  maint.DN300.def <- create.deferred.timeline(def.DN300)
  maint.Manholes.def <- create.deferred.timeline(def.Manholes)
  maint.DN200.def <- create.deferred.timeline(def.DN200)
  
  # Road timeline for this scenario
  events.Road.scenario <- c(M = road.freq, END = lifetime)
  duration.Road.scenario <- c(M = road.dur)
  maint.Road.scenario <- dist.Events(lifetime, events.Road.scenario, start.Date, 
                                     "Road - Scenario")
  
  # Combine systems progressively
  int.Road.DN300 <- combine.lifeTimelines(maint.Road.scenario, maint.DN300.def,
                                          duration.Road.scenario, duration.DN300)
  
  int.Road.DN300.df <- data.frame(frequency = int.Road.DN300$frequency,
                                   event = int.Road.DN300$Names)
  int.Road.DN300.dur <- setNames(int.Road.DN300$duration, int.Road.DN300$Names)
  
  int.Road.DN300.Manholes <- combine.lifeTimelines(
    product.1 = int.Road.DN300.df,
    product.2 = maint.Manholes.def,
    p1.dur = int.Road.DN300.dur,
    p2.dur = duration.Manholes
  )
  
  int.Road.DN300.Manholes.df <- data.frame(
    frequency = int.Road.DN300.Manholes$frequency,
    event = int.Road.DN300.Manholes$Names
  )
  int.Road.DN300.Manholes.dur <- setNames(int.Road.DN300.Manholes$duration,
                                           int.Road.DN300.Manholes$Names)
  
  int.corridor.scenario <- combine.lifeTimelines(
    product.1 = int.Road.DN300.Manholes.df,
    product.2 = maint.DN200.def,
    p1.dur = int.Road.DN300.Manholes.dur,
    p2.dur = duration.DN200
  )
  
  # Calculate performance metrics
  total.closure.days <- sum(int.corridor.scenario$duration)
  closure.pct <- (total.closure.days / total.days) * 100
  service.level <- 100 - closure.pct
  
  # Deferral metrics
  all.def <- rbind(
    data.frame(system = "DN300", def.DN300),
    data.frame(system = "Manholes", def.Manholes),
    data.frame(system = "DN200", def.DN200)
  )
  
  if(nrow(all.def) > 0) {
    n.total <- nrow(all.def)
    n.deferred <- nrow(all.def[all.def$deferral > 0, ])
    pct.def <- (n.deferred / n.total) * 100
    
    def.only <- all.def[all.def$deferral > 0, ]
    if(nrow(def.only) > 0) {
      mean.def <- mean(def.only$deferral)
      median.def <- median(def.only$deferral)
      max.def <- max(def.only$deferral)
    } else {
      mean.def <- 0
      median.def <- 0
      max.def <- 0
    }
  } else {
    n.total <- 0
    n.deferred <- 0
    pct.def <- 0
    mean.def <- 0
    median.def <- 0
    max.def <- 0
  }
  
  # Return all metrics
  return(data.frame(
    road.freq = road.freq,         # Frequency of planned road closures (years)
    road.dur = road.dur,           # Duration of each road closure (days)
    total.closure = total.closure.days, # Total days road is closed over the analysis period
    service.level = service.level, # Percentage of time the road is available (not closed)
    pct.deferred = pct.def,        # Percent of utility interventions deferred to next closure
    mean.deferral = mean.def,      # Average years interventions are deferred
    median.deferral = median.def,  # Median years interventions are deferred
    max.deferral = max.def         # Maximum years any intervention is deferred
  ))
  }, error = function(e) {
    # Return NA values if evaluation fails
    return(data.frame(
      road.freq = road.freq,
      road.dur = road.dur,
      total.closure = NA,
      service.level = NA,
      pct.deferred = NA,
      mean.deferral = NA,
      median.deferral = NA,
      max.deferral = NA
    ))
  })
}

# -----------------------------------------------------------------------------
# Evaluate all parameter combinations
# -----------------------------------------------------------------------------
cat("Evaluating all parameter combinations...\n")
cat("  This may take a few minutes for ", nrow(param.grid), " scenarios\n\n")

# Suppress warnings during batch evaluation
results.list <- suppressWarnings(
  lapply(1:nrow(param.grid), function(i) {
    if(i %% 500 == 0) cat("  Progress: ", i, " / ", nrow(param.grid), "\n")
    evaluate.bundling.scenario(param.grid$road.freq[i], param.grid$road.dur[i])
  })
)

response.space <- do.call(rbind, results.list)

# Remove any failed evaluations (NA values)
n.failed <- sum(is.na(response.space$total.closure))
if(n.failed > 0) {
  cat("  Warning: ", n.failed, " scenarios failed evaluation (removed)\n")
  response.space <- response.space[!is.na(response.space$total.closure), ]
}

cat("Evaluation complete!\n")
cat("  Scenarios evaluated: ", nrow(response.space), "\n\n")

# -----------------------------------------------------------------------------
# Pareto optimization: Find optimal trade-offs
# -----------------------------------------------------------------------------
cat("=== PARETO OPTIMIZATION ===\n\n")

# Define preference: Minimize multiple objectives
# Tutorial pattern: use low() for minimization, high() for maximization
# 
# Objectives to MINIMIZE:
#   1. Total closure days (minimize disruption)
#   2. % interventions deferred (minimize delays to utility maintenance)
#   3. Mean deferral time (minimize how long maintenance is delayed)
#
# Alternative: Could maximize service level (inverse of closure)
# Using closure days directly for clearer interpretation

cat("Optimization objectives:\n")
cat("  1. MINIMIZE total closure days (road availability)\n")
cat("  2. MINIMIZE % interventions deferred (utility maintenance flexibility)\n")
cat("  3. MINIMIZE mean deferral time (avoid long delays)\n\n")

# Three-objective Pareto optimization
p.multi <- low(total.closure) * low(pct.deferred) * low(mean.deferral)

# Find Pareto optimal solutions
pareto.optimal <- psel(response.space, p.multi)
cat("Pareto optimal solutions found: ", nrow(pareto.optimal), "\n\n")

# Rank all solutions by Pareto level
pareto.ranked <- psel(response.space, p.multi, top = nrow(response.space))
response.space$.level <- pareto.ranked$.level

cat("Pareto frontier summary:\n")
cat("  Total scenarios:       ", nrow(response.space), "\n")
cat("  Pareto optimal (level 1): ", nrow(pareto.optimal), "\n")
cat("  Number of Pareto levels: ", max(response.space$.level), "\n\n")

# Display top 10 solutions
cat("=== TOP 10 PARETO OPTIMAL SOLUTIONS ===\n")
top.solutions <- pareto.optimal %>%
  arrange(total.closure, pct.deferred, mean.deferral) %>%
  head(10) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))
print(top.solutions)

cat("\n")

# Test edge cases for validation purposes.
# Test the min and max road closure frequency and duration
cat("Test with Edge values for Validation purposes\n\n")
edge_tests <- data.frame(
  road.freq = c(3, 3, 15, 15),
  road.dur = c(5, 30, 5, 30)
)

edge_results <- do.call(rbind, apply(edge_tests, 1, function(row) {
  evaluate.bundling.scenario(as.numeric(row['road.freq']), as.numeric(row['road.dur']))
}))

print(edge_results)
# -----------------------------------------------------------------------------
# Visualizations
# -----------------------------------------------------------------------------
cat("Generating Pareto frontier visualizations...\n\n")

# The following visualizations are not necessary for the tutorial and can be omitted.
# # Plot 1: Total closure vs % deferred (colored by Pareto level)
# p1 <- ggplot(response.space, aes(x = total.closure, y = pct.deferred)) +
#   geom_point(aes(color = factor(.level)), alpha = 0.6, size = 2) +
#   geom_point(data = pareto.optimal, color = "red", size = 3, shape = 17) +
#   labs(title = "Pareto Frontier: Closure Days vs Deferral Rate",
#        subtitle = "Red triangles = Pareto optimal solutions",
#        x = "Total Closure Days",
#        y = "% Interventions Deferred",
#        color = "Pareto Level") +
#   theme_minimal() +
#   theme(legend.position = "right")
# print(p1)
#
# # Plot 2: Service level vs mean deferral
# p2 <- ggplot(response.space, aes(x = service.level, y = mean.deferral)) +
#   geom_point(aes(color = factor(.level)), alpha = 0.6, size = 2) +
#   geom_point(data = pareto.optimal, color = "red", size = 3, shape = 17) +
#   labs(title = "Trade-off: Service Level vs Maintenance Delay",
#        subtitle = "Red triangles = Pareto optimal solutions",
#        x = "Service Level (%)",
#        y = "Mean Deferral Time (years)",
#        color = "Pareto Level") +
#   theme_minimal() +
#   theme(legend.position = "right")
# print(p2)

# Plot 3: 3D scatter showing parameter space (road freq vs duration)
p3 <- ggplot(response.space, aes(x = road.freq, y = road.dur)) +
  geom_point(aes(color = total.closure), alpha = 0.6, size = 2) +
  geom_point(data = pareto.optimal, color = "red", size = 3, shape = 17) +
  labs(title = "Parameter Space: Road Closure Strategy",
       subtitle = "Red triangles = Pareto optimal solutions",
       x = "Road Closure Frequency (years)",
       y = "Road Closure Duration (days)",
       color = "Total Closure\n(days)") +
  scale_color_gradient(low = "green", high = "red") +
  theme_minimal()

print(p3)

# The following plot is commented out for clarity and is not necessary for the tutorial.
# # Plot 4: Trade-off between competing objectives
# p4 <- ggplot(response.space, aes(x = pct.deferred, y = mean.deferral)) +
#   geom_point(aes(color = total.closure), alpha = 0.6, size = 2) +
#   geom_point(data = pareto.optimal, color = "red", size = 3, shape = 17) +
#   labs(title = "Deferral Trade-offs",
#        subtitle = "Red triangles = Pareto optimal solutions",
#        x = "% Interventions Deferred",
#        y = "Mean Deferral Time (years)",
#        color = "Total Closure\n(days)") +
#   scale_color_gradient(low = "green", high = "red") +
#   theme_minimal()
#
# print(p4)

# -----------------------------------------------------------------------------
# Tutorial-style Pareto frontier visualization with plot_front()
# Following tutorial structure exactly
# -----------------------------------------------------------------------------

# Function to show Pareto frontier (following tutorial structure)
show_front <- function(pref) {
  plot(response.space$total.closure, response.space$mean.deferral,
       xlab = "Total Closure Days",
       ylab = "Mean Deferral Time (years)",
       main = "Pareto Frontier Analysis")
  sky <- psel(response.space, pref)
  plot_front(response.space, pref, col = rgb(0, 0, 1))
  points(sky$total.closure, sky$mean.deferral, lwd = 3)
}

# Define preference following tutorial pattern
# Tutorial: p <- high(dur) * low(dist.inter)
# Corridor: minimize total closure, minimize mean deferral
p <- low(total.closure) * low(mean.deferral)


show_front(p)

#Alternative preference: prioritize service level over deferrals
p2 <- high(service.level) * low(pct.deferred)
show_front(p2)

# Close PDF device to save all plots
dev.off()
cat("\nAll plots saved to: Corridor_Analysis_Plots.pdf\n")

cat("\nRoad service level design space exploration complete!\n\n")

# =============================================================================
# =============================================================================
# END OF TASK 2: MAINTENANCE PLANNING
# =============================================================================
# =============================================================================


# =============================================================================
# =============================================================================
# TASK 3: LIFE CYCLE ASSESSMENT (LCA)
# =============================================================================
# =============================================================================
#
# LCA IMPLEMENTATION SUMMARY:
# Follows tutorial pattern (LCA.bridge): count interventions → multiply by 
# material quantities → join with LCI data → calculate impacts → aggregate.
#
# FROM BIRGIT (Project3LCA_Birgit.R):
#   - LCA.system() function structure with system.params approach
#   - Environmental cost monetization (Energy.costs, CO2.unitcost, etc.)
#   - Integration across multiple systems with final aggregation
#   - Material usage factors for road interventions (M=30%, MS=50%, etc.)
#
# FROM YANSEN (Combined_Real_Life_Case.R):
#   - DN300 pipe geometry functions with material-specific wall thickness
#   - Trench reinstatement calculations (asphalt + granular backfill)
#   - comp_rows() pattern: quantities × LCI factors = impacts
#   - Density-based mass conversions for pipe materials
#
# CHANGES/ADAPTATIONS:
#   - Added intervention counting from dist.Events (tutorial requirement)
#   - Uses corridor-specific timelines (maintenance.Road not maint.Pavement)
#   - Simplified DN200 to pipe volume only (removed trench to avoid missing LCI)
#   - Removed water tank system (not in corridor analysis)
#   - Changed from system.params lists to individual geometry variables
#   - Added detailed console output for intervention/material tracking
#   - Cost included in LCA impacts (from LCI.materials cost column)
#
# KNOWN LIMITATIONS:
#   - DN300 has detailed geometry (pipe+trench), DN200 simplified (pipe only)
#   - Manhole geometry is count-based, no volume calculation
#   - Material usage factors are assumptions (M=30%, MLR=10%, etc.)
#   - LCA uses INDIVIDUAL timelines not bundled (materials unchanged by bundling)
# =============================================================================

# =============================================================================
# SECTION 3.1: GEOMETRY DEFINITIONS
# =============================================================================
# Approach: define dimensions for material quantity calculations
# Functional unit: 100m corridor section
# =============================================================================

# --- Road System (Birgit) ---
# Asphalt road surface over 100m corridor
road.length <- 100  # m (functional unit)
road.width <- 3.5   # m (standard lane width)
asphalt.thickness <- 0.12  # m (12 cm asphalt layer)

# Material volumes (m³)
road.asphalt.vol <- road.length * road.width * asphalt.thickness

cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("GEOMETRY DEFINITIONS FOR LCA\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")
cat("Road Geometry:\n")
cat("  Asphalt volume: ", round(road.asphalt.vol, 2), " m³\n\n")

# --- DN300 Sewer System (Yansen) ---
# Following Combined_Real_Life_Case.R geometry functions
DN300 <- 0.30  # m (nominal diameter)
DN300.length <- 100  # m (functional unit)
DN300.od <- DN300  # outer diameter

# Pipe geometry function (adapted from Combined_Real_Life)
DN300.pipe.vol <- function(material) {
  if (material == "DI") {
    t <- 0.010  # wall thickness for DI
    id <- DN300.od - 2*t
  } else if (material == "HDPE") {
    sdr <- 17; t <- DN300.od/sdr; id <- DN300.od - 2*t
  } else if (material == "PVC") {
    sdr <- 21; t <- DN300.od/sdr; id <- DN300.od - 2*t
  } else if (material == "GRP") {
    t <- 0.008; id <- DN300.od - 2*t
  } else return(0)
  
  cs <- pi * ((DN300.od/2)^2 - (id/2)^2)  # cross-sectional area
  return(cs * DN300.length)
}

# Trench reinstatement (excavation required for any pipe work)
DN300.trench.width <- 0.80  # m
DN300.cover <- 1.00  # m (depth to top of pipe)
DN300.backfill.height <- DN300.cover + DN300/2 + 0.20  # m
DN300.asphalt.tk <- 0.10  # m (road surface restoration)

DN300.asphalt.vol <- DN300.length * DN300.trench.width * DN300.asphalt.tk
DN300.granular.vol <- DN300.length * DN300.trench.width * DN300.backfill.height

cat("DN300 Sewer Geometry:\n")
cat("  Pipe volume (DI): ", round(DN300.pipe.vol("DI"), 4), " m³\n")
cat("  Asphalt reinstatement: ", round(DN300.asphalt.vol, 2), " m³\n")
cat("  Granular backfill: ", round(DN300.granular.vol, 2), " m³\n\n")

# --- DN200 Water Pipe (Alya) ---
# TODO: Alya to provide correct geometry calculations. These should be the same as were
# developed for the 2nd individual project.
# Simplified geometry: pipe volume only (no trench components, unlike DN300)
DN200 <- 0.20  # m (nominal diameter)
DN200.length <- 100  # m (functional unit)

# Simple pipe volume calculation (solid volume approximation)
DN200.pipe.vol <- DN200.length * pi * (DN200/2)^2

cat("DN200 Water Pipe Geometry:\n")
cat("  Pipe volume: ", round(DN200.pipe.vol, 4), " m³\n\n")

# --- Stormwater Manholes (Mohammadreza) ---
# Reinforced concrete manholes - quantities already in LCI per unit
# From LCImaterialsGroup.csv: quantities=30 (likely kg cement per manhole)
# We'll use LCI quantities directly (no geometry calculation needed)
# TODO: Mohammedreza to confirm this is correct assessment

manhole.diameter <- 1.00  # m (1000mm standard)
manhole.depth <- 2.50  # m (typical depth)
n.manholes <- 1  # number of manholes in 100m corridor section

cat("Stormwater Manholes Geometry:\n")
cat("  Number of manholes: ", n.manholes, "\n")
cat("  Diameter: ", manhole.diameter, " m\n")
cat("  Depth: ", manhole.depth, " m\n")
cat("  Material quantities from LCI (per unit)\n\n")

cat("Geometry definitions complete!\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# SECTION 3.2: LCA CALCULATION FUNCTION
# =============================================================================
# Tutorial pattern: LCA.bridge() function
# 1. Count interventions from dist.Events timeline
# 2. Calculate material quantities × intervention counts
# 3. Join with LCI data (LCImaterialsGroup.csv)
# 4. Sum environmental impacts: Energy, CO2, NOx, SO2, Cost
# =============================================================================

LCA.system <- function(system.type, geometry, LCI.data, maintenance.timeline, owner.name) {
  # -----------------------------------------------------------------------------
  # STEP 1: Count interventions from dist.Events output (following tutorial)
  # -----------------------------------------------------------------------------
  # Extract only actual intervention events (exclude "DC" and "END" markers)
  events.only <- maintenance.timeline$event[maintenance.timeline$event != "DC" & 
                                             maintenance.timeline$event != "END" &
                                             maintenance.timeline$frequency > 0 &
                                             maintenance.timeline$frequency < lifetime]
  
  # Count occurrences of each intervention type
  event.counts <- table(events.only)
  
  cat("System:", system.type, "(", owner.name, ")\n")
  cat("  Intervention counts over", lifetime, "years:\n")
  if(length(event.counts) > 0) {
    for(i in 1:length(event.counts)) {
      cat("    ", names(event.counts)[i], ": ", event.counts[i], " times\n", sep="")
    }
  } else {
    cat("    No interventions found\n")
  }
  
  # -----------------------------------------------------------------------------
  # STEP 2: Calculate material quantities based on system type and interventions
  # Assumption: each maintenance intervention uses a portion of the LCI materials 
  # and is represented as a percental og total materials for the build. 
  # -----------------------------------------------------------------------------
  # Initialize total quantities by material type
  total.materials <- data.frame(material = character(), quantity = numeric(), 
                                 stringsAsFactors = FALSE)
  
  if(system.type == "Road") {
    # Road system: HMA asphalt
    # Different intervention types use different amounts of material
    # Assumptions: M=30% surface, MS=50%, SDO=100%, DR=100% replacement
    # TODO Birgit to confirm the amount of materials used for services
    
    material.usage <- list(
      M = 0.30,    # Minor maintenance = 30% of surface
      MS = 0.50,   # Medium service = 50% of surface
      SDO = 1.00,  # Surface dressing = 100% resurface
      DR = 1.00    # Deep repair = 100% reconstruction
    )
    
    total.asphalt <- 0
    for(event in names(event.counts)) {
      usage.factor <- ifelse(event %in% names(material.usage), 
                            material.usage[[event]], 1.0)
      total.asphalt <- total.asphalt + (geometry$asphalt.vol * usage.factor * event.counts[event])
      cat("    Material: ", event, " = ", geometry$asphalt.vol, " m³ × ", 
          usage.factor, " × ", event.counts[event], " = ", 
          round(geometry$asphalt.vol * usage.factor * event.counts[event], 2), " m³\n", sep="")
    }
    
    total.materials <- rbind(total.materials, 
                            data.frame(material = "HMA", quantity = total.asphalt))
    
  } else if(system.type == "DN300") {
    # DN300 sewer: pipe + trench reinstatement
    # PPR3 = partial replacement (50%), PRP3 = full replacement (100%)
    
    material.usage <- list(
      PPR3 = 0.50,  # Partial renewal
      PRP3 = 1.00   # Full replacement
    )
    
    # Use DI (Ductile Iron) as baseline material from CSV
    total.pipe.DI <- 0
    total.asphalt.reinstate <- 0
    total.granular <- 0
    
    for(event in names(event.counts)) {
      usage.factor <- ifelse(event %in% names(material.usage), 
                            material.usage[[event]], 1.0)
      
      total.pipe.DI <- total.pipe.DI + (geometry$pipe.vol.DI * usage.factor * event.counts[event])
      total.asphalt.reinstate <- total.asphalt.reinstate + 
        (geometry$asphalt.vol * usage.factor * event.counts[event])
      total.granular <- total.granular + 
        (geometry$granular.vol * usage.factor * event.counts[event])
    }
    
    total.materials <- rbind(total.materials,
                            data.frame(material = "Ductile Iron", quantity = total.pipe.DI),
                            data.frame(material = "Asphalt (binder)", quantity = total.asphalt.reinstate * 0.05),
                            data.frame(material = "Asphalt (aggregate)", quantity = total.asphalt.reinstate * 0.95),
                            data.frame(material = "Granular", quantity = total.granular))
    
  } else if(system.type == "DN200") {
    # DN200 water pipe: simplified calculation (pipe volume only)
    # PPR = partial replacement (50%), IEPR = rehab (25% material)
    # TODO Alya to confirm the amount of materials used for services
    
    material.usage <- list(
      PPR = 0.50,   # Partial replacement
      IEPR = 0.25   # Internal rehab (lining)
    )
    
    total.pipe.DI <- 0
    
    for(event in names(event.counts)) {
      usage.factor <- ifelse(event %in% names(material.usage), 
                            material.usage[[event]], 1.0)
      
      total.pipe.DI <- total.pipe.DI + (geometry$pipe.vol * usage.factor * event.counts[event])
      
      cat("    Material: ", event, " = ", geometry$pipe.vol, " m³ × ", 
          usage.factor, " × ", event.counts[event], " = ", 
          round(geometry$pipe.vol * usage.factor * event.counts[event], 4), " m³\n", sep="")
    }
    
    total.materials <- rbind(total.materials,
                            data.frame(material = "Ductile Iron", quantity = total.pipe.DI))
    
  } else if(system.type == "Manholes") {
    # Manholes: RC units
    # MI=inspection (no material), MCL=cleaning (no material), 
    # MLR=minor repair (10% material), REH=rehab (50%), RPL=replacement (100%)
    # TODO Mohammedreza to confirm the amount of materials used for services
    
    material.usage <- list(
      MI = 0,      # Inspection only
      MCL = 0,     # Cleaning only
      MLR = 0.10,  # Minor repair
      REH = 0.50,  # Rehabilitation
      RPL = 1.00   # Full replacement
    )
    
    total.manholes <- 0
    for(event in names(event.counts)) {
      usage.factor <- ifelse(event %in% names(material.usage), 
                            material.usage[[event]], 0)
      total.manholes <- total.manholes + 
        (geometry$n.manholes * usage.factor * event.counts[event])
    }
    
    total.materials <- rbind(total.materials,
                            data.frame(material = "Reinforced concrete 1000 mm", 
                                      quantity = total.manholes))
  }
  
  cat("  Total materials:\n")
  for(i in 1:nrow(total.materials)) {
    cat("    ", total.materials$material[i], ": ", 
        round(total.materials$quantity[i], 2), "\n", sep="")
  }
  
  # -----------------------------------------------------------------------------
  # STEP 3: Join with LCI data from LCImaterialsGroup.csv
  # -----------------------------------------------------------------------------
  lci.subset <- LCI.data[LCI.data$owner == owner.name, ]
  
  # -----------------------------------------------------------------------------
  # STEP 4: Calculate environmental impacts = quantities × LCI factors
  # -----------------------------------------------------------------------------
  total.Energy <- 0
  total.CO2 <- 0
  total.NOx <- 0
  total.SO2 <- 0
  total.Cost <- 0
  
  for(i in 1:nrow(total.materials)) {
    mat <- total.materials$material[i]
    qty <- total.materials$quantity[i]
    
    # Find matching LCI data
    lci.row <- lci.subset[lci.subset$material == mat, ]
    
    if(nrow(lci.row) > 0) {
      # Take first match if multiple rows
      lci.row <- lci.row[1, ]
      
      # Calculate impacts: quantity × impact_per_unit
      total.Energy <- total.Energy + (qty * lci.row$energy)
      total.CO2 <- total.CO2 + (qty * lci.row$CO2)
      total.NOx <- total.NOx + (qty * lci.row$NOx)
      total.SO2 <- total.SO2 + (qty * lci.row$SO2)
      total.Cost <- total.Cost + (qty * lci.row$cost)
      
      cat("    ", mat, ": ", round(qty, 2), " × [Energy=", lci.row$energy, 
          ", CO2=", lci.row$CO2, ", Cost=", lci.row$cost, "]\n", sep="")
    } else {
      cat("    Warning: No LCI data found for material '", mat, "'\n", sep="")
    }
  }
  
  cat("  Total impacts:\n")
  cat("    Energy: ", round(total.Energy, 0), " MJ\n", sep="")
  cat("    CO2: ", round(total.CO2, 0), " kg\n", sep="")
  cat("    NOx: ", round(total.NOx, 2), " kg\n", sep="")
  cat("    SO2: ", round(total.SO2, 2), " kg\n", sep="")
  cat("    Cost: ", round(total.Cost, 0), " currency units\n", sep="")
  cat("\n")
  
  # -----------------------------------------------------------------------------
  # STEP 5: Return results as data.frame
  # -----------------------------------------------------------------------------
  return(data.frame(
    Energy = total.Energy,
    CO2 = total.CO2,
    NOx = total.NOx,
    SO2 = total.SO2,
    Cost = total.Cost
  ))
}

# =============================================================================
# SECTION 3.3: LCA EXECUTION AND RESULTS
# =============================================================================

cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("LIFE CYCLE ASSESSMENT: CORRIDOR SYSTEMS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Load LCI data
LCI.materials <- read.csv("LCImaterialsGroup.csv", stringsAsFactors = FALSE)
cat("LCI materials database loaded:", nrow(LCI.materials), "entries\n\n")

# -----------------------------------------------------------------------------
# Prepare geometry inputs for LCA function
# -----------------------------------------------------------------------------

# Road geometry (from earlier definitions)
road.geometry <- list(
  asphalt.vol = road.asphalt.vol
)

# DN300 geometry
DN300.geometry <- list(
  pipe.vol.DI = DN300.pipe.vol("DI"),
  asphalt.vol = DN300.asphalt.vol,
  granular.vol = DN300.granular.vol
)

# DN200 geometry (simplified: pipe volume only)
DN200.geometry <- list(
  pipe.vol = DN200.pipe.vol
)

# Manhole geometry
manhole.geometry <- list(
  n.manholes = n.manholes
)

# -----------------------------------------------------------------------------
# Calculate LCA for each corridor system
# -----------------------------------------------------------------------------
# NOTE: Using INDIVIDUAL maintenance timelines (maintenance.Road, etc.)
# NOT bundled timeline (integrated.corridor)
# Reason: Bundling affects TIMING (road closure scheduling) but not 
# MATERIAL QUANTITIES (each system still needs same maintenance)
# -----------------------------------------------------------------------------

cat("Calculating LCA for each corridor system...\n\n")

LCA.road <- LCA.system("Road", road.geometry, LCI.materials, 
                       maintenance.Road, "Birgit")

LCA.DN300 <- LCA.system("DN300", DN300.geometry, LCI.materials, 
                        maintenance.DN300, "Yansen")

LCA.DN200 <- LCA.system("DN200", DN200.geometry, LCI.materials, 
                        maintenance.DN200, "Alya")

LCA.manholes <- LCA.system("Manholes", manhole.geometry, LCI.materials, 
                           maintenance.Manholes, "Mohammadreza")

# -----------------------------------------------------------------------------
# Combine impacts across all corridor systems
# -----------------------------------------------------------------------------

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("INTEGRATED CORRIDOR LCA RESULTS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

integrated.LCA <- data.frame(
  Energy = LCA.road$Energy + LCA.DN300$Energy + LCA.DN200$Energy + LCA.manholes$Energy,
  CO2 = LCA.road$CO2 + LCA.DN300$CO2 + LCA.DN200$CO2 + LCA.manholes$CO2,
  NOx = LCA.road$NOx + LCA.DN300$NOx + LCA.DN200$NOx + LCA.manholes$NOx,
  SO2 = LCA.road$SO2 + LCA.DN300$SO2 + LCA.DN200$SO2 + LCA.manholes$SO2,
  Cost = LCA.road$Cost + LCA.DN300$Cost + LCA.DN200$Cost + LCA.manholes$Cost
)

cat("Total environmental impacts (all systems, ", lifetime, " years):\n", sep="")
cat("  Energy:  ", format(round(integrated.LCA$Energy, 0), big.mark=","), " MJ\n", sep="")
cat("  CO2:     ", format(round(integrated.LCA$CO2, 0), big.mark=","), " kg\n", sep="")
cat("  NOx:     ", round(integrated.LCA$NOx, 2), " kg\n", sep="")
cat("  SO2:     ", round(integrated.LCA$SO2, 2), " kg\n", sep="")
cat("  Cost:    ", format(round(integrated.LCA$Cost, 0), big.mark=","), 
    " EUR\n\n", sep="")

# -----------------------------------------------------------------------------
# Apply environmental unit costs (monetize emissions)
# -----------------------------------------------------------------------------
# TODO confirm that these are actual currency valuyes for each environmental unit, find reference
Energy.costs <- 0.128      # currency per MJ
CO2.unitcost <- 26         # currency per kg CO2
NOx.unitCost <- 42         # currency per kg NOx
SO2.unitCosts <- 85        # currency per kg SO2

integrated.LCA <- integrated.LCA %>%
  mutate(
    EnergyCost = Energy * Energy.costs,
    CO2Cost = CO2 * CO2.unitcost,
    NOxCost = NOx * NOx.unitCost,
    SO2Cost = SO2 * SO2.unitCosts,
    TotalCost = (Energy * Energy.costs + CO2 * CO2.unitcost + 
                  NOx * NOx.unitCost + SO2 * SO2.unitCosts) 
  )

cat("Environmental costs (monetized emissions):\n")
cat("  Energy cost:  ", format(round(integrated.LCA$EnergyCost, 0), big.mark=","), 
    " (", Energy.costs, " per MJ)\n", sep="")
cat("  CO2 cost:     ", format(round(integrated.LCA$CO2Cost, 0), big.mark=","), 
    " (", CO2.unitcost, " per kg)\n", sep="")
cat("  NOx cost:     ", format(round(integrated.LCA$NOxCost, 0), big.mark=","), 
    " (", NOx.unitCost, " per kg)\n", sep="")
cat("  SO2 cost:     ", format(round(integrated.LCA$SO2Cost, 0), big.mark=","), 
    " (", SO2.unitCosts, " per kg)\n\n", sep="")

cat("TOTAL ENVIRONMENTAL COST: ", round(integrated.LCA$TotalCost, 2), 
    " EUR\n", sep="")

cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("LCA Analysis Complete!\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# =============================================================================
# SECTION 4: MULTI-OBJECTIVE OPTIMIZATION (MOO)
# =============================================================================
# =============================================================================
# Unified MDO Approach for Corridor Integration
# Based on Project3LCA_Birgit.R and LCA_3-group.pdf tutorial
# Incorporates ALL 4 corridor systems: Road, DN300, DN200, Manholes
# Optimization Variables: Event frequencies for all systems + road width
# Objectives: Minimize duration, maximize intervention spacing, minimize LCA impacts
# =============================================================================

cat("\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("MULTI-OBJECTIVE OPTIMIZATION - CORRIDOR INTEGRATION\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# =============================================================================
# SECTION 4.1: HARDCODED INTERVENTION PARAMETERS
# =============================================================================
# Based on SystemInterventions.csv data
# Following Project3LCA_Birgit.R structure with hardcoded values for all 4 systems
# =============================================================================

cat("Setting up optimization parameters...\n\n")

# -----------------------------------------------------------------------------
# ROAD SYSTEM (Birgit) - Hot Mix Asphalt (HMA)
# -----------------------------------------------------------------------------
# Events: M (Maintenance), MS (Mill+Seal), SDO (Surface Dressing Overlay), DR (Deep Reconstruction)
# Durations from SystemInterventions.csv
# -----------------------------------------------------------------------------
road.event.names <- c("M", "MS", "SDO", "DR")
road.durations <- c(M = 2, MS = 3, SDO = 7, DR = 21)  # days

# -----------------------------------------------------------------------------
# DN300 SEWER SYSTEM (Yansen) - Planned maintenance only
# -----------------------------------------------------------------------------
# Events: PPR3 (Partial renewal), PRP3 (Replacement)
# Excluding PI3 (reactive repair) - unscheduled failures
# -----------------------------------------------------------------------------
dn300.event.names <- c("PPR3", "PRP3")
dn300.durations <- c(PPR3 = 2, PRP3 = 1)  # days

# -----------------------------------------------------------------------------
# DN200 WATER PIPE (Alya) - Planned maintenance only
# -----------------------------------------------------------------------------
# Events: PPR (Partial replacement), IEPR (Internal/External Pipe Rehabilitation)
# Excluding PLR (leak repair) - reactive/unscheduled
# -----------------------------------------------------------------------------
dn200.event.names <- c("PPR", "IEPR")
dn200.durations <- c(PPR = 3, IEPR = 10)  # days

# -----------------------------------------------------------------------------
# MANHOLES (Mohammadreza) - All scheduled maintenance
# -----------------------------------------------------------------------------
# Events: MI (Inspection), MCL (Cleaning), MLR (Minor repair), REH (Rehab), RPL (Replacement)
# All events are scheduled/planned (no reactive failures)
# -----------------------------------------------------------------------------
manhole.event.names <- c("MI", "MCL", "MLR", "REH", "RPL")
manhole.durations <- c(MI = 0.3, MCL = 2, MLR = 1, REH = 3, RPL = 5)  # days

# =============================================================================
# SECTION 4.2: OPTIMIZATION FITNESS FUNCTION
# =============================================================================
# Evaluates 9 objectives for given intervention schedules
# Input parameters (x): intervention frequencies for all systems + geometric variables
# Output (z): 9-objective vector (duration, spacing, energy, CO2, NOx, SO2, cost, deferral, water.service)
# =============================================================================

cat("Defining fitness function for multi-objective optimization...\n\n")

# Fitness function for NSGA-II
fitness.corridor <- function(x) {
  z <- numeric(9)  # 9 objectives 
  x <- round(x, 0)  # Round to integer years
  
  # -------------------------------------------------------------------------
  # Define events based on optimization variables
  # -------------------------------------------------------------------------
  # x[1:4] = Road events (M, MS, SDO, DR)
  # x[5:6] = DN300 events (PPR3, PRP3)
  # x[7:8] = DN200 events (PPR, IEPR)
  # x[9:12] = Manhole events (MCL, MLR, REH, RPL) - MI excluded
  # x[13] = Road width (meters)
  # x[14] = Asphalt thickness (meters)
  # x[15] = Manhole diameter (meters: 0.9/1.0/1.1 from CSV)
  # -------------------------------------------------------------------------
  
  road.events <- c(M = x[1], MS = x[2], SDO = x[3], DR = x[4], END = lifetime)
  dn300.events <- c(PPR3 = x[5], PRP3 = x[6], END = lifetime)
  dn200.events <- c(PPR = x[7], IEPR = x[8], END = lifetime)
  manhole.events <- c(MCL = x[9], MLR = x[10], REH = x[11], RPL = x[12], END = lifetime)
  
  # -------------------------------------------------------------------------
  # Generate intervention distributions
  # -------------------------------------------------------------------------
  dist.road <- dist.Events(lifetime, road.events, start.Date, "Road")
  dist.dn300 <- dist.Events(lifetime, dn300.events, start.Date, "DN300")
  dist.dn200 <- dist.Events(lifetime, dn200.events, start.Date, "DN200")
  dist.manhole <- dist.Events(lifetime, manhole.events, start.Date, "Manholes")
  
  # -------------------------------------------------------------------------
  # Combine all four systems into integrated timeline
  # -------------------------------------------------------------------------
  # First combine Road + DN300
  results.1 <- combine.lifeTimelines(dist.road, dist.dn300, road.durations, dn300.durations)
  
  # Then combine (Road+DN300) + DN200
  results.2 <- combine.lifeTimelines(results.1, dist.dn200, 
                                     setNames(results.1$duration, results.1$event), 
                                     dn200.durations)
  
  # Finally combine ((Road+DN300)+DN200) + Manholes
  results.final <- combine.lifeTimelines(results.2, dist.manhole, 
                                         setNames(results.2$duration, results.2$event), 
                                         manhole.durations)
  
  # -------------------------------------------------------------------------
  # OBJECTIVE 1: Total interruption duration (minimize)
  # -------------------------------------------------------------------------
  z[1] <- sum(results.final$duration)
  
  # -------------------------------------------------------------------------
  # OBJECTIVE 2: Minimum distance between interventions (maximize, so negate)
  # -------------------------------------------------------------------------
  if (length(results.final$frequency) > 1) {
    min.dist <- min(abs(
      results.final$frequency[1:(length(results.final$frequency) - 1)] -
        results.final$frequency[2:length(results.final$frequency)]
    ))
    z[2] <- -min.dist  # Negate because we maximize spacing
  } else {
    z[2] <- 0  # No spacing if only one intervention
  }
  
  # -------------------------------------------------------------------------
  # Update system geometry parameters
  # -------------------------------------------------------------------------
  # Road: variable width (x[14]) and thickness (x[15])
  road.geometry.opt <- list(
    asphalt.vol = road.length * x[14] * x[15]  # length × width × thickness
  )
  
  # DN300: Fixed geometry (uses baseline from LCA section)
  dn300.geometry.opt <- list(
    pipe.vol.DI = DN300.pipe.vol("DI"),
    asphalt.vol = DN300.asphalt.vol,
    granular.vol = DN300.granular.vol
  )
  
  # DN200: Fixed geometry (simplified pipe volume)
  dn200.geometry.opt <- list(
    pipe.vol = DN200.pipe.vol
  )
  
  # Manholes: variable diameter (x[15])
  manhole.geometry.opt <- list(
    n.manholes = n.manholes,
    diameter = x[15]  # Optimized diameter (0.9, 1.0, or 1.1m)
  )
  
  # -------------------------------------------------------------------------
  # Calculate LCA for each system
  # -------------------------------------------------------------------------
  LCA.road <- LCA.system("Road", road.geometry.opt, LCI.materials, dist.road, "Birgit")
  LCA.dn300 <- LCA.system("DN300", dn300.geometry.opt, LCI.materials, dist.dn300, "Yansen")
  LCA.dn200 <- LCA.system("DN200", dn200.geometry.opt, LCI.materials, dist.dn200, "Alya")
  LCA.manhole <- LCA.system("Manholes", manhole.geometry.opt, LCI.materials, dist.manhole, "Mohammadreza")
  
  # -------------------------------------------------------------------------
  # Sum total impacts across all systems
  # -------------------------------------------------------------------------
  total.energy <- LCA.road$Energy + LCA.dn300$Energy + LCA.dn200$Energy + LCA.manhole$Energy
  total.co2 <- LCA.road$CO2 + LCA.dn300$CO2 + LCA.dn200$CO2 + LCA.manhole$CO2
  total.nox <- LCA.road$NOx + LCA.dn300$NOx + LCA.dn200$NOx + LCA.manhole$NOx
  total.so2 <- LCA.road$SO2 + LCA.dn300$SO2 + LCA.dn200$SO2 + LCA.manhole$SO2
  
  # Monetized environmental cost
  total.cost <- (total.energy * Energy.costs + 
                 total.co2 * CO2.unitcost + 
                 total.nox * NOx.unitCost + 
                 total.so2 * SO2.unitCosts)  # EUR 
  
  # -------------------------------------------------------------------------
  # OBJECTIVES 3-7: Environmental impacts
  # -------------------------------------------------------------------------
  z[3] <- total.energy
  z[4] <- total.co2
  z[5] <- total.nox
  z[6] <- total.so2
  z[7] <- total.cost
  
  # -------------------------------------------------------------------------
  # OBJECTIVE 8: Maintenance deferral penalty (minimize)
  # -------------------------------------------------------------------------
  # Measures how much bundling delays interventions from their optimal independent schedules
  # Trade-off: Aggressive bundling reduces road closures BUT delays utility maintenance
  # -------------------------------------------------------------------------
  
  # Calculate total deferral across all systems
  total.deferral <- 0
  
  # For each system, compare INDEPENDENT schedule to BUNDLED actual timing
  # Deferral = years between when intervention should happen vs when it actually happens
  
  # Extract actual bundled intervention years (exclude DC and END)
  bundled.years <- results.final$frequency[results.final$frequency > 0 & 
                                           results.final$frequency < lifetime]
  
  # DN300 system deferrals
  dn300.scheduled <- dist.dn300$frequency[dist.dn300$frequency > 0 & 
                                          dist.dn300$frequency < lifetime]
  for (scheduled.year in dn300.scheduled) {
    # Find nearest bundled year >= scheduled (work happens at or after planned time)
    future.bundled <- bundled.years[bundled.years >= scheduled.year]
    if (length(future.bundled) > 0) {
      actual.year <- min(future.bundled)
      total.deferral <- total.deferral + (actual.year - scheduled.year)
    }
  }
  
  # DN200 system deferrals
  dn200.scheduled <- dist.dn200$frequency[dist.dn200$frequency > 0 & 
                                          dist.dn200$frequency < lifetime]
  for (scheduled.year in dn200.scheduled) {
    future.bundled <- bundled.years[bundled.years >= scheduled.year]
    if (length(future.bundled) > 0) {
      actual.year <- min(future.bundled)
      total.deferral <- total.deferral + (actual.year - scheduled.year)
    }
  }
  
  # Manhole system deferrals
  manhole.scheduled <- dist.manhole$frequency[dist.manhole$frequency > 0 & 
                                              dist.manhole$frequency < lifetime]
  for (scheduled.year in manhole.scheduled) {
    future.bundled <- bundled.years[bundled.years >= scheduled.year]
    if (length(future.bundled) > 0) {
      actual.year <- min(future.bundled)
      total.deferral <- total.deferral + (actual.year - scheduled.year)
    }
  }
  
  # Road system - check if road work is bundled with utilities
  road.scheduled <- dist.road$frequency[dist.road$frequency > 0 & 
                                        dist.road$frequency < lifetime]
  for (scheduled.year in road.scheduled) {
    future.bundled <- bundled.years[bundled.years >= scheduled.year]
    if (length(future.bundled) > 0) {
      actual.year <- min(future.bundled)
      total.deferral <- total.deferral + (actual.year - scheduled.year)
    }
  }
  
  z[8] <- total.deferral  # Total years of maintenance deferral (minimize)
  
  # -------------------------------------------------------------------------
  # OBJECTIVE 9: Water service availability (minimize critical outage days)
  # -------------------------------------------------------------------------
  # DN200 Water Pipe has DUAL ROLE:
  # 1. Corridor role: Wants to bundle with road work (spatial co-location)
  # 2. Water service role: Wants to avoid tank downtime (functional dependency)
  # 
  # CONFLICT: Bundling DN200 with road is good for corridor (Obj 1) but may
  # overlap with tank maintenance, causing critical water outages (Obj 9)
  # -------------------------------------------------------------------------
  
  # Generate tank maintenance schedule (uses parameters from Section 2.5.1)
  tank.timeline <- dist.Events(lifetime, events.Tank, start.Date, "Water Tank")
  
  # Combine tank + DN200 using WATER SERVICE logic (ADD durations when both down)
  water.service <- combine.waterService(tank.timeline, dist.dn200, 
                                        duration.Tank, dn200.durations)
  
  # Calculate total critical outage days (when tank AND pipe both unavailable)
  critical.outage.days <- sum(water.service$duration[water.service$critical_outage == TRUE])
  
  z[9] <- critical.outage.days  # Minimize days with NO water service
  
  return(z)
}

cat("Fitness function defined successfully!\n")
cat("  Input dimensions: 15 parameters\n")
cat("    - 12 intervention frequencies (temporal)\n")
cat("    - 3 geometric variables (spatial)\n")
cat("  Output dimensions: 9 objectives\n")
cat("    - Temporal: duration, spacing, deferral\n")
cat("    - Environmental: energy, CO2, NOx, SO2, cost\n")
cat("    - Service: water availability \n\n")

# =============================================================================
# SECTION 4.3: RUN NSGA-II OPTIMIZATION
# =============================================================================
# Search space bounds based on typical intervention frequencies from CSV
# =============================================================================

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("Running NSGA-II Multi-Objective Optimization\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

cat("Optimization parameters:\n")
cat("  Algorithm: NSGA-II\n")
cat("  Generations: 20\n")
cat("  Population size: 100\n")
cat("  Random seed: 123\n\n")

cat("Decision variables:\n")
cat("  [1-4]   Road events (M, MS, SDO, DR)\n")
cat("  [5-6]   DN300 events (PPR3, PRP3)\n")
cat("  [7-8]   DN200 events (PPR, IEPR)\n")
cat("  [9-12]  Manhole events (MCL, MLR, REH, RPL) [MI excluded]\n")
cat("  [13]    Road width (m)\n")
cat("  [14]    Asphalt thickness (m)\n")
cat("  [15]    Manhole diameter (m)\n\n")

cat("Objectives:\n")
cat("  1. Total interruption duration (minimize)\n")
cat("  2. Intervention spacing (maximize)\n")
cat("  3. Total energy (minimize)\n")
cat("  4. Total CO2 emissions (minimize)\n")
cat("  5. Total NOx emissions (minimize)\n")
cat("  6. Total SO2 emissions (minimize)\n")
cat("  7. Total environmental cost in EUR (minimize)\n")
cat("  8. Maintenance deferral penalty in years (minimize)\n")
cat("  9. Water service critical outages in days (minimize)\n")
cat("\n")
cat("KEY TRADE-OFFS:\n")
cat("  Obj 1 vs Obj 8: Duration vs Deferral\n")
cat("    → Aggressive bundling (low duration) causes high deferrals\n")
cat("  Obj 1 vs Obj 9: Corridor vs Water Service\n")
cat("    → Bundling DN200 with road (good for corridor) may overlap tank (bad for water)\n")
cat("  DN200 DUAL ROLE creates genuine multi-system conflict!\n\n")

# Define optimization bounds
# Lower bounds: minimum reasonable intervention frequencies + geometric parameters
lower.bounds <- c(
  3, 8, 12, 30,      # Road: M, MS, SDO, DR (from CSV typical values)
  30, 75,            # DN300: PPR3, PRP3
  60, 80,            # DN200: PPR, IEPR
  5, 15, 40, 75,     # Manholes: MCL, MLR, REH, RPL (MI excluded)
  8,                 # Road width (meters) - minimum lane width
  0.08,              # Asphalt thickness (meters) - minimum 80mm
  0.9                # Manhole diameter (meters) - 900mm option from CSV
)

# Upper bounds: maximum reasonable intervention frequencies + geometric parameters
upper.bounds <- c(
  8, 12, 20, 40,     # Road: M, MS, SDO, DR (allow some variation)
  40, 80,            # DN300: PPR3, PRP3
  80, 100,           # DN200: PPR, IEPR
  8, 20, 50, 80,     # Manholes: MCL, MLR, REH, RPL (MI excluded)
  15,                # Road width (meters) - maximum for local roads
  0.15,              # Asphalt thickness (meters) - maximum 150mm
  1.1                # Manhole diameter (meters) - 1100mm option from CSV
)

cat("Search space defined. Starting optimization...\n")
cat("This may take 10-15 minutes...\n\n")

# Load required library
library(mco)

# Set random seed for reproducibility
set.seed(123)

# Run NSGA-II optimization
corridor.optimization <- nsga2(
  fn = fitness.corridor,
  idim = 15,               # 15 decision variables (12 events + 3 geometric)
  odim = 9,                # 9 objectives 
  generations = 20,        # Number of generations
  popsize = 100,           # Population size
  lower.bounds = lower.bounds,
  upper.bounds = upper.bounds
)

cat("Optimization complete!\n\n")

# =============================================================================
# SECTION 4.4: RESULTS EXTRACTION AND ANALYSIS
# =============================================================================

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("OPTIMIZATION RESULTS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Convert results to data frames
opt.results <- as.data.frame(corridor.optimization$value)
objective.names <- c("duration", "interv.dist", "energy", "co2", "nox", "so2", "cost", "deferral", "water.service")
colnames(opt.results) <- objective.names

# Extract Pareto front
pareto.front <- as.data.frame(paretoFront(corridor.optimization))
colnames(pareto.front) <- objective.names

# Fix negative intervention distance (was negated for maximization)
opt.results$interv.dist <- -opt.results$interv.dist
pareto.front$interv.dist <- -pareto.front$interv.dist

# Extract decision variables
decision.vars.raw <- corridor.optimization$par
# Round frequencies to integers, keep geometric vars with precision
decision.vars <- cbind(
  round(decision.vars.raw[, 1:12], 0),  # Event frequencies (integers)
  round(decision.vars.raw[, 13:15], 3)   # Geometric variables (3 decimals)
)
decision.names <- c("M", "MS", "SDO", "DR", "PPR3", "PRP3", "PPR", "IEPR", 
                   "MCL", "MLR", "REH", "RPL", "Width", "Thickness", "MH_Dia")
colnames(decision.vars) <- decision.names

# Combine everything into full results table
full.results <- cbind(decision.vars, opt.results, 
                      pareto = corridor.optimization$pareto.optimal)

# Summary statistics
cat("Total solutions explored: ", nrow(opt.results), "\n")
cat("Pareto-optimal solutions found: ", nrow(pareto.front), "\n\n")

cat("Pareto Front Statistics:\n")
cat("  Duration:  ", round(min(pareto.front$duration), 1), " - ", 
    round(max(pareto.front$duration), 1), " days\n")
cat("  Spacing:   ", round(min(pareto.front$interv.dist), 1), " - ", 
    round(max(pareto.front$interv.dist), 1), " years\n")
cat("  Energy:    ", format(round(min(pareto.front$energy), 0), big.mark=","), " - ", 
    format(round(max(pareto.front$energy), 0), big.mark=","), " MJ\n")
cat("  CO2:       ", format(round(min(pareto.front$co2), 0), big.mark=","), " - ", 
    format(round(max(pareto.front$co2), 0), big.mark=","), " kg\n")
cat("  Cost:      ", format(round(min(pareto.front$cost), 0), big.mark=","), " - ", 
    format(round(max(pareto.front$cost), 0), big.mark=","), " EUR\n")
cat("  Deferral:  ", round(min(pareto.front$deferral), 1), " - ", 
    round(max(pareto.front$deferral), 1), " years\n")
cat("  Water Service Critical Outages:  ", round(min(pareto.front$water.service), 1), " - ", 
    round(max(pareto.front$water.service), 1), " days\n\n")

# Display first few Pareto-optimal solutions
cat("Sample Pareto-optimal solutions (first 5):\n")
pareto.with.vars <- full.results[full.results$pareto == TRUE, ]
print(head(pareto.with.vars[, c("M", "SDO", "DR", "Width", "Thickness", "MH_Dia", "duration", "deferral", "water.service", "cost")], 5))
cat("\n")

# =============================================================================
# SECTION 4.5: VISUALIZATION
# =============================================================================

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("GENERATING OPTIMIZATION VISUALIZATIONS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")


# Plot 1: Parallel Coordinates Plot
cat("Creating parallel coordinates plot...\n")
library(MASS)

par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
parcoord(full.results[, 1:24],  # All variables and objectives (15 vars + 9 obj)
         var.label = TRUE,
         col = ifelse(full.results$pareto == TRUE, "indianred", "skyblue2"),
         lty = ifelse(full.results$pareto == TRUE, 1, 3),
         lwd = ifelse(full.results$pareto == TRUE, 2, 0.5),
         main = "Parallel Coordinates: Corridor + Water Service Integration MOO\nDecision Variables + Objectives (Pareto-optimal in red)")

cat("\nVisualization complete!\n\n")

# Plot 2: Pareto Front - Duration vs Cost (following tutorial format)
cat("Creating Pareto front plot (duration vs cost)...\n")

library(ggplot2)

p_pareto <- ggplot(opt.results, aes(x = duration, y = cost)) +
  geom_point(shape = 21) +
  geom_point(data = pareto.front, size = 3, color = "red") +
  geom_line(data = pareto.front, color = "blue") +
  labs(title = "Pareto Front: Total Duration vs Environmental Cost",
       subtitle = "Red points = Pareto-optimal solutions, Blue line connects Pareto front",
       x = "Total Duration (days)",
       y = "Total Environmental Cost (EUR)") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(p_pareto)

cat("\nPareto front visualization complete!\n\n")

# =============================================================================
# SECTION 4.6: EXPORT RESULTS
# =============================================================================

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("EXPORTING OPTIMIZATION RESULTS\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Export all solutions
write.csv(full.results, "corridor_optimization_all_solutions.csv", row.names = FALSE)
cat("All solutions saved to: corridor_optimization_all_solutions.csv\n")

# Export Pareto-optimal solutions only
pareto.solutions <- full.results[full.results$pareto == TRUE, ]
write.csv(pareto.solutions, "corridor_optimization_pareto_front.csv", row.names = FALSE)
cat("Pareto front saved to: corridor_optimization_pareto_front.csv\n")

# Export summary statistics
summary.stats <- data.frame(
  Metric = c("Total Solutions Evaluated", 
             "Pareto-Optimal Solutions", 
             "Min Duration (days)", 
             "Max Duration (days)",
             "Min Spacing (years)",
             "Max Spacing (years)",
             "Min Energy (MJ)",
             "Max Energy (MJ)",
             "Min CO2 (kg)",
             "Max CO2 (kg)",
             "Min Cost (EUR)", 
             "Max Cost (EUR)",
             "Min Deferral (years)",
             "Max Deferral (years)",
             "Min Water Service Outages (days)",
             "Max Water Service Outages (days)"),
  Value = c(nrow(opt.results), 
            nrow(pareto.front),
            round(min(pareto.front$duration), 2),
            round(max(pareto.front$duration), 2),
            round(min(pareto.front$interv.dist), 2),
            round(max(pareto.front$interv.dist), 2),
            round(min(pareto.front$energy), 0),
            round(max(pareto.front$energy), 0),
            round(min(pareto.front$co2), 0),
            round(max(pareto.front$co2), 0),
            round(min(pareto.front$cost), 0),
            round(max(pareto.front$cost), 0),
            round(min(pareto.front$deferral), 2),
            round(max(pareto.front$deferral), 2),
            round(min(pareto.front$water.service), 2),
            round(max(pareto.front$water.service), 2))
)

write.csv(summary.stats, "corridor_optimization_summary.csv", row.names = FALSE)
cat("Summary statistics saved to: corridor_optimization_summary.csv\n\n")

# =============================================================================
# SECTION 4.7: FINAL MOO SUMMARY
# =============================================================================

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("MULTI-OBJECTIVE OPTIMIZATION COMPLETE\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

cat("Optimization Summary:\n")
cat("  Systems optimized: 4 corridor + 1 water service (5 total)\n")
cat("    Corridor: Road, DN300 Sewer, DN200 Water Pipe, Manholes\n")
cat("    Water Service: Water Tank, DN200 Water Pipe\n")
cat("  Decision variables: 15 (12 temporal + 3 geometric)\n")
cat("    Temporal: 12 intervention frequencies \n")
cat("    Geometric: road width, asphalt thickness, manhole diameter\n")
cat("  Objectives: 9\n")
cat("    1. Corridor duration (days)\n")
cat("    2. Intervention spacing (years)\n")
cat("    3-7. Environmental impacts (energy, CO2, NOx, SO2, cost)\n")
cat("    8. Maintenance deferral (years)\n")
cat("    9. Water service critical outages (days)\n")
cat("  Algorithm: NSGA-II\n")
cat("  Generations: 20\n")
cat("  Population: 100\n\n")

cat("Key Findings:\n")
cat("  Best duration:  ", round(min(pareto.front$duration), 1), " days\n")
cat("  Best deferral:  ", round(min(pareto.front$deferral), 1), " years\n")
cat("  Best water service:  ", round(min(pareto.front$water.service), 1), " days critical outage\n")
cat("  Best cost:      ", format(round(min(pareto.front$cost), 0), big.mark=","), " EUR\n\n")
cat("  Pareto solutions: ", nrow(pareto.front), " optimal trade-offs found\n\n")

# =============================================================================
# TODO: ADDRESS MANY-OBJECTIVE OPTIMIZATION PROBLEM
# =============================================================================
# ISSUE: With 9 objectives, ~100 Pareto solutions is expected (curse of dimensionality)
# Most solutions become non-dominated as objectives increase
#
# SOLUTION OPTIONS:
# 1. Reduce objectives to 3-4 most critical:
#    - Keep: duration, deferral, water.service, cost (remove energy, CO2, NOx, SO2)
#    - OR: Keep: duration, cost, water.service (remove others)
#    - Rationale: Env. impacts (3-7) are highly correlated, can combine into single cost
#
# 2. Implement weighted preference structure:
#    - Assign stakeholder weights to each objective (e.g., w1=0.4, w2=0.2, ...)
#    - Calculate weighted sum: score = w1*z1 + w2*z2 + ... + w9*z9
#    - Rank solutions by weighted score
#    - Example weights:
#      * Duration: 0.30 (high priority - minimize disruption)
#      * Deferral: 0.20 (medium priority - maintain optimal timing)
#      * Water service: 0.25 (high priority - critical infrastructure)
#      * Cost: 0.15 (medium priority - budget constraints)
#      * Others: 0.10 (low priority - already monetized)
#
# 3. Use reference point method:
#    - Define aspiration levels for each objective
#    - Find solutions closest to ideal point
#
# RECOMMENDED: Start with Option 1 (reduce objectives) for clearer trade-offs
# Then explore Option 2 (weighting) for stakeholder-specific preferences
# =============================================================================


cat("Files Generated:\n")
cat("  1. corridor_optimization_all_solutions.csv\n")
cat("  2. corridor_optimization_pareto_front.csv\n")
cat("  3. corridor_optimization_summary.csv\n")
cat("  4. Corridor_Analysis_Plots.pdf (includes MOO visualizations)\n\n")

cat(paste(rep("=", 70), collapse=""))
cat("\n")
cat("CORRIDOR INTEGRATION ANALYSIS COMPLETE!\n")
cat(paste(rep("=", 70), collapse=""))
cat("\n\n")

# Close PDF device
dev.off()
cat("All plots saved to: Corridor_Analysis_Plots.pdf\n\n")

cat("Script execution finished successfully!\n")
cat("Date: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n", sep="")
