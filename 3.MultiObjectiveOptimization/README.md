# Multi-Objective Optimization (MOO) & Code Integration

This project demonstrates my skills in multi-objective optimization (MOO) and the integration of code from multiple contributors. It features:

- Advanced MOO for urban infrastructure maintenance planning
- Integration of spatial and functional system coordination
- Collaboration and merging of team members' R code
- Analysis of trade-offs across environmental, economic, and service objectives

Explore this portfolio section to see my technical approach to complex optimization and collaborative coding in sustainability engineering.


## Quick Start 

**Get running in 3 steps:**

1. **Install R packages:**
   ```r
   install.packages(c("timelineS", "lubridate", "ggplot2", "dplyr", "reshape2", "rPref"))
   ```

2. **Set working directory and ensure CSV files are present:**
   ```r
   setwd("C:/path/to/LCA_Project_3/Code_R")
   # Verify: SystemInterventions.csv and LCImaterialsGroup.csv are in Code_R folder
   ```

3. **Run the analysis:**
   ```r
   source("Corridor_Integration.R")  # 10-15 min runtime
   ```

**Expected Output:** 
- Console results with progressive integration (4 corridor systems + water service)
- 9-objective multi-objective optimization results
- 3 CSV files (all solutions, Pareto front, summary statistics)
- PDF with visualizations (timelines, parallel coordinates, Pareto front plot)
