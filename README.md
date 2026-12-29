# MTH6134-Group-project
Repository for the Statical Modelling II group project.

## Group members:

Mahamed Mahamed: @Mahamed-uk 

Maya Watfa: @maya675 

Jana Safieddine: @janasaf 

Rushna Shafique: @rushnashafique 

Haseeb Sultan: @haseebsultan-beep 

## About
Analysis of the 2023/24 Midland Premier League data for Meridian Analytics.

## Contents
- `Data/`: the two datasets
- `Code/HomeAdvantage.R`: Question 1, match results
- `Code/InjuryPrediction.R`: Question 2, training load and injury
- `Code/Playing time.R`: Question 3, minutes played
- `Code/GoalsAnalysis.R` and `Code/Practice/`: exploratory work not used in the report
- `Notes/`: decisions log, record of who did what, and drafts
- `Outputs/`: plots

## How to run
Install the packages once:

```r
install.packages(c("MASS", "ggplot2", "ordinal", "car"))
```

The scripts read the CSV files from the working directory, so start R in the repository's main folder and run:

```r
setwd("Data")
source("../Code/HomeAdvantage.R", echo = TRUE, max.deparse.length = Inf)
source("../Code/InjuryPrediction.R", echo = TRUE, max.deparse.length = Inf)
source("../Code/Playing time.R", echo = TRUE, max.deparse.length = Inf)
```

Plots saved by the scripts appear in `Data/`. Each script sets a random seed so that results can be reproduced.
