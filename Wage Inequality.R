#Load the data set into R and print the first six rows into the console.

install.packages("dplyr")
install.packages("magrittr")
install.packages("lubridate")
install.packages("tidyr")
install.packages("rlang")
install.packages("ggplot2")
install.packages("zoo")
install.packages("stargazer")
install.packages("readxl")
install.packages("plm")
install.packages("scales")
install.packages("ggpubr")
install.packages("fixest")
install.packages("modelsummary")




library(dplyr)
library(magrittr)
library(lubridate)
library(tidyr)
library(rlang)
library(ggplot2)
library(plm)
library(tidyverse)
library(dplyr)
library(plm)


# Load libraries
library(ggplot2)
library(dplyr)
library(scales)
library(readxl)
library(ggplot2)
library(dplyr)
library(ggpubr)
library(purrr) 

# Load libraries
library(readxl)
library(ggplot2)
library(dplyr)
library(scales)
library(ggpubr)  

# --------------------------------------------------------------------------
# ESTIMATIONS
# --------------------------------------------------------------------------



# Step 4: (Optional) check values of treated
table(Minwage.dat$treated, useNA = "ifany")

# Step 5: Convert to panel data structure
pdata <- pdata.frame(Minwage.dat, index = c("region", "year"))

# Step 6: Run DiD model with fixed effects for region and year
did_model <- plm(
  gini ~ treated + post + did,
  data = pdata,
  model = "within",
  effect = "twoways"
)

# Step 7: Output regression summary
summary(did_model)


install.packages("stargazer")
library(stargazer)

# Text output (for R console or Word)
stargazer(did_model, type = "text", title = "Difference-in-Differences Results")

# LaTeX output (for thesis in LaTeX)
stargazer(did_model, type = "latex", title = "Difference-in-Differences Results")




install.packages("modelsummary")
library(modelsummary)



#PART2


# Step 5: Estimate DiD model with controls
did_model_controls <- plm(
  gini ~ treated + post + did + avg_hourly_wage,
  data = pdata,
  model = "within",
  effect = "twoways"
)

# Step 6: Output results
summary(did_model_controls)

# Step 7: Create table (text output)
stargazer(did_model_controls, type = "text",
          title = "Difference-in-Differences with Controls",
          dep.var.labels = "Gini Coefficient",
          covariate.labels = c("Treated", "Post", "Treatment x Post", 
                               "Average Hourly Wage", "Unemployment Rate"),
          keep.stat = c("n", "rsq", "adj.rsq", "f"),
          no.space = TRUE)

search()  # Shows all loaded packages
