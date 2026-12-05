############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

############################
# Output summary Statistics
############################
summary(data)
table(data$BatchType)
table(data$Operator)