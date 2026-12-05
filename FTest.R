############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

############################
# Yield ~ Temperature
############################

model <- lm(data$Yield~data$Temp)
summary(model)

############################
# Yield ~ Temperature + Pressure + Stir Rate
############################

model2 <- lm(data$Yield~data$Temp+data$Pressure+data$StirRate)
sum2<-summary(model2)

############################
# Yield ~ Temperature + Pressure
############################

model4<-lm(data$Yield~data$Temp+data$Pressure)
sum4<-summary(model4)

############################
# Yield ~ Temperature + Stir Rate
############################

model6<-lm(data$Yield~data$Temp+data$StirRate)
sum6<-summary(model6)

############################
# Comparing models
############################
anova( model, model2)

anova( model, model4)

anova(model, model6)

anova( model2, model4)

anova( model2, model6)