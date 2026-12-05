# install.packages('lmtest')
library(lmtest)
# install.packages('ggpubr')
library(ggpubr)
library(ggplot2)

# Simple Linear regression
############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

########################
#Whats the First Step Here 
########################
#Generate a Scatterplot of these data
names(data)
plot(data[,1:6])
cor(data[,1:6])
cor.test(data$Temp,data$Yield)
plot(data$Temp,data$Yield, xlab = "Temperature",ylab = "Yield",main = "Scatterplots of Yield against Temperature")

########################
#Whats our Next Step? 
########################
#Some Visualisations

par(mfrow=c(2,2))
hist(data$Temp,xlab="Temp",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
hist(data$Yield,xlab="Yield",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)

qqnorm(data$Temp);qqline(data$Temp)
qqnorm(data$Yield);qqline(data$Yield)

shapiro.test(data$Temp)
shapiro.test(data$Yield)

########################
#Fitting a Regression Model 
########################

model <- lm(data$Yield~data$Temp)
summary(model)

plot(data$Temp,data$Yield, xlab = "Temperature",ylab = "Yield",main = "Scatterplots of Yield against Temperature")
abline(model)
########################
#Has our Model Worked? 
########################
par(mfrow=c(2,2))
hist(model$residuals,xlab="Residual",cex=10,main="Histogram of Residuals",cex.main=1.7,cex.axis=2,cex.lab=2,col="grey")
abline(v=0,col="red",lwd=2)
shapiro.test(model$residuals)
qqnorm(model$residuals,pch='.',cex=10,cex.main=1.7,cex.axis=2,cex.lab=2)
qqline(model$residuals,lwd=2,col="red")
shapiro.test(model$residuals)

plot(model$residuals,xlab="Index", ylab="Residual",pch='.',cex=10,main="Residuals",cex.main=1.7,cex.axis=2,cex.lab=2);abline(h=0)
bptest(data$Yield ~ data$Temp)

grubbs.test(model$residuals)

########################
# Final plot
########################
ggplot(data, aes(x = Temp, y = Yield)) +
  geom_smooth(method = "lm") +
  geom_point() +
  stat_regline_equation(label.x = 60, label.y = 65) + # for regression equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 60, label.y = 64) + # for R^2
  labs(title = "Yield ~ Temperature regression line, regression equation and R^2") + 
  theme_minimal()

