# Multiple Linear regression

library(ggplot2)
library(dplyr)

############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

########################
# Plotting data
########################
#Generate a Scatterplot of these data
names(data)
plot(data[,1:6])
cor(data[,1:6])

# Scatterplot of most correlated variables
ggplot(data) +
  aes(x = Temp, y = Yield, colour = Pressure, size = StirRate) +
  geom_point() +
  scale_color_gradient() +
  labs(title = "Scatterplot of Yield against Temperature, Pressure and Stir Rate",
    y = "Yield",
    x = "Temperature",
    color = "Pressure",
    size = "Stir Rate"
  ) +
  theme_minimal()



########################
# Visualizing  and Testing Normality
########################
par(mfrow=c(1,2))
hist(data$Yield,xlab="PL",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
qqnorm(data$Yield);qqline(data$Yield)
shapiro.test(data$Yield)

hist(data$Temp,xlab="PW",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
qqnorm(data$Temp);qqline(data$Temp)
shapiro.test(data$Temp)

hist(data$Pressure,xlab="SL",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
qqnorm(data$Pressure);qqline(data$Pressure)
shapiro.test(data$Pressure)

hist(data$ReactionTime,xlab="Sw",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
qqnorm(data$ReactionTime);qqline(data$ReactionTime)
shapiro.test(data$ReactionTime)

hist(data$CatalystConc,xlab="SL",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
qqnorm(data$CatalystConc);qqline(data$CatalystConc)
shapiro.test(data$CatalystConc)

hist(data$StirRate,xlab="Sw",cex=10,main="",cex.main=1.7,cex.axis=2,cex.lab=2)
qqnorm(data$StirRate);qqline(data$StirRate)
shapiro.test(data$StirRate)


########################
#Fitting a Regression Model 
########################


# Yield ~ Temperature + Pressure + Stir Rate

model1<-lm(data$Yield~data$Temp+data$Pressure+data$Temp*data$Pressure+data$Temp*data$StirRate+data$Pressure*data$StirRate)
sum1<-summary(model1)
sum1

model2 <- lm(data$Yield~data$Temp+data$Pressure+data$StirRate)
sum2<-summary(model2)
sum2

par(mfrow=c(1,2))
hist(model2$residuals,xlab="Residual",cex=10,main="Histogram of Residuals",cex.main=1.7,cex.axis=2,cex.lab=2,col="grey")
abline(v=0,col="red",lwd=2)
shapiro.test(model2$residuals)
qqnorm(model2$residuals,pch='.',cex=10,cex.main=1.7,cex.axis=2,cex.lab=2)
qqline(model2$residuals,lwd=2,col="red")
shapiro.test(model2$residuals)

par(mfrow=c(1,1))
plot(model2$residuals,xlab="Index", ylab="Residual",pch='.',cex=10,main="Residuals",cex.main=1.7,cex.axis=2,cex.lab=2);abline(h=0)
bptest(data$Yield ~ data$Temp + data$Pressure + data$StirRate)

grubbs.test(model2$residuals)

# Yield ~ Temperature + Pressure

model3<-lm(data$Yield~data$Temp+data$Pressure+data$Temp*data$Pressure)
sum3<-summary(model3)
sum3

model4<-lm(data$Yield~data$Temp+data$Pressure)
sum4<-summary(model4)
sum4

par(mfrow=c(1,2))
hist(model4$residuals,xlab="Residual",cex=10,main="Histogram of Residuals",cex.main=1.7,cex.axis=2,cex.lab=2,col="grey")
abline(v=0,col="red",lwd=2)
shapiro.test(model4$residuals)
qqnorm(model4$residuals,pch='.',cex=10,cex.main=1.7,cex.axis=2,cex.lab=2)
qqline(model4$residuals,lwd=2,col="red")
shapiro.test(model4$residuals)

par(mfrow=c(1,1))
plot(model4$residuals,xlab="Index", ylab="Residual",pch='.',cex=10,main="Residuals",cex.main=1.7,cex.axis=2,cex.lab=2);abline(h=0)
bptest(data$Yield ~ data$Temp + data$Pressure)

grubbs.test(model4$residuals)


# Yield ~ Temperature + Stir Rate

model5<-lm(data$Yield~data$Temp+data$StirRate+data$Temp*data$StirRate)
sum5<-summary(model5)
sum5

model6<-lm(data$Yield~data$Temp+data$StirRate)
sum6<-summary(model6)
sum6

par(mfrow=c(1,2))
hist(model6$residuals,xlab="Residual",cex=10,main="Histogram of Residuals",cex.main=1.7,cex.axis=2,cex.lab=2,col="grey")
abline(v=0,col="red",lwd=2)
shapiro.test(model6$residuals)
qqnorm(model6$residuals,pch='.',cex=10,cex.main=1.7,cex.axis=2,cex.lab=2)
qqline(model6$residuals,lwd=2,col="red")
shapiro.test(model6$residuals)

par(mfrow=c(1,1))
plot(model6$residuals,xlab="Index", ylab="Residual",pch='.',cex=10,main="Residuals",cex.main=1.7,cex.axis=2,cex.lab=2);abline(h=0)
bptest(data$Yield ~ data$Temp + data$StirRate)

grubbs.test(model6$residuals)

