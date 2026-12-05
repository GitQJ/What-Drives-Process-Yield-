# ANCOVA
############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

############################
#Checking Assumptions
############################

############################
# Checking Homogeneity of Variance
############################

batch.A <- data %>%
  filter(BatchType=="A")

batch.B <- data %>%
  filter(BatchType=="B")

batch.C <- data %>%
  filter(BatchType=="C")

operator.O1 <- data %>%
  filter(Operator=="O1")

operator.O2 <- data %>%
  filter(Operator=="O2")

operator.O3 <- data %>%
  filter(Operator=="O3")

############################
#Test for Equal Variance
############################
sd(batch.A$Yield)
sd(batch.B$Yield)
sd(batch.C$Yield)#Select largest and smallest and test on next line
var.test(batch.A$Yield,batch.B$Yield)

sd(operator.O1$Yield)
sd(operator.O2$Yield)
sd(operator.O3$Yield)#Select largest and smallest and test on next line
var.test(operator.O2$Yield,operator.O3$Yield)

# Unbalanced
# (1) Reduced statistical power.
# (2) Reduced robustness to unequal variance.

############################
#Test for Normality
############################
shapiro.test(batch.A$Yield)
shapiro.test(batch.B$Yield)
shapiro.test(batch.C$Yield)

par(mfrow = c(1,2))
hist(batch.A$Yield,main = "Histogram of Batch A Yield",xlab = "Batch A Yield");qqnorm(batch.A$Yield);qqline(batch.A$Yield)
hist(batch.B$Yield,main = "Histogram of Batch B Yield",xlab = "Batch B Yield");qqnorm(batch.B$Yield);qqline(batch.B$Yield)
hist(batch.C$Yield,main = "Histogram of Batch C Yield",xlab = "Batch C Yield");qqnorm(batch.C$Yield);qqline(batch.C$Yield)

shapiro.test(operator.O1$Yield)
shapiro.test(operator.O2$Yield)
shapiro.test(operator.O3$Yield)

hist(operator.O1$Yield,main = "Histogram of Operator 1 Yield",xlab = "Operator 1 Yield");qqnorm(operator.O1$Yield);qqline(operator.O1$Yield)
hist(operator.O2$Yield,main = "Histogram of Operator 2 Yield",xlab = "Operator 2 Yield");qqnorm(operator.O2$Yield);qqline(operator.O2$Yield)
hist(operator.O3$Yield,main = "Histogram of Operator 3 Yield",xlab = "Operator 3 Yield");qqnorm(operator.O3$Yield);qqline(operator.O3$Yield)

shapiro.test(data$Yield)
shapiro.test(data$Temp)
shapiro.test(data$Pressure)
shapiro.test(data$ReactionTime)
shapiro.test(data$CatalystConc)
shapiro.test(data$StirRate)

############################
#Test for Outliers
############################
grubbs.test(data$Yield)
grubbs.test(data$Temp)
grubbs.test(data$Pressure)
grubbs.test(data$ReactionTime)
grubbs.test(data$CatalystConc)
grubbs.test(data$StirRate)

grubbs.test(batch.A$Yield)
grubbs.test(batch.B$Yield)
grubbs.test(batch.C$Yield)

grubbs.test(operator.O1$Yield)
grubbs.test(operator.O2$Yield)
grubbs.test(operator.O3$Yield)

############################
# ANCOVA Temperature and Batchtype
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ Temp + BatchType + Temp:BatchType, data = data)

# Reduced Model (without interaction)
model.2 = lm (Yield ~ Temp + BatchType, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.8167 -> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ Temp, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.2755 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA Pressure and Batchtype
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ Pressure + BatchType + Pressure:BatchType, data = data)

#ancova
model.2 = lm (Yield ~ Pressure + BatchType, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.6646-> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ Pressure, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.4029 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA ReactionTime and Batchtype
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ ReactionTime + BatchType + ReactionTime:BatchType, data = data)

#ancova
model.2 = lm (Yield ~ ReactionTime + BatchType, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.7207-> fail toreject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ ReactionTime, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.3953 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA CatalystConc and Batchtype
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ CatalystConc + BatchType + CatalystConc:BatchType, data = data)

#ancova
model.2 = lm (Yield ~ CatalystConc + BatchType, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.8037-> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ CatalystConc, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.4169 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA StirRate and Batchtype
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ StirRate + BatchType + StirRate:BatchType, data = data)

#ancova
model.2 = lm (Yield ~ StirRate + BatchType, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.6109-> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ StirRate, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.4552 -> fail to reject Temp is significant, Cannot develop ANCOVA model


############################
############################


############################
# ANCOVA Temperature and Operator
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ Temp + Operator + Temp:Operator, data = data)

#ancova
model.2 = lm (Yield ~ Temp + Operator, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.6143 -> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ Temp, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.449 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA Pressure and Operator
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ Pressure + Operator + Pressure:Operator, data = data)

#ancova
model.2 = lm (Yield ~ Pressure + Operator, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.4824-> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ Pressure, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.2091 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA ReactionTime and Operator
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ ReactionTime + Operator + ReactionTime:Operator, data = data)

#ancova
model.2 = lm (Yield ~ ReactionTime + Operator, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.298-> fail toreject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ ReactionTime, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.2031 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA CatalystConc and Operator
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ CatalystConc + Operator + CatalystConc:Operator, data = data)

#ancova
model.2 = lm (Yield ~ CatalystConc + Operator, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.2139-> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ CatalystConc, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.1712 -> fail to reject Temp is significant, Cannot develop ANCOVA model

############################
############################

############################
# ANCOVA StirRate and Operator
############################

############################
# Testing for interaction effect significance
############################

#generalized model
model.1 = lm (Yield ~ StirRate + Operator + StirRate:Operator, data = data)

#ancova
model.2 = lm (Yield ~ StirRate + Operator, data = data)

#general linear F test
anova(model.1,model.2) # Pvalue: 0.9002-> fail to reject Interaction effect insignificance

############################
# Testing for Categorical main effect
############################

#reduced regression model
model.3 = lm (Yield ~ StirRate, data = data)

#general linear F test
anova(model.2,model.3) # Pvalue: 0.1432 -> fail to reject Temp is significant, Cannot develop ANCOVA model

