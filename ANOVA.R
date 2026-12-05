library(ggplot2)
library(dplyr)

# ANOVA
############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

# Boxplots of the dependent variable and each categories
ggplot(data, aes(y=Yield)) + 
  geom_boxplot(fill = "chartreuse3")+
  labs(title = "Yield Distribution boxplot")

ggplot(data, aes(x=BatchType, y=Yield)) + 
  geom_boxplot(fill = "darkturquoise")+
  labs(title = "Yield Distribution boxplot per Batch types")

ggplot(data, aes(x=Operator, y=Yield)) + 
  geom_boxplot(fill = "darkorange")+
  labs(title = "Yield Distribution boxplot per Operator")

ggplot(data, aes(x=BatchType, y=Yield,colour = Operator)) + 
  geom_boxplot()+
  labs(title = "Yield Distribution boxplot per Batch Type by Operator")

############################
# One way Anova - Batch
############################

############################
#Produce Histograms of our Data
############################

batch.A <- data %>%
  filter(BatchType=="A")

batch.B <- data %>%
  filter(BatchType=="B")

batch.C <- data %>%
  filter(BatchType=="C")

par(mfrow = c(1,2))
hist(batch.A$Yield,main = "Histogram of Batch A Yield",xlab = "Batch A Yield");qqnorm(batch.A$Yield);qqline(batch.A$Yield)
hist(batch.B$Yield,main = "Histogram of Batch B Yield",xlab = "Batch B Yield");qqnorm(batch.B$Yield);qqline(batch.B$Yield)
hist(batch.C$Yield,main = "Histogram of Batch C Yield",xlab = "Batch C Yield");qqnorm(batch.C$Yield);qqline(batch.C$Yield)

# Unbalanced
# (1) Reduced statistical power.
# (2) Reduced robustness to unequal variance.

############################
#Test for Normality
############################
shapiro.test(batch.A$Yield)
shapiro.test(batch.B$Yield)
shapiro.test(batch.C$Yield)

############################
#Produce Means of our Data
############################
mean(batch.A$Yield)
mean(batch.B$Yield)
mean(batch.C$Yield)

############################
#Test for Equal Variance
############################
sd(batch.A$Yield)
sd(batch.B$Yield)
sd(batch.C$Yield)#Select largest and smallest and test on next line
var.test(batch.A$Yield,batch.B$Yield)

############################
#Make a data frame for aov()
############################
new.data=data.frame(c(data$Yield),
                c(data$BatchType))
names(new.data)=c("Yield", "Batch")#rename column heading to be less awful

############################
#Implement ANOVA
############################
summary(aov(Yield~Batch,data=new.data)) # No difference (Pvalue = 0.413)

############################
#If there is a difference detect where
############################
TukeyHSD(aov(Yield~Batch,data=new.data))

############################
############################
# One way Anova - Operator
############################

############################
#Produce Histograms of our Data
############################

operator.O1 <- data %>%
  filter(Operator=="O1")

operator.O2 <- data %>%
  filter(Operator=="O2")

operator.O3 <- data %>%
  filter(Operator=="O3")

# Unbalanced
# (1) Reduced statistical power.
# (2) Reduced robustness to unequal variance.

hist(operator.O1$Yield,main = "Histogram of Operator 1 Yield",xlab = "Operator 1 Yield");qqnorm(operator.O1$Yield);qqline(operator.O1$Yield)
hist(operator.O2$Yield,main = "Histogram of Operator 2 Yield",xlab = "Operator 2 Yield");qqnorm(operator.O2$Yield);qqline(operator.O2$Yield)
hist(operator.O3$Yield,main = "Histogram of Operator 3 Yield",xlab = "Operator 3 Yield");qqnorm(operator.O3$Yield);qqline(operator.O3$Yield)

############################
#Test for Normality
############################
shapiro.test(operator.O1$Yield)
shapiro.test(operator.O2$Yield)
shapiro.test(operator.O3$Yield)

############################
#Produce Means of our Data
############################
mean(operator.O1$Yield)
mean(operator.O2$Yield)
mean(operator.O3$Yield)

############################
#Test for Equal Variance
############################
sd(operator.O1$Yield)
sd(operator.O2$Yield)
sd(operator.O3$Yield)#Select largest and smallest and test on next line
var.test(operator.O2$Yield,operator.O3$Yield)

############################
#Make a data frame for aov()
############################
new.data2=data.frame(c(data$Yield),
                    c(data$Operator))
names(new.data2)=c("Yield", "Operator")#rename column heading to be less awful



############################
#Implement ANOVA
############################
summary(aov(Yield~Operator,data=new.data2)) # No difference (Pvalue = 0.413)

############################
#If there is a difference detect where
############################
TukeyHSD(aov(Yield~Operator,data=new.data2))

#stack(data.frame(a,b,c,d))# If I need to stack a data frame

############################
############################
# Two way Anova - Batch/Operator
############################

############################
#Produce Histograms of our Data
############################

A.O1 <- data %>%
  filter(BatchType=="A") %>%
  filter(Operator=="O1")

A.O2 <- data %>%
  filter(BatchType=="A") %>%
  filter(Operator=="O2")

A.O3 <- data %>%
  filter(BatchType=="A") %>%
  filter(Operator=="O3")

B.O1 <- data %>%
  filter(BatchType=="B" )%>%
  filter(Operator=="O1")

B.O2 <- data %>%
  filter(BatchType=="B") %>%
  filter(Operator=="O2")

B.O3 <- data %>%
  filter(BatchType=="B") %>%
  filter(Operator=="O3")

C.O1 <- data %>%
  filter(BatchType=="C") %>%
  filter(Operator=="O1")

C.O2 <- data %>%
  filter(BatchType=="C") %>%
  filter(Operator=="O2")

C.O3 <- data %>%
  filter(BatchType=="C") %>%
  filter(Operator=="O3")

# Unbalanced
# (1) Reduced statistical power.
# (2) Reduced robustness to unequal variance.

par(mfrow=c(1,2))
hist(A.O1$Yield,main = "Histogram of Batch A / Operator 1 Yield",xlab = "Batch A / Operator 1 Yield");qqnorm(A.O1$Yield);qqline(A.O1$Yield)
hist(A.O2$Yield,main = "Histogram of Batch A / Operator 2 Yield",xlab = "Batch A / Operator 2 Yield");qqnorm(A.O2$Yield);qqline(A.O2$Yield)
hist(A.O3$Yield,main = "Histogram of Batch A / Operator 3 Yield",xlab = "Batch A / Operator 3 Yield");qqnorm(A.O3$Yield);qqline(A.O3$Yield)

hist(B.O1$Yield,main = "Histogram of Batch B / Operator 1 Yield",xlab = "Batch B / Operator 1 Yield");qqnorm(B.O1$Yield);qqline(B.O1$Yield)
hist(B.O2$Yield,main = "Histogram of Batch B / Operator 2 Yield",xlab = "Batch B / Operator 2 Yield");qqnorm(B.O2$Yield);qqline(B.O2$Yield)
hist(B.O3$Yield,main = "Histogram of Batch B / Operator 3 Yield",xlab = "Batch B / Operator 3 Yield");qqnorm(B.O3$Yield);qqline(B.O3$Yield)

hist(C.O1$Yield,main = "Histogram of Batch C / Operator 1 Yield",xlab = "Batch A / Operator 1 Yield");qqnorm(C.O1$Yield);qqline(C.O1$Yield)
hist(C.O2$Yield,main = "Histogram of Batch C / Operator 2 Yield",xlab = "Batch A / Operator 2 Yield");qqnorm(C.O2$Yield);qqline(C.O2$Yield)
hist(C.O3$Yield,main = "Histogram of Batch C / Operator 3 Yield",xlab = "Batch A / Operator 3 Yield");qqnorm(C.O3$Yield);qqline(C.O3$Yield)

############################
#Produce Means of our Data
############################
mean.A.O1 <- mean(A.O1$Yield)
mean.A.O2 <- mean(A.O2$Yield)
mean.A.O3 <- mean(A.O3$Yield)

mean.B.O1 <- mean(B.O1$Yield)
mean.B.O2 <- mean(B.O2$Yield)
mean.B.O3 <- mean(B.O3$Yield)

mean.C.O1 <- mean(C.O1$Yield)
mean.C.O2 <- mean(C.O2$Yield)
mean.C.O3 <- mean(C.O3$Yield)

mean.df <- data.frame(c("O1","O2","O3"),
                      c(mean.A.O1,mean.B.O1,mean.C.O1),
                     c(mean.A.O2,mean.B.O2,mean.C.O2),
                     c(mean.A.O3,mean.B.O3,mean.C.O3))

names(mean.df) <- c("Batch/Operator","A", "B","C")

interaction.plot(x.factor = data$BatchType, #x-axis variable
                 trace.factor = data$Operator, #variable for lines
                 response = data$Yield, #y-axis variable
                 fun = mean, #metric to plot
                 ylab = "Yield",
                 xlab = "Batch Type",
                 col = c("red", "blue","green"),
                 lty = 1, #line type
                 lwd = 2, #line width
                 trace.label = "Operator")

############################
#Test for Normality
############################
shapiro.test(A.O1$Yield)
shapiro.test(A.O2$Yield)
shapiro.test(A.O3$Yield)

shapiro.test(B.O1$Yield)
shapiro.test(B.O2$Yield)
shapiro.test(B.O3$Yield)

shapiro.test(C.O1$Yield)
shapiro.test(C.O2$Yield) # Not normal
shapiro.test(C.O3$Yield)

############################
#Implement ANOVA
############################

new.data3=data.frame(c(data$Yield),
                     c(data$BatchType),
                     c(data$Operator))
names(new.data3)=c("Yield","BatchType","Operator")#rename column heading to be less awful

summary(aov(Yield~BatchType+Operator,data=new.data3)) # No difference (Pvalue = 0.413)

############################
#If there is a difference detect where
############################
TukeyHSD(aov(Yield~BatchType+Operator,data=new.data3))

############################
# Applying Log transformation
############################

A.O1$logYield <- log(A.O1$Yield)
A.O2$logYield <- log(A.O2$Yield)
A.O3$logYield <- log(A.O3$Yield)

B.O1$logYield <- log(B.O1$Yield)
B.O2$logYield <- log(B.O2$Yield)
B.O3$logYield <- log(B.O3$Yield)

C.O1$logYield <- log(C.O1$Yield)
C.O2$logYield <- log(C.O2$Yield)
C.O3$logYield <- log(C.O3$Yield)

############################
#Test for Normality
############################

shapiro.test(A.O1$logYield)
shapiro.test(A.O2$logYield)
shapiro.test(A.O3$logYield)

shapiro.test(B.O1$logYield)
shapiro.test(B.O2$logYield)
shapiro.test(B.O3$logYield)

shapiro.test(C.O1$logYield)
shapiro.test(C.O2$logYield) # rejecting Normality
shapiro.test(C.O3$logYield)

############################
# Box-Cox transformation using caret package
############################
# install.packages("caret")
library(caret)
bc_trans <- BoxCoxTrans(A.O1$Yield)
transformed_data <- predict(bc_trans, A.O1$Yield)
A.O1$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(A.O2$Yield)
transformed_data <- predict(bc_trans, A.O2$Yield)
A.O2$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(A.O3$Yield)
transformed_data <- predict(bc_trans, A.O3$Yield)
A.O3$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(B.O1$Yield)
transformed_data <- predict(bc_trans, B.O1$Yield)
B.O1$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(B.O2$Yield)
transformed_data <- predict(bc_trans, B.O2$Yield)
B.O2$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(B.O3$Yield)
transformed_data <- predict(bc_trans, B.O3$Yield)
B.O3$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(C.O1$Yield)
transformed_data <- predict(bc_trans, C.O1$Yield)
C.O1$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(C.O2$Yield)
transformed_data <- predict(bc_trans, C.O2$Yield)
C.O2$Box.Cox.Yield <- transformed_data

bc_trans <- BoxCoxTrans(C.O3$Yield)
transformed_data <- predict(bc_trans, C.O3$Yield)
C.O3$Box.Cox.Yield <- transformed_data

############################
#Test for Normality
############################

shapiro.test(A.O1$Box.Cox.Yield)
shapiro.test(A.O2$Box.Cox.Yield)
shapiro.test(A.O3$Box.Cox.Yield)

shapiro.test(B.O1$Box.Cox.Yield)
shapiro.test(B.O2$Box.Cox.Yield)
shapiro.test(B.O3$Box.Cox.Yield)

shapiro.test(C.O1$Box.Cox.Yield)
shapiro.test(C.O2$Box.Cox.Yield) # Rejecting Normality
shapiro.test(C.O3$Box.Cox.Yield)

# Normality assumption not satisfied -> Cannot perform 2 way Anova

############################
# Implementing Aligned Rank Transform (ART) 
############################

# install.packages("ARTool")
library(ARTool)

# Convert factors to factor type
data$BatchType <- as.factor(data$BatchType)
data$Operator <- as.factor(data$Operator)

art_model <- art(Yield ~ BatchType * Operator, data = data)
anova_art <- anova(art_model)
print(anova_art) # No main effect or Interaction effect

