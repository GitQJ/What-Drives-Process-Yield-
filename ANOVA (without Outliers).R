library(ggplot2)
library(dplyr)
# install.packages('outliers')
library(outliers)

# ANOVA
############################
#Get Data Into R
############################

data <- read.csv("~/Desktop/Hdip Data Science and Analytics/Year 1/Semester 3/STAT8011 - Regression Analysis/Assignment/Assignment Data.csv")

# Boxplots of the dependent variable and each categories
ggplot(data, aes(x=BatchType, y=Yield)) + 
  geom_boxplot()

ggplot(data, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

ggplot(data, aes(x=BatchType, y=Yield,colour = Operator)) + 
  geom_boxplot()

############################
# One way Anova - Batch
############################

############################
# Subsetting according to Batches and removing outliers
############################

batch.A <- data %>%
  filter(BatchType=="A")

Q <- quantile(batch.A$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(batch.A$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
eliminated.A<- subset(batch.A, batch.A$Yield > (Q[1] - 1.5*iqr) & batch.A$Yield < (Q[2]+1.5*iqr))

ggplot(eliminated.A, aes(x=BatchType, y=Yield)) + 
  geom_boxplot()

batch.B <- data %>%
  filter(BatchType=="B")

Q <- quantile(batch.B$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(batch.B$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
eliminated.B<- subset(batch.B, batch.B$Yield > (Q[1] - 1.5*iqr) & batch.B$Yield < (Q[2]+1.5*iqr))

ggplot(eliminated.B, aes(x=BatchType, y=Yield)) + 
  geom_boxplot()

batch.C <- data %>%
  filter(BatchType=="C")

Q <- quantile(batch.C$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(batch.C$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
eliminated.C<- subset(batch.C, batch.C$Yield > (Q[1] - 1.5*iqr) & batch.C$Yield < (Q[2]+1.5*iqr))

ggplot(eliminated.C, aes(x=BatchType, y=Yield)) + 
  geom_boxplot()

grubbs.test(eliminated.A$Yield)
grubbs.test(eliminated.B$Yield)
grubbs.test(eliminated.C$Yield)

# Unbalanced
# (1) Reduced statistical power.
# (2) Reduced robustness to unequal variance.

############################
#Produce Histograms of our Data
############################

par(mfrow = c(1,2))
hist(eliminated.A$Yield,main = "Histogram of Batch A Yield",xlab = "Batch A Yield");qqnorm(eliminated.A$Yield);qqline(eliminated.A$Yield)
hist(eliminated.B$Yield,main = "Histogram of Batch B Yield",xlab = "Batch B Yield");qqnorm(eliminated.B$Yield);qqline(eliminated.B$Yield)
hist(eliminated.C$Yield,main = "Histogram of Batch C Yield",xlab = "Batch C Yield");qqnorm(eliminated.C$Yield);qqline(eliminated.C$Yield)

############################
#Test for Normality
############################
shapiro.test(eliminated.A$Yield)
shapiro.test(eliminated.B$Yield)
shapiro.test(eliminated.C$Yield)

############################
#Produce Means of our Data
############################
mean(eliminated.A$Yield)
mean(eliminated.B$Yield)
mean(eliminated.C$Yield)

############################
#Test for Equal Variance
############################
sd(eliminated.A$Yield)
sd(eliminated.B$Yield)
sd(eliminated.C$Yield)#Select largest and smallest and test on next line
var.test(eliminated.B$Yield,eliminated.A$Yield) # p-value = 0.05432 -> not enough evidence to reject equal variance but very close

############################
#Make a data frame for aov()
############################
eliminated<- rbind(eliminated.A,eliminated.B,eliminated.C)

new.data=data.frame(c(eliminated$Yield),
                    c(eliminated$BatchType))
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
# Subsetting according to Operators and removing outliers
############################

operator.O1 <- data %>%
  filter(Operator=="O1")

Q <- quantile(operator.O1$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(operator.O1$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
eliminated.01<- subset(operator.O1, operator.O1$Yield > (Q[1] - 1.5*iqr) & operator.O1$Yield < (Q[2]+1.5*iqr))

ggplot(eliminated.01, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

operator.O2 <- data %>%
  filter(Operator=="O2")

Q <- quantile(operator.O2$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(operator.O2$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
eliminated.02<- subset(operator.O2, operator.O2$Yield > (Q[1] - 1.5*iqr) & operator.O2$Yield < (Q[2]+1.5*iqr))

ggplot(eliminated.02, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

operator.O3 <- data %>%
  filter(Operator=="O3")

Q <- quantile(operator.O3$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(operator.O3$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
eliminated.03<- subset(operator.O3, operator.O3$Yield > (Q[1] - 1.5*iqr) & operator.O3$Yield < (Q[2]+1.5*iqr))

ggplot(eliminated.03, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

grubbs.test(eliminated.01$Yield)
grubbs.test(eliminated.02$Yield)
grubbs.test(eliminated.03$Yield)

# Unbalanced
# (1) Reduced statistical power.
# (2) Reduced robustness to unequal variance.

############################
#Produce Histograms of our Data
############################

par(mfrow = c(1,2))
hist(eliminated.01$Yield,main = "Histogram of Operator 1 Yield",xlab = "Operator 1 Yield");qqnorm(eliminated.01$Yield);qqline(eliminated.01$Yield)
hist(eliminated.02$Yield,main = "Histogram of Operator 2 Yield",xlab = "Operator 2 Yield");qqnorm(eliminated.02$Yield);qqline(eliminated.02$Yield)
hist(eliminated.03$Yield,main = "Histogram of Operator 3 Yield",xlab = "Operator 3 Yield");qqnorm(eliminated.03$Yield);qqline(eliminated.03$Yield)

############################
#Test for Normality
############################
shapiro.test(eliminated.01$Yield)
shapiro.test(eliminated.02$Yield)
shapiro.test(eliminated.03$Yield)

############################
#Produce Means of our Data
############################
mean(eliminated.01$Yield)
mean(eliminated.02$Yield)
mean(eliminated.03$Yield)

############################
#Test for Equal Variance
############################
sd(eliminated.01$Yield)
sd(eliminated.02$Yield)
sd(eliminated.03$Yield)#Select largest and smallest and test on next line
var.test(eliminated.02$Yield,eliminated.03$Yield) #  p-value = 0.001599 -> we are rejecting equal variance

############################
#Make a data frame for aov()
############################
new.data2=data.frame(c(data$Yield),
                    c(data$Operator))
names(new.data2)=c("Yield", "Operator")#rename column heading to be less awful


############################
#Implement ANOVA
############################
oneway.test(Yield~Operator,data=new.data2,var.equal = FALSE) # No difference (Pvalue = 0.1992)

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

Q <- quantile(A.O1$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(A.O1$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
A.O1<- subset(A.O1, A.O1$Yield > (Q[1] - 1.5*iqr) & A.O1$Yield < (Q[2]+1.5*iqr))

ggplot(A.O1, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

A.O2 <- data %>%
  filter(BatchType=="A") %>%
  filter(Operator=="O2")

Q <- quantile(A.O2$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(A.O2$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
A.O2<- subset(A.O2, A.O2$Yield > (Q[1] - 1.5*iqr) & A.O2$Yield < (Q[2]+1.5*iqr))

ggplot(A.O2, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

A.O3 <- data %>%
  filter(BatchType=="A") %>%
  filter(Operator=="O3")

Q <- quantile(A.O3$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(A.O3$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
A.O3<- subset(A.O3, A.O3$Yield > (Q[1] - 1.5*iqr) & A.O3$Yield < (Q[2]+1.5*iqr))

ggplot(A.O3, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

Q <- quantile(A.O3$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(A.O3$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
A.O3<- subset(A.O3, A.O3$Yield > (Q[1] - 1.5*iqr) & A.O3$Yield < (Q[2]+1.5*iqr))

ggplot(A.O3, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

B.O1 <- data %>%
  filter(BatchType=="B" )%>%
  filter(Operator=="O1")

B.O2 <- data %>%
  filter(BatchType=="B") %>%
  filter(Operator=="O2")

Q <- quantile(B.O2$Yield, probs=c(.25, .75), na.rm = FALSE)
iqr <- IQR(B.O2$Yield)
up <-  Q[2]+1.5*iqr # Upper Range  
low<- Q[1]-1.5*iqr # Lower Range
B.O2<- subset(B.O2, B.O2$Yield > (Q[1] - 1.5*iqr) & B.O2$Yield < (Q[2]+1.5*iqr))

ggplot(B.O2, aes(x=Operator, y=Yield)) + 
  geom_boxplot()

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

grubbs.test(A.O1$Yield)
grubbs.test(A.O2$Yield)
grubbs.test(A.O3$Yield)
grubbs.test(B.O1$Yield)
grubbs.test(B.O2$Yield)
grubbs.test(B.O3$Yield)
grubbs.test(C.O1$Yield)
grubbs.test(C.O2$Yield)
grubbs.test(C.O3$Yield)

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
# Two-way Anova Batch-Operator
############################

new.data3=data.frame(c(data$Yield),
                     c(data$BatchType),
                     c(data$Operator))
names(new.data3)=c("Yield","BatchType","Operator")#rename column heading to be less awful



############################
#Implement ANOVA
############################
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

ART.data <- rbind(A.O1,A.O2,A.O3,B.O1,B.O2,B.O3,C.O1,C.O2,C.O3)

# Convert factors to factor type
ART.data$BatchType <- as.factor(ART.data$BatchType)
ART.data$Operator <- as.factor(ART.data$Operator)

art_model <- art(Yield ~ BatchType * Operator, data = ART.data)
anova_art <- anova(art_model)
print(anova_art) # Interaction effect

art.con(art_model, "BatchType:Operator", interaction = TRUE)

summary(art_model)

