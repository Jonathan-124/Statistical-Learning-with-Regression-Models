library(dplyr)
library(tidyverse)
library(car)
library(leaps)
library(AER) # For checking dispersion

#################################
# DATA IMPORT AND PREPROCESSING
#################################

# Reading in the data
df <- read.table("controllers.dat")
colnames(df)<-c("experience","age","errors","size")

# Turning categorical variables into factors
df$experience <- factor(df$experience, levels=c(1,2,3,4,5,6),
                       labels=c("<= 3 years", "4-9 years", "10-14 years", "15-19 years", "20-24 years", ">= 25 years"))
df$experience <-relevel(df$experience, ref="20-24 years") # setting experience=5 as baseline as required

df$age <- factor(df$age, levels=c(1,2),labels=c("<= 55 years", ">= 56 years"))


#################################
# Model Construction
#################################

#######
# model1
#######

# Constructing glm poisson model
# Error rate as the response (offset with log(size))
# Experience, age as covariates
model1 <- glm(errors ~ experience + age, 
              family = "poisson", 
              data = df,
              offset = log(size),
              x=TRUE
              )
summary(model1)

# Hypothesis testing for equidispersion (poisson) or overdispersion (negative binomial)
dispersiontest(model1, alternative="two.sided")

# Fail to reject null Hypothesis of dispersion==1
# Equidispersion model OK, use poisson family for model1

#######
# model2
#######

# model2 with just experience as covariate
model2 <- glm(errors ~ experience, 
              family = "poisson", 
              data = df,
              offset = log(size),
              x = TRUE
)
summary(model2)

# Hypothesis testing for equidispersion (poisson) or overdispersion (negative binomial)
dispersiontest(model2, alternative="two.sided")

# Fail to reject null Hypothesis of dispersion==1
# Equidispersion model OK, use poisson family for model2

#######
# model3
#######

# model3 with just age as covariate
model3 <- glm(errors ~ age, 
              family = "poisson", 
              data = df,
              offset = log(size)
)
summary(model3)

# Hypothesis testing for equidispersion (poisson) or overdispersion (negative binomial)
dispersiontest(model3, alternative="two.sided")

# Fail to reject null Hypothesis of dispersion==1
# Equidispersion model OK, use poisson family for model3


#################################
# Model evaluation and comparison
#################################

# Checking whether the deviance of the model1 is significantly different
# from the two reduced models

anova(model2, model1)
anova(model3, model1)

# Reduced model model2 has deviance not significantly different from model1
# Choose model2 (only has experience)

################################
# model2 detailed look
################################
beta <- model2$coefficients  # coefficients for beta

design <- model2$x   # extract the design matrix 

df$est_rate <- exp(design%*%beta) # predicted rates
df$obs_rate <- df$errors/df$size

plot(df$est_rate[df$age == "<= 55 years" & df$experience == "<= 3 years"], df$obs_rate[df$age == "<= 55 years" & df$experience == "<= 3 years"],xlab="estimated rates",ylab="observed rates", xlim=c(0, 0.08), ylim=c(0, 0.08), main="Observed Error Rates vs. Estimated Error Rates", col="blue")
points(df$est_rate[df$age == "<= 55 years" & df$experience == "4-9 years"], df$obs_rate[df$age == "<= 55 years" & df$experience == "4-9 years"],xlab="estimated rates",ylab="observed rates", pch=0, col="blue")
points(df$est_rate[df$age == "<= 55 years" & df$experience == "10-14 years"], df$obs_rate[df$age == "<= 55 years" & df$experience == "10-14 years"],xlab="estimated rates",ylab="observed rates", pch=2, col="blue")
points(df$est_rate[df$age == "<= 55 years" & df$experience == "15-19 years"], df$obs_rate[df$age == "<= 55 years" & df$experience == "15-19 years"],xlab="estimated rates",ylab="observed rates", pch=3, col="blue")
points(df$est_rate[df$age == "<= 55 years" & df$experience == "20-24 years"], df$obs_rate[df$age == "<= 55 years" & df$experience == "20-24 years"],xlab="estimated rates",ylab="observed rates", pch=4, col="blue")
points(df$est_rate[df$age == "<= 55 years" & df$experience == ">= 25 years"], df$obs_rate[df$age == "<= 55 years" & df$experience == ">= 25 years"],xlab="estimated rates",ylab="observed rates", pch=8, col="blue")

points(df$est_rate[df$age == ">= 56 years" & df$experience == "<= 3 years"], df$obs_rate[df$age == ">= 56 years" & df$experience == "<= 3 years"],xlab="estimated rates",ylab="observed rates", col="red")
points(df$est_rate[df$age == ">= 56 years" & df$experience == "4-9 years"], df$obs_rate[df$age == ">= 56 years" & df$experience == "4-9 years"],xlab="estimated rates",ylab="observed rates", pch=0, col="red")
points(df$est_rate[df$age == ">= 56 years" & df$experience == "10-14 years"], df$obs_rate[df$age == ">= 56 years" & df$experience == "10-14 years"],xlab="estimated rates",ylab="observed rates", pch=2, col="red")
points(df$est_rate[df$age == ">= 56 years" & df$experience == "15-19 years"], df$obs_rate[df$age == ">= 56 years" & df$experience == "15-19 years"],xlab="estimated rates",ylab="observed rates", pch=3, col="red")
points(df$est_rate[df$age == ">= 56 years" & df$experience == "20-24 years"], df$obs_rate[df$age == ">= 56 years" & df$experience == "20-24 years"],xlab="estimated rates",ylab="observed rates", pch=4, col="red")
points(df$est_rate[df$age == ">= 56 years" & df$experience == ">= 25 years"], df$obs_rate[df$age == ">= 56 years" & df$experience == ">= 25 years"],xlab="estimated rates",ylab="observed rates", pch=8, col="red")

legend("topleft", title="Experience", c("<= 3 years", "4-9 years", "10-14 years", "15-19 years", "20-24 years", ">=25 years"),
       pch=c(1, 0, 2, 3, 4, 8), cex=0.6)
legend(x=-0.0032, y=0.05, title="Age", c("<=55 years", ">=56 years"),
       pch=c(1,1), col=c("blue", "red"), cex=0.6)

abline(0,1)  # line with slope=1, just to check that observed and predicted rates are similar

summary(lm(obs_rate ~ est_rate))
# Visually the fit looks okay, adjR^2 of 0.398 which is not the best
# Interesting pattern when looking at the two categorical levels for age
# perhaps this is why taking away age from the model was okay


### Looking at confidence intervals for the estimated error rate for ATCs

### ATCs with 20 - 24 years of experience (baseline)
se_b0 <- sqrt(summary(model2)$cov.scaled[1,1])

# Confidence interval for the linear predictor
ci_b0_lo <- beta[1]-1.96*se_b0
ci_b0_hi <- beta[1]+1.96*se_b0

# Transform into interval for mu_i:
cimu_b0_lo<-exp(ci_b0_lo)
cimu_b0_hi<-exp(ci_b0_hi)

#[0.05463738 , 0.06747546]

### ATCs with 10 - 14 years of experience

se_b3 <- sqrt(summary(model2)$cov.scaled[4,4])
cov_b0b3 <- summary(model2)$cov.scaled[1,4]

se_b0b3 <- sqrt(se_b0^2 + se_b3^2 + 2*cov_b0b3)

# Confidence interval for the linear predictor
ci_b0b3_lo <- beta[1]+beta[4]-1.96*se_b0b3  
ci_b0b3_hi <- beta[1]+beta[4]+1.96*se_b0b3  

# Transform into interval for mu_i:
cimu_b0b3_lo<-exp(ci_b0b3_lo)
cimu_b0b3_hi<-exp(ci_b0b3_hi)

#[0.06658807, 0.07481626]

### ATCs with <=3 years of experience

se_b1 <- sqrt(summary(model2)$cov.scaled[2,2])
cov_b0b1 <- summary(model2)$cov.scaled[1,2]

se_b0b1 <- sqrt(se_b0^2 + se_b1^2 + 2*cov_b0b1)

# Confidence interval for the linear predictor
ci_b0b1_lo <- beta[1]+beta[2]-1.96*se_b0b1
ci_b0b1_hi <- beta[1]+beta[2]+1.96*se_b0b1

# Transform into interval for mu_i:
cimu_b0b1_lo<-exp(ci_b0b1_lo)
cimu_b0b1_hi<-exp(ci_b0b1_hi)

# [0.009784287, 0.01722877]