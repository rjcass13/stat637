#######################
# IWLS applied to logistic regression
# Adapted from in-class logistic IWLS code
#######################

###############
# Data set-up
###############

library(faraway) #Load package for the data
data(orings)
y <- orings$damage #define a generic response vector "y"
y[which(orings$damage>0)] <- 1 #1 if any of the o-rings failed
temp <- orings$temp #easier to write "temp" #single covariate
X <- cbind(rep(1, length(temp)), temp) #X matrix



###############
# Estimate beta
###############

#Starting values for IWLS
b0 <- 0 
b1 <- 0
b <- c(b0, b1)
epsilon <- .00001 
diff <- 1
iter <- 0

#IWLS Loop 
while(diff>epsilon){

  #Z and W as general as possible
  mui <- exp(X%*%b)/(1+exp(X%*%b))
  varyi <- mui*(1-mui)
  gprimemui <- 1/(mui*(1-mui))
  z <- X%*%b + (y-mui)*gprimemui
  W <- diag(c(1/(varyi*gprimemui^2)))
  
  b <- solve(t(X)%*%W%*%X)%*%t(X)%*%W%*%z
  diff <- (b[1]-b0)^2 + (b[2]-b1)^2
  b0 <- b[1]
  b1 <- b[2]
  iter <- iter + 1
  print(paste("Iteration: ", iter))
  print(paste("Estimate: ", b))
}

#Compare to glm
summary(glm(y~temp, family="binomial"))

##############
# Inference for beta
##############

#most up-to-date values for var, mu, etc.
mui <- exp(X%*%b)/(1+exp(X%*%b))
varyi <- mui*(1-mui)
gprimemui <- 1/(mui*(1-mui))
W <- diag(c(1/(varyi*gprimemui^2)))
J <- t(X)%*%W%*%X
cov.beta <- solve(J)
cov.beta

#compare covariance to glm
summary(glm(y~temp, family="binomial"))$cov.scaled

#create our own summary table
data.frame(estimates=b, se=sqrt(diag(cov.beta)), z=b/sqrt(diag(cov.beta)), pval=2*pnorm(abs(b/sqrt(diag(cov.beta))), lower.tail=F))

#compare to glm
summary(glm(y~temp, family="binomial"))

# 95% Confidence Interval for beta_1
b1 + c(-1, 1)*1.96*sqrt(cov.beta[2,2])

##############
# Model Inference 
##############

#####
#First type: Does our model fit as well as the saturated model?

## For the "null" model (intercept-only)
b0 <- coef(glm(y~1, family=binomial)) #just get estimate of beta-hat from glm
mui <- rep(exp(b0)/(1+exp(b0)), length(y))
D0 <- 2*sum(dbinom(y, size=1, prob=y, log=T)-dbinom(y, size=1, prob=mui, log=T)) #2*(log-likelihood of saturated model subtract log-likelihood of model of interest)

#p-value or critical value
pchisq(D0, length(y)-1, lower.tail=F) #p-value
qchisq(.95, length(y)-1) #critical value

#Compare to glm
summary(glm(y~1, family='binomial'))

## For the model with temperature
mui <- exp(X%*%b)/(1+exp(X%*%b)) #most up-to-date values of mu
D <- 2*sum(dbinom(y, size=1, prob=y, log=T)-dbinom(y, size=1, prob=mui, log=T)) #2*(log-likelihood of saturated model subtract log-likelihood of model of interest)

#p-value or critical value
pchisq(D, length(y)-2, lower.tail=F) #p-value
qchisq(.95, length(y)-2) #critical value

#Compare to glm
summary(glm(y~temp, family='binomial'))




#####
# Second type: Does our model fit better than the null model? 

deltaD <- D0 - D

#p-value or critical value
pchisq(deltaD, 2-1, lower.tail=F) #p-value
qchisq(.95, 2-1) #critical value

#Compare to glm
anova(glm(y~temp, family='binomial'))

#############
#Remaining questions: 
# Predictions and residuals?
# Confidence intervals on mu?
# What if we have more than one covariate? 
# What if we have a factor as a covariate? 
