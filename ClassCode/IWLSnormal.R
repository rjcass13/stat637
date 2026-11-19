#######################
# IWLS applied to normal linear regression
# Adapted from in-class logistic IWLS code
#######################

library(faraway) #Load package for the data
data(orings)
y <- orings$damage #define a generic response vector "y"
y[which(orings$damage>0)] <- 1 #1 if any of the o-rings failed
temp <- orings$temp #easier to write "temp" #single covariate
X <- cbind(rep(1, length(temp)), temp) #X matrix

#Starting values for IWLS
b0 <- 0
b1 <- 0
b <- c(b0, b1)
epsilon <- .00001 
diff <- 1
iter <- 0

#IWLS Loop 
while(diff>epsilon){
	sigma2 <- 1
	
  #Z and W as general as possible
  mui <- X%*%b 
  varyi <- sigma2 #mean((mui - y)^2)/(length(mui)-2) 
  gprimemui <- rep(1, length(mui))
  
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


## Each term written in terms of b
b0 <- 0
b1 <- 0
b <- c(b0, b1)
epsilon <- .00001 
diff <- 1
iter <- 0

#IWLS Loop 
while(diff>epsilon){

	sigma2 <- 1
  #Z and W as general as possible
  #mui <- X%*%b 
  #varyi <- sigma2 #mean((mui - y)^2)/(length(mui)-2)  #true estimate of sigma2; we assume sigma2 is 1 for now
  #gprimemui <- rep(1, length(mui))
  z <- X%*%b + (y-X%*%b)
  W <- diag(rep(1/(sigma2), length(y)))
  
  b <- solve(t(X)%*%W%*%X)%*%t(X)%*%W%*%z
  diff <- (b[1]-b0)^2 + (b[2]-b1)^2
  b0 <- b[1]
  b1 <- b[2]
  iter <- iter + 1
  print(paste("Iteration: ", iter))
  print(paste("Estimate: ", b))
  
}

#Compare to glm
summary(glm(y~temp))
summary(lm(y~temp))


##############
# Inference for beta
##############

#Update mui with the final estimate of beta
mui <- X%*%b

#Note: For estimation, we used sigma2=1.  If you do that for the covariance, then you'll get the "unscaled" variance
varyi <- 1
W <- diag(c(1/(varyi*gprimemui^2)))
J <- t(X)%*%W%*%X
cov.beta <- solve(J)
cov.beta

#compare to the "unscaled" covariance from the glm  
# (when the likelihood is a single-parameter member of the exponential family, the scaled and unscaled covariances will be the same)
summary(glm(y~temp))$cov.unscaled

#However, if we use the "correct" value for our sigma2 estimate, then we get the "correct" covariance for beta
# (We'll learn why a glm uses this estimate in class later...so don't worry about knowing this for now, just use it as given)
varyi <- sum((mui - y)^2)/(length(mui)-2) #chi-sq statistic divided by sample size - number of parameters fit
gprimemui <- rep(1, length(mui))
W <- diag(c(1/(varyi*gprimemui^2)))
J <- t(X)%*%W%*%X
cov.beta <- solve(J)
cov.beta

#compare covariance to glm
summary(glm(y~temp))$cov.scaled

#create our own summary table
data.frame(estimates=b, se=sqrt(diag(cov.beta)), z=b/sqrt(diag(cov.beta)), pval=2*pnorm(abs(b/sqrt(diag(cov.beta))), lower.tail=F))

#compare to glm
summary(glm(y~temp))

##############
# Model Inference 
##############

#####
#First type: Does our model fit as well as the saturated model?

## For the "null" model (intercept-only)
b0 <- coef(glm(y~1)) #just get estimate of beta-hat from glm
mui <- rep(b0, length(y))

#Note that glm uses variance of the normal distribution as a "dispersion" parameter that we will learn more about later. Thus,
# glm computes and reports the deviance using variance=1:
D0 <- 2*sum(dnorm(y, y, 1, log=T)-dnorm(y, mui, 1, log=T))  
# true D0 is (using the variance when the model was fit with temperature)
D0.actual <- 2*sum(dnorm(y, y, sqrt(varyi), log=T)-dnorm(y, mui, sqrt(varyi), log=T))
# and notice this is the same as
D0/sqrt(varyi)


#p-value or critical value
pchisq(D0, length(y)-1, lower.tail=F) #p-value using reported D0
#Actual p-value for the test comparing the intercep-only model to the saturated model would use the variance from the intercept-only model.  Here I'm just using the variance from the model with temperature to be able to use this to compare the intercept-only model to the model with temperature.   
pchisq(D0.actual, length(y)-1, lower.tail=F)
qchisq(.95, length(y)-1) #critical value for the actual ("scaled") D0

#Compare to glm
summary(glm(y~1, family='binomial'))

## For the model with temperature
mui <- X%*%b #most up-to-date values of mu
#Again, glm reports D using variance=1 for normal likelihood
D <- 2*sum(dnorm(y, y, 1, log=T)-dnorm(y, mui, 1, log=T)) 
#actual deviance is
D.actual <- 2*sum(dnorm(y, y, sqrt(varyi), log=T)-dnorm(y, mui, sqrt(varyi), log=T)) 
# which matches
D/varyi

#p-value or critical value
pchisq(D, length(y)-2, lower.tail=F) #p-value when use var=1
pchisq(D.actual, length(y)-2, lower.tail=F) #actual p-value
qchisq(.95, length(y)-2) #critical value for the actual deviance

#Compare to glm
summary(glm(y~temp))


#####
# Second type: Does our model fit better than the null model? 

deltaD <- D0 - D
deltaD.actual <- D0.actual - D.actual
deltaD/varyi #again, notice the scaled deltaD is the same as the actual deltaD using the correct variance

#p-value or critical value
#should use "actual" differences in deviances to compute the p-value: 
pchisq(deltaD.actual, 2-1, lower.tail=F) #p-value
qchisq(.95, 2-1) #critical value

#Compare to glm
anova(glm(y~temp), test='Chisq')

#### 
# Predicted values
# For the normal likelihood with the identity link, all the versions of fitted/predicted values will be the same
# For other links, be aware that the predicted values will be different
mod.glm <- glm(y~temp, family=gaussian)

#Predict mu = g^{-1}(X%*%beta)
muhat1 <- fitted(mod.glm)
muhat2 <- predict(mod.glm, type="response")

#Predict eta = X%*%beta
etahat <- predict(mod.glm, type="link")


#####
# Residuals
mod.glm <- glm(y~temp, family=gaussian)

# Pearson residuals
pearson.glm <- residuals(mod.glm, type = "pearson")
pearson.code <- (y - mui)/sqrt(1) #For the Gaussian distribution, it again uses "sigma2=1" here.  
head(cbind(pearson.glm, pearson.code))


# Deviance residuals
deviance.glm <- residuals(mod.glm) #deviance residuals are the default, but you can also specify residuals="deviance"
deviance.code <- sign(y - mui)*sqrt(2*(dnorm(y, mean=y, sd=1, log=T) - dnorm(y, mean=mui, sd=1, log=T)))
head(cbind(deviance.glm, deviance.code))

#Standardized pearson and devaince
sdeviance.glm <- residuals(mod.glm)/sqrt(1-hatvalues(mod.glm))
spearson.glm <- residuals(mod.glm, type="pearson")/sqrt(1-hatvalues(mod.glm))
H.code <- sqrt(W)%*%X%*%solve(t(X)%*%W%*%X)%*%t(X)%*%sqrt(W)
sdeviance.code <- deviance.code/sqrt(1-diag(H.code))
spearson.code <- pearson.code/sqrt(1-diag(H.code))
head(cbind(sdeviance.glm, sdeviance.code, spearson.glm, spearson.code)) #Note that the pearson and deviance are the same because the structure of the normal likelihood matches (y-mui); this will not be the case for other likelihoods

#Working residuals
working.glm <- residuals(mod.glm, type="working")
working.code <- (y-mui)*gprimemui
head(cbind(working.glm, working.code))

