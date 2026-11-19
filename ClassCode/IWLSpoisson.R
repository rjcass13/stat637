#######################
# IWLS applied to Poisson regression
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

#Most general version
#IWLS Loop 
while(diff>epsilon){

  #Z and W as general as possible
  mui <- exp(X%*%b) 
  varyi <- mui
  gprimemui <- 1/mui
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

## All pieces in terms of b
b0 <- 0
b1 <- 0
b <- c(b0, b1)
epsilon <- .00001 
diff <- 1
iter <- 0
#IWLS Loop 
while(diff>epsilon){

  #Z and W as general as possible
  #mui <- exp(X%*%b) 
  #varyi <- exp(X%*%b)
  #gprimemui <- exp(-X%*%b)
  z <- X%*%b + (y-exp(X%*%b))*exp(-X%*%b)
  W <- diag(c(1/(exp(X%*%b)*exp(-2*X%*%b))))
  
  b <- solve(t(X)%*%W%*%X)%*%t(X)%*%W%*%z
  diff <- (b[1]-b0)^2 + (b[2]-b1)^2
  b0 <- b[1]
  b1 <- b[2]
  iter <- iter + 1
  print(paste("Iteration: ", iter))
  print(paste("Estimate: ", b))
  
}


#Compare to glm
summary(glm(y~temp, family="poisson"))

