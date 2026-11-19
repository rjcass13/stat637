library(geepack)
library(tidyverse)


#This is a subset of the GSS survey panel years 2010, 2012, and 2014
#I used this resource to gather and understand the data: https://kjhealy.github.io/gssr/

#Load the subset of data
load(url('https://byu.box.com/shared/static/q76h0adlsxaage90fsdyg21sjhlws8ab.rdata'))

#First, take a look at the structure of the data
head(dat2)
#firstid: respondent's unique ID number
#wave: the survey wave; 1 (indicates year 2010), 2 (indicates year 2012), or 3 (indicates year 2014)
#age: self explanatory
#attend: how often the respondent attends religious services (descriptive responses)
#degree: highest degree obtained (descriptive responses)
#earnrs: number of earners in the household (earned any money from any employment)
#gender1: descriptive responses
#income: total household income before taxes from all sources; binned responses replaced with middle value; highest value is $25k or greater, which is represented by 30000
#marital: four categories (descriptive responses)
#partyid: categories, near likert scale (descriptive responses)
#male: indicator variable (T/F; should map to gender1)
#married: indicator variable married or not (T/F)
#democrat: indicator variable (T/F; any level of democrat or not)
#bs: indicator variable (T/F; at least a bachelor's degree or not)


##################
# GROUP 1: Binomial GEE
# Dallin, Andrew, Nathan, Caleb, Anna, Jarom
# Understand variables associated with a respondent's marital status
# Married or not as response variable
##################

#Note that usually we would conduct some EDA with 
# covariates and the response variables.
# To save time, we are excluding that important part 
# of the process, but you should be sure to do that 
# in your own analyses, just not this one.

#I decided to include an age^2 variable as I expect 
# a quadratic relationship between age and marital status
dat2$age2 <- dat2$age^2
#There may be other covariates that have a quadratic (or other) 
#relationship with marital status. (Can look into these later.)

#Decide which correlation structure is best
mod.exch <- geeglm(married~income+age+age2+attend+bs+earnrs+male+democrat, data=dat2, id=firstid, family=binomial, corstr="exchangeable")
mod.ar1 <- geeglm(married~income+age+age2+attend+bs+earnrs+male+democrat, data=dat2, id=firstid, family=binomial, corstr="ar1")
mod.unst <- geeglm(married~income+age+age2+attend+bs+earnrs+male+democrat, data=dat2, id=firstid, family=binomial, corstr="unstructured")

summary(mod.exch)
summary(mod.ar1)
summary(mod.unst)

#QICC is a quasi-likelihood information criterion for correlated data
QIC(mod.exch)
QIC(mod.ar1)
QIC(mod.unst)

#Once you decide on the most appropriate correlation structure, 
#interpret coefficients and covariate/response variable relationships: 


#If you have time, consider doing variable selection (accounting for dependence)
#Note that in the social sciences, we often include demographic covariates even when they are not "statistically significant" because they are important for understanding the population.



##################
# GROUP 2: Poisson GEE
# Bracken, Tyler, Brylee, Brett, Shae, RJ
# Understand variables associated with a respondent's household income
# Income (capped at >25k) as a response variable
##################

#Note that usually we would conduct some EDA with 
#covariates and the response variables.
#To save time, we are excluding that important part 
# of the process, but you should be sure to do that 
# in your own analyses, just not this one.

#I decided to include an age^2 variable as I wondered if 
# a quadratic relationship between age and income was present
dat2$age2 <- dat2$age^2
#There may be other covariates that have a quadratic (or other) 
#relationship with income. (Can look into these later.)

imod.exch <- geeglm(income~married+age+age2+attend+bs+earnrs+male+democrat, data=dat2, id=firstid, family=poisson, corstr="exchangeable")
imod.ar1 <- geeglm(income~married+age+age2+attend+bs+earnrs+male+democrat, data=dat2, id=firstid, family=poisson, corstr="ar1")
imod.unst <- geeglm(income~married+age+age2+attend+bs+earnrs+male+democrat, data=dat2, id=firstid, family=poisson, corstr="unstructured")

summary(imod.exch)
summary(imod.ar1)
summary(imod.unst)

#Once you decide on the most appropriate correlation structure, 
#interpret coefficients and covariate/response variable relationships: 


#If you have time, consider doing variable selection (accounting for dependence)
#Note that in the social sciences, we often include demographic covariates even 
#when they are not "statistically significant" because they are important for understanding the population.



###############
# Future Analyses: GLMM's
###############

library(lme4)
mod1 <- glmer(income~scale(age)+(1|firstid)+(1|wave), data=dat2, family=poisson)
mod2 <- glmer(income~scale(age)+scale(earnrs)+(1|firstid)+(1|wave), data=dat2, family=poisson)