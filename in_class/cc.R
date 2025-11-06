# Thu Oct 16 11:18:45 2025
# 961: multivariate
# Luke Watson

# canonical correlation in class

# load libraries ----------------------------------------------------------

library(tidyverse)
library(GGally)
library(CCA)
library(CCP)

# load data ---------------------------------------------------------------

# find the cca data
cca_data <- read.csv('data/CCA.data.csv')

str(cca_data)

# performance measures of students along with psych measures

# split data into two different sets for canonical corr analysis
psych <- cca_data |> 
  select(1:3)

academics <- cca_data |> 
  select(4:7)

# can view correlations and distributions of vars with ggpairs from ggally
ggpairs(psych)
ggpairs(academics)

# academics appear to be highly intercorrelated, would usually check with vif()

# correlation -------------------------------------------------------------

# run analysis
cc1 <- cc(psych, academics)

# find corr coef
round(cc1$cor, 2)

# find the coef for the canonical covariates (regression weights) for each variable
cc1$xcoef

# find the scores times their weights 
cc1$scores$xscores[1:5,]
cc1$scores$yscores[1:5,]

# see how each var correlates with the canonical covariate X/Y for each set
# useful b/c the b's will be hard to compare given diff units of measurement
cc1$scores$corr.X.xscores # corr of first set with 1st canonical cov
cc1$scores$corr.X.yscores # second set with 1st canonical cov, should be less
cc1$scores$corr.Y.yscores
cc1$scores$corr.Y.yscores


# standardized canonical coef for sets ------------------------------------

# grab standard deviations and place into matrix format 
s1 <- diag(sqrt(diag(cov(psych))))

# matrix algebra with the coef matrix 
s1%*%cc1$xcoef

s2 <- diag(sqrt(diag(cov(academics))))

s2%*%cc1$ycoef

# can now interpret within the coef how much each variable contributes to each
# canonical cov

# ex. in academics/ycoef, the second variable (write) has the largest influence 
# on the first canonical covariate


# significance testing ----------------------------------------------------

# find the signifcance of the corr of each canonical cov
p.asym(
  rho = cc1$cor, dim(psych)[1], dim(psych)[2], dim(academics)[2], tstat = 'Wilks'
)


# dimension reduction -----------------------------------------------------

# can also be used as a dimensional reduction technique, creating representational
# vector for each data set (assuming they are each measuring a single concept)
cca_data$psych_d1 <- cc1$scores$xscores[,1] # place canonical cov scores in orig df
cca_data$academic_d1 <- cc1$scores$yscores[,1]

# run regression with these canonical scores
model <- lm(academic_d1 ~ psych_d1 * female, data = cca_data)

summary(model)

# allows you to reduce essential multicollinearity and improve data handling for 
# regression! alternative to centering 