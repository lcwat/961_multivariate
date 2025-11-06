# Thu Oct 23 20:47:04 2025
# 961: multivariate
# Luke Watson

# Assignment 7

# load libraries ----------------------------------------------------------

library(tidyverse)
library(GGally)
library(CCA)
library(CCP)

# load data ---------------------------------------------------------------

# positive negative mood data
pn_mood <- read_csv('data/PNmood.csv')

# subset into two sets
negative_mood <- pn_mood[,2:8]
positive_mood <- pn_mood[,9:13]

head(negative_mood)
head(positive_mood)

ggpairs(negative_mood)
ggpairs(positive_mood)

# looks like it is ordinal data ranking agreement with or occurance of items on 0-3 scale

# 1. ----------------------------------------------------------------------

# use cca to calculate canonical correlation between these sets
cc1 <- cc(negative_mood, positive_mood)

# grab the correlations
cc1$cor

# 2.  ---------------------------------------------------------------------

# find if these are significant
p.asym(
  rho = cc1$cor, dim(negative_mood)[1], dim(negative_mood)[2], 
  dim(positive_mood)[2], tstat = 'Wilks'
)

# 3.  ---------------------------------------------------------------------

# find the raw canonical coef of vars anxious and depressed within first cc dim
round(cc1$xcoef, 2)

# 4.  ---------------------------------------------------------------------

# calculate the standardized coef for dim 1 and 2 for each var in both sets
# add vars sd to the diagonal 
s1 <- diag(sqrt(diag(cov(negative_mood))))

# matrix algebra 
s1%*%cc1$xcoef

s2 <- diag(sqrt(diag(cov(positive_mood))))
s2%*%cc1$ycoef
