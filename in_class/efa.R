# 9/25/25
# EFA in class examples

# load libraries ----------------------------------------------------------

library(tidyverse)
library(nFactors) # plot results of efa

# load data ---------------------------------------------------------------

efa_data <- read_csv('data/EFA.data.csv')

# efa ---------------------------------------------------------------------

# can use base R to do efa
efa_fit <- factanal(
  efa_data[, 2:13], factors = 3, rotation = 'varimax'
)

efa_fit

# returns each item loading on different factors

# can get easier to read output using print
print(efa_fit, digits = 2, cutoff = .3, sort=TRUE)

# now can see loadings sorted and only including those with greater than .3 loading

# can get scores for each participant using scores = 'Barlett'
efa_fit_w_scores <- factanal(
  efa_data[, 2:13], factors = 3, rotation = 'varimax', scores = 'Bartlett'
)

# can get the eigenvalue by summing the loadings down factor col

# can plot using loadings and factors as axis vars
load <- efa_fit$loadings[, c(1:3)]

plot(load, type = 'n')

# plot results from nFactor
ap <- parallel(subject = nrow(efa_data[, 2:13]), var = ncol(efa_data[, 2:13]))

plotParallel(ap)
