# 10/1/25
# 961: multivariate
# Luke Watson

# Assignment 4


# load libraries ----------------------------------------------------------

library(psych)
library(psychTools)
library(nFactors)
library(tidyverse)
library(ggrepel)

# load data ---------------------------------------------------------------

psych_data <- iqitems

# remove nas
psych_data <- psych_data |> 
  drop_na()

summary(psych_data)

# 1. ----------------------------------------------------------------------

# run an efa with 4 factors
iq_efa <- factanal(psych_data, factors = 4, rotation = 'varimax')

# view factor loading results
print(iq_efa, digits = 2, cutoff = .3, sort=TRUE)


# 2. ----------------------------------------------------------------------

# use a parallel test and scree plot to determine optimal number of factors
ap <- parallel(subject = nrow(psych_data), var = ncol(psych_data), rep=100, cent=.05)

plotParallel(ap)

# eigenvalues
m <- cor(psych_data, use='pairwise.complete.obs')
ev <- eigen(m)

n <- nScree(x=ev$values, aparallel = ap$eigen$qevpea)

plotnScree(n)

# 3. ----------------------------------------------------------------------

# rerun efa with 3 factors to compare fit
iq_efa3 <- factanal(
  psych_data, factors = 3, rotation = 'varimax'
)

print(iq_efa3, digits = 2, cutoff = .3, sort = T)


# 5. ----------------------------------------------------------------------

# create series of plots showing factor loading distributions for each combination
# of factors: 1-2,1-3,2-3
loadings <- as_tibble(iq_efa3$loadings[, c(1:3)])

loadings <- loadings |> 
  add_column(vars = names(psych_data))

# plot factors and add labels for specific items
loadings |> 
  ggplot(aes(x = Factor2, y = Factor3)) +
  geom_point(shape = 4, size = 2) +
  geom_text_repel(aes(label = vars)) + 
  xlim(-.2, .8) +
  ylim(-.2, .8) +
  theme_bw()
