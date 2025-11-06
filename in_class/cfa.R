# 9/30/25
# EFA in class examples


# load libraries ----------------------------------------------------------

library(tidyverse)
library(lavaan)

# load data ---------------------------------------------------------------


# cfa ---------------------------------------------------------------------

# note: can use pchisq(delta_x2, delta_df, lower.tail=F) fun to determine if 
# change in chisq values and df is significant 

# start by specifying model with vars and associated factors like fitting vars
# x1-9 to factors visual, textual, and speed using factor=~var1+..varn
hs_model <- 'visual=~x1+x2+x3
textual=~x4+x5+x6
speed=~x7+x8+x9'

# variable order determines which is used as the marker variable (1st position after ~)
# cfa will automatically create and calculate error terms and factor covariances

# fit the model to the data from lavaan
cfa_fit <- cfa(hs_model, data = HolzingerSwineford1939)

# view fit
summary(cfa_fit, fit.measures = T, standardized = T, rsquare = T)

# the model strength is determined by the variance explained in the variable 
# by each of the factors which can be found in the rsquare component of the summary

# cfi compares fit to baseline (one factor) model, .93 indicates better fit 
# than baseline 

# rmsea gives a conf interval that includes .08, indicating decent fit 

# info about factor loadings, should not look at unstandardized loadings (with 1
# for marker loadings) but the Std.all column 

# covariances between factors, correlation between them is in the Std.all (what you
# should actually report)

# the variances section gives the error variances of each variable fit and factor
# variances 

# does listwise deletion for each obs missing a single data point (e.g., na_omit 
# or drop_na), but can use casewise deletion for missing data w missing = 'ML'

# if you have categorical or ordinal variables, lavaan will use different estim.
# method (WLSMV) to split up data into sections and apply weight to sections
# based on section sample size (diagonally weighted least squares)
# will also help fit when data are skewed

# reporting: chi square and dfs, cfi (or tli), rmsea (with 90% interval), SRMR
# then report std factor loadings 

# issues: if you see negative error variances, assumed something is off about the 
# model and warrants revisiting specification or data

# fit another -------------------------------------------------------------

# see if we can improve the fit by specifying fewer factors
hs_fit_2 <- 'visual=~x1+x2+x3
textual=~x4+x5+x6+x7+x8+x9'

cfa_fit_2 <- cfa(hs_fit_2, data = HolzingerSwineford1939)

summary(cfa_fit_2, fit.measures=T, standardized=T, rsquare=T)

# larger chi square, and fewer dfs, but that is expected with a simpler model
# worse (smaller) cli and larger rmsea and interval, and larger srmr indicating
# overall worse fit than the 3 factor model predicting variables related to speed


# hierarchical cfa --------------------------------------------------------

# can specify hierarchical relationship between the factors with overall latent
# composite. can support the notion of creating a composite score between vars
# and how to weight them 

# confounding factors -----------------------------------------------------

# can also add in unrelated, orthogonal factors into the model that may also 
# affect variances within the variables. deliberately create cross loadings with
# theoretical justification

# ex. including a factor for reverse wordings/attention checks that takes into
# account changing instructions meant to capture inattentiveness or carelessness 
# completing the measure
hs_fit_confound <- 'visual=~x1+x2+x3
textual=~x4+x5+x6
speed=~x7+x8+x9
WD=~x2+x5+x7+x9' # reverse wording direction items 

# may also see correlated errors within a factor like reverse wording

# discriminant and convergent validity ------------------------------------

# can use average variance explained (ave. rsquare within factor) to see how 
# factor is converging (>.5)
# discriminant can be found by square rooting the average var explained and comparing
# to the correlation between the factors, if correlation is less than the rooted AVE
# then those factors are determined to be discriminant

s <- summary(cfa_fit_2, fit.measures=T, standardized=T, rsquare=T)

rsq <- s$pe |> 
  filter(is.na(std.all)) |> 
  select(rhs, est) |> 
  add_column()

