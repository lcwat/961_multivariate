# Tue Nov  4 12:05:50 2025
# 961: multivariate
# Luke Watson

# missing data imputation in class

# load libraries ----------------------------------------------------------

library(tidyverse)
library(naniar)
library(mice)
library(VIM)

# load data ---------------------------------------------------------------

data <- read_csv('data/hdp (HID=1) NA.csv')

# parse into separate dfs

# view the pattern of missingnesses ---------------------------------------

md_pattern <- md.pattern(data)

# plot
VIM::aggr(data, col = c())


# mcar test ---------------------------------------------------------------

dat <- data |> 
  select(ends_with('NA'))

mcar_test(dat)


# pmm ---------------------------------------------------------------------

data_set_imputed <- mice(
  impute_data, # subset of data 
  m = 5, # number imputated data sets 
  meth = 'pmm', # imputation method pmm
  seed = 961 # set seed for replicability
)

# now actually add imputed data into orig df
completed_data <- complete(data_set_imputed, 1)

# view the results
densityplot(data_set_imputed)

# blue line is the orig density distribution, pink lines are new imputed dists

# can specify more imputed data sets, up to you to decide how many imputations
# to try, should do more if your data is more stochastic 
data_set_imputed_50 <- mice(
  impute_data, 
  m = 50, 
  meth = 'pmm',
  seed = 961
)

# try regressions with each dataset
model_fit <- with(
  data_set_imputed_50, 
  lm(data.mobility ~ data.Age.NA + data.Lungcapacity.NA + data.pain.NA)
)

summary(pool(model_fit))

# compare coef to listwise deletion
model_fit_missing <- with(
  drop_na(data), 
  lm(mobility ~ Age.NA + lungcapacity.NA + pain.NA)
)

summary(model_fit_missing)