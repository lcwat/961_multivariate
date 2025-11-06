# Thu Oct  9 11:15:56 2025
# 961: multivariate
# Luke Watson

# me/mi and cfa in class

# load libraries ----------------------------------------------------------

library(lavaan)

# load data ---------------------------------------------------------------

hs_data <- HolzingerSwineford1939

# testing -----------------------------------------------------------------

# establish structure of baseline
hs_b_structure <- 'visual=~x1+x2+x3
textual=~x4+x5+x6
speed=~x7+x8+x9'

# baseline model, set meanstructure to true to estimate intercepts and weights
# if comparing model groups, should set this to true
cfa_b <- cfa(hs_b_structure, data = hs_data, meanstructure=T)

summary(cfa_b, fit.measures=T, standardized=T, rsquare=T)

# step 1. configural invariance (same structure) --------------------------

# can break down by group to determine config invariance from two samples
cfa_cinvar <- cfa(
  hs_b_structure, data = hs_data, meanstructure = T, group = 'school'
)

# dfs should change b/c estimating two groups now, increasing the number of 
# relationships to estimate and the number of unknown parameters 

summary(cfa_cinvar, fit.measures=T)

# step 2. metric invariance (same loadings) ------------------------------

# break down by group and set constraint of equal loadings
cfa_metinvar <- cfa(
  hs_b_structure, data = hs_data, meanstructure=T, group = 'school', 
  group.equal = c('loadings')
)

summary(cfa_metinvar, fit.measures = T)

# step 3. scalar invariance (same loadings/intercepts) --------------------

# break down by group and set constraint of intercepts and loadings
cfa_scal_invar <- cfa(
  hs_b_structure, data = hs_data, meanstructure=T, group = 'school', 
  group.equal = c('loadings', 'intercepts')
)

s_scal_invar <- summary(cfa_scal_invar, fit.measures = T)

# can grab fit measures for model from this named vector
s_scal_invar$fit['df']
s_scal_invar$fit['chisq']

# can get more statistical comparison of the chi square using pchisq
pchisq(
  40, # delta chisq 
  6, # delta dfs
  lower.tail = F
)

# can also compare differences between cfi and tli, change should be <.02 (or more 
# stringently .01 or .002)

# would stop here given there is a significant decrease in fit from metric to 
# scalar transition


# 4. residual invariance (equiv. errors plus previous) --------------------

# break down by group and set constraint of intercepts and loadings and errors
cfa_resid_invar <- cfa(
  hs_b_structure, data = hs_data, meanstructure=T, group = 'school', 
  group.equal = c('loadings', 'intercepts', 'residuals')
)


# 5. factor variance invariance (same factor var) -------------------------

# break down by group and set constraint of intercepts and loadings and errors
cfa_fvar_invar <- cfa(
  hs_b_structure, data = hs_data, meanstructure=T, group = 'school', 
  group.equal = c('loadings', 'intercepts', 'residuals', '')
)

# can quickly determine fit differenes with lavaan lavTestLRT, must be nested!
lavTestLRT(cfa_b, cfa_cinvar, cfa_metinvar, cfa_resid_invar)

# for each step, if we must stop, can then look at that particular estimate
# on the previous step (e.g., freely est intercepts) and which items may 
# be varying too much between groups (e.g., intercept est. are quite diff in value)