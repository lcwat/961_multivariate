# Wed Oct  8 21:14:38 2025
# 961: multivariate
# Luke Watson

# Assignment 5

# load libraries ----------------------------------------------------------

library(psychTools)
library(lavaan)

# load data ---------------------------------------------------------------

# grab iqitems data from psych
iq_data <- iqitems

summary(iq_data)


# 2. ----------------------------------------------------------------------

names(iq_data)

# run a cfa with the structure of respective items relating to each factor
iq_structure <- 'reason=~reason.4+reason.16+reason.17+reason.19
letter=~letter.7+letter.33+letter.34+letter.58
matrix=~matrix.45+matrix.46+matrix.47+matrix.55
rotate=~rotate.3+rotate.4+rotate.6+rotate.8'

# fit cfa
iq_cfa <- cfa(iq_structure, data = iq_data)

summary(iq_cfa, fit.measures = T, standardized = T)

# 4. ----------------------------------------------------------------------

# run the model again with different factor structure breaking rotate into 
# letter and matrix
new_structure <- 'reason=~reason.4+reason.16+reason.17+reason.19
letter=~letter.7+letter.33+letter.34+letter.58+rotate.3+rotate.4
matrix=~matrix.45+matrix.46+matrix.47+matrix.55+rotate.6+rotate.8'

# fit cfa
new_cfa <- cfa(new_structure, data = iq_data)

lavTestLRT(new_cfa, iq_cfa)

summary(iq_cfa, fit.measures=T)
