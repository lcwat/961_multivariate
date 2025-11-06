# Thu Oct 30 11:19:08 2025
# 961: multivariate
# Luke Watson

# manova/mancova practice


# load libraries ----------------------------------------------------------

library(tidyverse)
library(emmeans)
library(npmv)

# load data ---------------------------------------------------------------

manova_data <- read_csv('data/MANOVA_example.csv')

glimpse(manova_data)

# method should be factor
manova_data <- manova_data |> 
  mutate(
    method = as.factor(Method)
  ) |> 
  rename(
    test = Test, 
    satisfaction = Satisfaction
  )

summary(manova_data)

time_pressure <- read_csv('data/timepressure.csv')

glimpse(time_pressure)

time_pressure$timepressure <- as.factor(time_pressure$timepressure)

# manova ------------------------------------------------------------------

# call with base
man_1 <- manova(cbind(test, satisfaction) ~ method, data = manova_data)

# get manova table for interpreting results, wilks lambda is the stat we calc. in class
summary(man_1, test = 'Wilks')

# can run a post hoc with aov
summary.aov(man_1)

# runs test for each outcome, do not see significant result for either DV! 
# how could this happen?
to_plot <- as.data.frame(
  emmeans(
    man_1, ~method, data = manova_data,
  )
)

# here if you break down by each level of IV for each DV, you will not see much
# of an effect 

# glm approach, runs each as separate lms unlike manova approach
lm_1 <- lm(cbind(test, satisfaction) ~ method, data = manova_data)

# will have matching omnibus results to summary.aov of the manova model! 
summary(lm_1)


# mancova -----------------------------------------------------------------

# run as univariate analyses
time_1 <- manova(
  cbind(civility, stress) ~ timepressure*stresstolerance, data = time_pressure
)

summary(time_1)

summary.aov(time_1)

tol_quant <- quantile(time_pressure$stresstolerance)

to_plot <- as.data.frame(
  emmeans(
    time_1, ~stresstolerance*timepressure, at = list(stresstolerance = tol_quant)
  )
) |> 
  mutate(
    timepressure = fct_relevel(timepressure, 'low', 'medium', 'high')
  )

# add new var to orig df
time_pressure <- time_pressure |> 
  mutate(
    tol_quants = case_when(
      tol_quant[1] <= stresstolerance < tol_quant[2] ~ tol_quant[1]
      tol_quant[2] ~ tol_quant[2] <= stresstolerance < tol_quant[3],
      tol_quant[3] ~ tol_quant[3] <= stresstolerance < tol_quant[4],
      tol_quant[4] ~ tol_quant[4] <= stresstolerance <= tol_quant[5]
    )
  )

to_plot |> 
  ggplot(aes(x = timepressure, y = emmean, color = stresstolerance)) +
  geom_pointrange(aes(ymin = lower.CL, ymax = upper.CL)) +
  
  # add orig stress data
  geom_violin(data = time_pressure, aes(x = timepressure, y = stress)) +
  scale_color_viridis_c(guide = 'none', option = 'magma', end = .85) +
  theme_bw() +
  facet_wrap(~stresstolerance)


# nonparametric manova ----------------------------------------------------

# run nonparametric manova, uses permutations to determine robust estimates
# create multiple sets of data by shuffling the values for each var
non_par_model <- nonpartest(
  error|civility|stress ~ timepressure, data = time_pressure, permtest = T, 
  permreps = 1000, tests = rep(1, 4)
)

# can see the model fitted boxplots for each outcome

# view model
non_par_model
