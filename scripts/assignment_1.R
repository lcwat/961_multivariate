# 9/7/25
# 961: multivariate
# Luke Watson

# Assignment 1

# load libraries ----------------------------------------------------------

library(tidyverse)
library(MVN)

# load data ---------------------------------------------------------------

sat <- read_csv("data/SAT.csv")

# 1 -----------------------------------------------------------------------

# Create a new dataset called “SAT.subdata” that includes only the variables “ACT”,
# “SATV”, and “SATQ” from the original “SAT” dataset

sat_subdata <- sat |> 
  select(ACT, SATV, SATQ)

# 2 -----------------------------------------------------------------------

# Conduct multivariate normality tests using Mardia’s, Henze-Zirkler’s, and 
# Royston’s methods

mardias <- mvn(sat_subdata, mvn_test = "mardia")
henze_zinkler <- mvn(sat_subdata, mvn_test = "hz")
royston <- mvn(sat_subdata, mvn_test = "royston")

summary(mardias)
summary(henze_zinkler)
summary(royston)

# 3 -----------------------------------------------------------------------

# Generate (a) Q-Q plots and (b) histograms for each of the three variables 
# contained in “SAT.subdata”.

qqnorm(sat_subdata$ACT)
qqnorm(sat_subdata$SATV)
qqnorm(sat_subdata$SATQ)

sat_subdata |> 
  ggplot() +
  geom_histogram(aes(x = ACT)) +
  theme_bw()

sat_subdata |> 
  ggplot() +
  geom_histogram(aes(x = SATV)) +
  theme_bw()

sat_subdata |> 
  ggplot() +
  geom_histogram(aes(x = SATQ)) +
  theme_bw()

# 5 -----------------------------------------------------------------------

# contour plot with geom density 2D filled, like contour but with density/count as
# the z variable
# also geom_hex, which is more like 2D histogram
p <- sat_subdata |> 
  ggplot(aes(x = ACT, y = SATV)) +
  geom_hex() +
  scale_fill_viridis_c(option="mako") +
  theme_bw()

# use rayshader to make into neat 3d version of plot
plot_gg(p, width = 5, height = 4, scale = 300, raytrace = FALSE, preview = TRUE)
plot_gg(p, width = 5, height = 4, scale = 300, multicore = TRUE, windowsize = c(1000, 800))
render_camera(fov = 70, zoom = 0.5, theta = -50, phi = 35)
Sys.sleep(0.2)
render_snapshot(clear = TRUE)

# plot with mvn function
multivariate_diagnostic_plot(sat[,c(5,6)], type = "persp")
multivariate_diagnostic_plot(sat[,c(5,6)], type = "contour")

