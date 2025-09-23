# 9/16/25
# LCA and LPA in-class examples

# load libraries ----------------------------------------------------------

library(tidyverse)
library(poLCA) # lca
library(mclust) # lpa
library(factoextra) # plotting clustering

# load and view data ------------------------------------------------------

# attach carcinoma data
data("carcinoma")
data("election")
data("faithful")

str(carcinoma)
str(election)
str(faithful)

# all data must be non-zero, positive integers and factors bc LCA assumes nominal
# data

# tidy
carcinoma <- carcinoma |>
  mutate(
    across(everything(), as.factor)
  )

# base
carcinoma <- as.data.frame(lapply(carcinoma, as.factor))

str(carcinoma)

# turn gender into factor
election$GENDER <- as.factor(election$GENDER)

# run lca -----------------------------------------------------------------

# define formula with all vars
f <- cbind(A,B,C,D,E,F,G)~1

# run lca predicting 2 classes for 10 iterations and visualize profile
lca_carcinoma <- poLCA(f, carcinoma, nclass = 3, graphs = T, na.rm = F, nrep = 10)

# for each class will give the probability of choosing that response option for
# each categorical variable
# will give the probabilites of each class responding in a certain way to each 
# variable

# lca with covariates -----------------------------------------------------

# predict with categorical and continuous covariates
# useful for when you have hypothesis about relationship between latent classes
# and these covariates
f_cov <- cbind(MORALG, CARESG, KNOWG, LEADG, DISHONG, INTELG)~GENDER+AGE

# warning: will take much longer!! ~20min due to complexity or difficulty in 
# making clear separations to establish latent classes

# lpa ---------------------------------------------------------------------

# lpa requires continuous variables, fit with Mclust()
mc <- Mclust(faithful)

# view results
summary(mc)

# classified 3 clusters 

# can plot with plot
plot(mc, "BIC")

# didn't specify the number of clusters, but uses BIC to determine the appropriate
# number of clusters/classes. this plot shows which parameterization (ellipsoid 
# shape, orientation, volume, etc.) performed the best with which number of components

# view the clusters from original data
plot(mc, "classification")

# can add the classification prediction to original data
faithful_lpa <- faithful |> 
  mutate(
    classification = mc$classification
  )

# if we believe this serves as the ground truth, we can then perform an LDA to
# create a dimensional reduction! 

# plot ellipsoids with factoextra
cluster_plot <- fviz_cluster(
    mc, ellipse.type="norm", geom="point", choose.vars = c("eruptions", "waiting")
  )

# view the density/contour plot
mc_density = densityMclust(faithful)

plot(mc_density, what="density", type="persp")

# model suggests 3 classes, but from this and other visualizations 2 classes seems
# more appropriate given the distributional overlap between 2 and 3 with little
# difference in the BIC

# important to justify the number of classes with visualizations and specific
# statistics like BIC comparison 

mc$BIC
