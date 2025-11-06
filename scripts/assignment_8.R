# Thu Oct 30 16:26:34 2025
# 961: multivariate
# Luke Watson

# Assignment 8


# load libraries ----------------------------------------------------------

library(tidyverse)
library(janitor)
library(factoextra)
library(scales)

# load data ---------------------------------------------------------------

cereal <- read_csv('data/cereal.csv')

glimpse(cereal)

# first col are the cereal products, rest are rated dimensions of each

colnames(cereal) <- make_clean_names(colnames(cereal)) # clean names


# 1. ----------------------------------------------------------------------

# fit a pca model
pca_model_1 <- prcomp(cereal[, 2:length(cereal)], scale. = T)

# get eigenvalues, return first 3
eig_1 <- get_eig(pca_model_1)

round(eig_1$eigenvalue[1:3], 2)


# 2. ----------------------------------------------------------------------

# find the loadings of 3 most important characteristics for pc1 and pc2
sort(pca_model_1$rotation[,1], decreasing = T)
sort(pca_model_1$rotation[,2], decreasing = T)


# 3. ----------------------------------------------------------------------

# scree plot
fviz_screeplot(pca_model_1)

eig_1 |> 
  mutate(
    dim = seq(1, length(eig_1$eigenvalue))
  ) |> 
  ggplot(aes(x = dim, y = variance.percent)) +
  geom_col(aes(fill = as.factor(dim)), stat = 'identity', width = .5) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = seq(1, 25)) +
  scale_y_continuous(
    'Variance explained (%)', labels = label_percent(scale = 1), 
    limits = c(0, 30), n.breaks = 3
  ) +
  scale_fill_viridis_d(guide = 'none', option = 'rocket', begin = .3) +
  theme_bw() +
  theme(
    panel.grid.major.x = element_blank(), 
    panel.grid.minor = element_blank(), 
    panel.border = element_blank(), 
    axis.line = element_line(linewidth = .6)
  )

# 4. ----------------------------------------------------------------------

# correlation circle with 1st two components
fviz_pca_var(
  pca_model_1, 
  axes = c(1, 2), # first two dimensions
  col.var = 'contrib'
) +
  scale_color_viridis_c(option = 'rocket', end = .8) +
  theme_minimal()
