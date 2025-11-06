# Thu Oct 23 11:17:31 2025
# 961: multivariate
# Luke Watson

# pca in-class practice


# load libraries ----------------------------------------------------------

library(tidyverse)
library(factoextra)
library(scales)

# load data ---------------------------------------------------------------

# use usarrests data
us_arrests <- USArrests

str(us_arrests)

# base pca ----------------------------------------------------------------

# use prcomp from base stats package, center and scale to fit according to std values
us_pca1 <- prcomp(us_arrests, center=T, scale. = T)

# for each priniciple component, can view the sqrt of the eigenvalues 
us_pca1$sdev

# can view the rotation, or rotated loadings of each var with each PC
# visualize
as.data.frame(us_pca1$rotation) |> 
  rownames_to_column('var') |>
  pivot_longer(cols = starts_with('PC'), values_to = 'pc_loading', names_to = 'pc') |> 
  ggplot(aes(x = var, y = pc_loading)) +
  geom_hline(aes(yintercept = 0), linetype = 'dashed') +
  geom_col(stat = 'identity', width = .25) +
  theme_bw() +
  facet_wrap(~pc)
  
# can also get each pc loading for each case
us_pca1$x

# up to you to determine which pc(s) to keep 
# should look at the eigenvalues for each, which tell you the amount of variance 
# explained by each

# can use this fun from factoextra
eig <- get_eigenvalue(us_pca1)

# find here that first two PCs explain over 80% of the variance

# visualize
eig |> 
  mutate(
    dim = c(1:4)
  ) |> 
  ggplot(aes(x = dim, y = variance.percent)) +
  geom_col(aes(fill = as.factor(dim)), stat = 'identity', width = .4) +
  geom_line() +
  geom_point() +
  scale_y_continuous(labels = label_percent(scale = 1), limits = c(0, 100), n.breaks = 10) +
  scale_fill_viridis_d(option = 'magma') +
  theme_bw()

# or just call screeplot
fviz_screeplot(us_pca1)

# view eigenvector projections of variables on dims
fviz_pca_var(
  us_pca1, 
  axes = c(1, 2), # first two dimensions
  col.var = 'contrib'
) +
  scale_color_viridis_c(option = 'magma', end = .8) +
  theme_minimal()

# can get the contrib of individuals to pc
ind <- get_pca_ind(us_pca1)

ind

# visualize
fviz_pca_ind(
  us_pca1, 
  col.ind = 'cos2'
) +
  scale_color_viridis_c(option = 'magma', end = .8) +
  theme_minimal()

# placement on these dims and color may give some insight as to how dims break 
# down, ex. seeing high dispersal between low pop and high pop states on dim 2


# model -------------------------------------------------------------------

# can add pc loads to orig data
us_arrests <- cbind(us_arrests, as.data.frame(us_pca1$x))

# now can fit linear model with pc
summary(lm(PC2 ~ UrbanPop, data = us_arrests))
