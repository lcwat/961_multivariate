# 9/23/25
# 961: multivariate
# Luke Watson

# Assignment 3

# load libraries ----------------------------------------------------------

library(tidyverse)
library(poLCA) # lca
library(mclust) # lpa
library(factoextra) # plotting clustering
library(patchwork)

# load data ---------------------------------------------------------------

personality_lca_data <- read_csv("data/personality.LCA.csv")

personality_lpa_data <- read_csv("data/personality.LPA.csv")

# turn relevant lca variables into factors
str(personality_lca_data)

personality_lca_data <- personality_lca_data |> 
  mutate(
    across(names(personality_lca_data[,2:8]), as.factor) # a.cat through education
  )

# ensure lpa vars are continuous 
str(personality_lpa_data)

# 1.  ---------------------------------------------------------------------

# run a series of lcas with a.cat through o.cat as criterion vars and gender + 
# education as covariates
# run series with 2:5 classes and compare fits with BIC, AIC, and chi-squared
f_cov <- cbind(A.cat, C.cat, E.cat, N.cat, O.cat) ~ gender + education

# run lcas
lca_2 <- poLCA(f_cov, personality_lca_data, nclass = 2, na.rm = FALSE)
lca_3 <- poLCA(f_cov, personality_lca_data, nclass = 3, na.rm = FALSE)
lca_4 <- poLCA(f_cov, personality_lca_data, nclass = 4, na.rm = FALSE)
lca_5 <- poLCA(f_cov, personality_lca_data, nclass = 5, na.rm = FALSE)

lca_2

all_lca <- list(lca_2, lca_3, lca_4, lca_5)

# compare aic, bic and chisquare
lca_num_classes <- c(2:5)
bics = aics = chisqs = num_params <- numeric(4)

for(i in 1:4) {
  bics[i] = all_lca[[i]]$bic
  aics[i] = all_lca[[i]]$aic
  chisqs[i] = all_lca[[i]]$Chisq
  num_params[i] = all_lca[[i]]$npar
}

lca_fit_comp <- tibble(
  num_classes = lca_num_classes, 
  bic = bics, 
  aic = aics, 
  chisq = chisqs, 
  num_param = num_params
) |> 
  mutate(
    across(names(lca_fit_comp[,2:4]), \(x) round(x, 2))
  )

write.table(lca_fit_comp, "tables/3_lca_fit_comp.txt")


# 3.  ---------------------------------------------------------------------

# find the means of the five clusters and compare
to_plot <- tibble(
  var = rep('A', 3),
  pr1 = lca_3$probs$A.cat[,1], 
  pr2 = lca_3$probs$A.cat[,2],
  pr3 = lca_3$probs$A.cat[,3],
  pr4 = lca_3$probs$A.cat[,4]
)

to_plot <- to_plot |> 
  add_row(
    var = c(rep('C', 3), rep('E', 3), rep('N', 3), rep('O', 3)),
    pr1 = c(lca_3$probs$C.cat[,1], lca_3$probs$E.cat[,1], lca_3$probs$N.cat[,1], lca_3$probs$O.cat[,1]),
    pr2 = c(lca_3$probs$C.cat[,2], lca_3$probs$E.cat[,2], lca_3$probs$N.cat[,2], lca_3$probs$O.cat[,2]),
    pr3 = c(lca_3$probs$C.cat[,3], lca_3$probs$E.cat[,3], lca_3$probs$N.cat[,3], lca_3$probs$O.cat[,3]),
    pr4 = c(lca_3$probs$C.cat[,4], lca_3$probs$E.cat[,4], lca_3$probs$N.cat[,4], lca_3$probs$O.cat[,4])
  )

to_plot <- to_plot |> 
  add_column(
    class = rep(c(1,2,3), 5)
  )

to_plot <- to_plot |> 
  pivot_longer(starts_with('pr'), names_to = 'pr_cat', values_to = 'pr_val')

clrs <- NatParksPalettes::natparks.pals("BryceCanyon")

# create polar plot to view prob/mean profile of each class 1:5
to_plot |> 
  ggplot(aes(x = as.factor(var), y = pr_val, fill = as.factor(var))) + 
  geom_col(width = 1, color = "grey40", show.legend = F) +
  coord_polar() +
  theme_bw() +
  labs(
    x = 'Personality dimensions (OCEAN)', 
    y = 'Conditional probability'
  ) +
  scale_fill_manual(values = c(clrs[1],clrs[2],clrs[3],clrs[4],clrs[5])) +
  facet_grid(pr_cat ~ class)


# 4. ----------------------------------------------------------------------

# run an lpa with OCEAN vars
# first need to trim data to only include vars to be used
trim_lpa_data <- personality_lpa_data |> 
  dplyr::select(contains('cont'))

lpa_personal <- Mclust(trim_lpa_data)

# look at the model fit with LL, df, and BIC
summary(lpa_personal)

# 5. ----------------------------------------------------------------------

# Using the “factoextra” package and its function “fviz_cluster”, create some 
# graphs showing the distribution of the data points by clusters in the two 
# dimensional space. Note that a space can be defined by each pair of the five 
# personality dimension variables. Specifically, [5×4]/2=10 pairs are available 
# as we have 5 personality dimension variables. However, you can just select and 
# report two or three graphs. Do you see the clear distinction between clusters? 
# Based on these results, do you think the identified clusters are really 
# meaningful? Provide your speculation on the LPA results in consideration of 
# the LCA results.

clrs = NatParksPalettes::natparks.pals("Yellowstone")

p1 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('O.cont', 'C.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p2 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('O.cont', 'E.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p3 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('O.cont', 'A.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p4 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('O.cont', 'N.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p5 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('C.cont', 'E.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p6 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('C.cont', 'A.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p7 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('C.cont', 'N.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p8 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('E.cont', 'A.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p9 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('E.cont', 'N.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme(
    legend.position = 'none', 
    plot.title = element_blank()
  )

p10 <- fviz_cluster(
  lpa_personal, ellipse.type="norm", geom="point", 
  choose.vars = c('A.cont', 'N.cont')
) + 
  scale_fill_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) +
  scale_color_manual(values = c(clrs[1], clrs[2],clrs[4],clrs[6])) + 
  theme_bw() +
  theme( 
    legend.position = 'none',
    plot.title = element_blank()
  )

p1+p2+p3+p4+p5+p6+p7+plot_spacer()+p8+p9+plot_spacer()+plot_spacer()+p10+plot_spacer()+plot_spacer()+plot_spacer()

ggsave(
  'fig_output/3_lpa_cluster_viz.png', device = 'png', units = 'in', width = 10, 
  height = 10
)
