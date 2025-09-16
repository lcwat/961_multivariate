# 9/16/25
# 961: multivariate
# Luke Watson

# Assignment 2

# load libraries ----------------------------------------------------------

library(tidyverse)
library(MASS)

# load data ---------------------------------------------------------------

music <- read_csv("data/music.csv")

# view data ---------------------------------------------------------------

str(music)

# five continuous variables starting with L describe the measured qualities of
# the music tracks with two columns denoting the artist and genre

summary(music)

# goal is to predict type/genre with LDA
unique(music$Type)

names(music)

# 1. ----------------------------------------------------------------------

# run LDA predicting type from continuous measured qualities of the track
genre_lda <- lda(Type~LVar+LAve+LMax+LFEner+LFreq, data=music)

genre_lda

# 4.  ---------------------------------------------------------------------

# return the eigenvalues for this lda
genre_lda$svd

# 5.  ---------------------------------------------------------------------

# create scatterplot with each ld function on each axis
wine_lda_predictions <- predict(wine_lda)

to_plot <- tibble(ld1 = wine_lda_predictions$x[,1], ld2 = wine_lda_predictions$x[,2], type = wine$Type)


# add centroids
wine_pred_summary <- to_plot |> 
  group_by(type) |> 
  summarize(
    mean_ld1 = mean(ld1), 
    mean_ld2 = mean(ld2)
  )

to_plot |> 
  ggplot() +
  geom_point(aes(x = ld1, y = ld2, color = type, shape = type), alpha = .7) +
  geom_point(
    data = wine_pred_summary, 
    aes(x = mean_ld1, y = mean_ld2, color = type, shape = type),
    size = 5  
  ) +
  theme_bw()
