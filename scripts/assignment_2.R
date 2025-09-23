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
genre_lda_pred <- predict(genre_lda)

to_plot <- tibble(
  ld1 = genre_lda_pred$x[,1], ld2 = genre_lda_pred$x[,2], 
  genre = as.factor(music$Type)
)


# add centroids
genre_pred_summary <- to_plot |> 
  group_by(genre) |> 
  summarize(
    mean_ld1 = mean(ld1), 
    mean_ld2 = mean(ld2)
  )

to_plot |> 
  ggplot() +
  geom_point(aes(x = ld1, y = ld2, color = genre, shape = genre), alpha = .7) +
  geom_point(
    data = genre_pred_summary, 
    aes(x = mean_ld1, y = mean_ld2, color = genre, shape = genre),
    size = 5  
  ) +
  theme_bw()

# 6. ----------------------------------------------------------------------

# test the accuracy of the model using cv and prediction approaches

# a. loo cv
genre_lda <- lda(Type~LVar+LAve+LMax+LFEner+LFreq, CV=TRUE, data=music)

genre_lda

# create crosstab of original genre classifications and those classif. by lda
table(music$Type, genre_lda$class, dnn = c("Actual Genre", "Predicted Genre"))

# b. prediction or k-fold cv
# set seed and subset indices of training sample
set.seed(111); train = sample(1:length(music$Type), 30)

# run lda on training sample of songs
genre_lda_training <- lda(Type~LVar+LAve+LMax+LFEner+LFreq, data=music[train,])

# predict onto test sample from lda model weights
genre_lda_test <- predict(genre_lda_training, newdata=music[-train, ])

table(music[-train,]$Type, genre_lda_test$class, dnn=c("Actual", "Testing"))
