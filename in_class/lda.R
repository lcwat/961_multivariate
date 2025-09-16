# 9/11/25
# LDA in class examples


# preparation -------------------------------------------------------------

# 1. to start working with LDA, need at least more observations than there are 
# predictors. recommendation is to have at least 20 obs per variable, ideally
# would have about 80-100 per. 

# 2. data should be independent, no repeated measures! 

# 3. check for outliers, highly sensitive to outliers

# load libraries ----------------------------------------------------------

library(rattle)
library(MASS)

# load data ---------------------------------------------------------------

# load wine data from rattle package
wine <- rattle::wine

# 178 different wines with their chemical makeups from 3 cultivars of grapes
# goal is to define these 3 classes based on chemical makeup of the wines

summary(wine) # all continuous variables to throw into analysis (aside from type)
str(wine)

# run lda -----------------------------------------------------------------

# use all other variables with full stop and formula notation like regression
wine_lda <- lda(Type~., data = wine)

# view results
wine_lda

# interpretation ----------------------------------------------------------

# returns group means for each type along with coef that define the discriminant
# DVs, reducing all of the data to two variables for case classification

# prop of trace is akin to R2 of variance explained by LDA variables

# note: these coef are based on centered predictors not standardized! but can
# be compared to each other to determine which predictors contribute the most 
# to that LD function

# eigenvalues not provided by default, but can prompt list object with $svd to 
# probe the within and between group sd that create eigenvalue ratio
wine_lda$svd

# ratio of between group mean differences and within group variation for LD1 and LD2:
# 28.18958 19.00634

# returns no significance test (no t or p value for coef values)

# signifcance test of lda -------------------------------------------------

# can conduct weighted manova analysis to determine significance of each pred. to 
# discriminant function
# but, the significance test is not of great importance in this field but the 
# case classifcation accuracy which can be summarized with visualization

# visualization -----------------------------------------------------------

# create lda value for each observation using predict()
wine_lda_predictions <- predict(wine_lda)

# can then compare class to type within the original data
comp_pred_to_type <- tibble(type = wine$Type, lda_class = wine_lda_predictions$class)

# can get the same thing by mean centering the original data and multiplying by coef
# then sum to get the predicted lda value
sum((wine[1, -1]-colMeans(wine[,-1]))*wine_lda$scaling[,1])

# histogram for lda scores by class to see separability
# for the first lda function
ldahist(data = wine_lda_predictions$x[,1], g = wine$Type)
# looks like good separability! 
# check the second
ldahist(data = wine_lda_predictions$x[,2], g = wine$Type)
# not as good

# scatterplot of best of both
plot(wine_lda_predictions$x[,1], wine_lda_predictions$x[,2])
text(wine_lda_predictions$x[,1], wine_lda_predictions$x[,2], wine$Type, cex = .7, pos = 4, col = "cadetblue")

# ggplot code!
# create dummy df for plotting
to_plot <- tibble(ld1 = wine_lda_predictions$x[,1], ld2 = wine_lda_predictions$x[,2], type = wine$Type)

# plot with colors and shapes for groups
to_plot |> 
  ggplot(aes(x = ld1, y = ld2, color = type, shape = type)) +
  geom_point() +
  theme_bw()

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

# validation and accuracy -------------------------------------------------

# rather than statistical tests, like other machine learning approaches, accuracy
# is more important than significance, and looking to see how well it can 
# predict out of sample with cross-validation

# can specify leave-one-out (loo) cv within the function call
wine_lda_loo <- lda(Type~., data = wine, CV=TRUE)

# get crosstable of hits and misses with original
table(wine$Type, wine_lda_loo$class)

#   1  2  3
# 1 59  0  0
# 2  1 69  1
# 3  0  0 48

# out of 178 wines, only 2 were misclassified! 

# this method works well but does not scale well with the size of the problem
# as big datasets with millions of rows require millions of model fits and predictions

# another cross validation approach is to split up the dataset into training and 
# test data

# set the seed
set.seed(123); train = sample(1:length(wine$Type), (length(wine$Type)+1)/2)

# run model with only these rows
wine_lda_train <- lda(Type~., data = wine[train, ])

# test on other portion of data with predict
wine_lda_test <- predict(wine_lda_train, newdata = wine[-train, ])

# then create table to see how it did

