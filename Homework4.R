# Homework 4

# Install packages once in the Console if needed:
# install.packages(c("caret", "rpart", "rpart.plot", "randomForest"))
library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)

# Folder for saved plots
dir.create("figures", showWarnings = FALSE)


### Question 1

# Part A
flowers <- datasets::iris
head(flowers)
dim(flowers)
table(flowers$Species)

#  Sepal.Length Sepal.Width Petal.Length Petal.Width Species
#1          5.1         3.5          1.4         0.2  setosa
#2          4.9         3.0          1.4         0.2  setosa
#3          4.7         3.2          1.3         0.2  setosa
#4          4.6         3.1          1.5         0.2  setosa
#5          5.0         3.6          1.4         0.2  setosa
#6          5.4         3.9          1.7         0.4  setosa
#[1] 150   5
#    setosa versicolor  virginica
#        50         50         50


# Part B
# Split once, reused for the rest of the homework
set.seed(1400)
train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

data.frame(training_rows = nrow(train_data),
           test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)

#  training_rows test_rows
#1           120        30
#    setosa versicolor  virginica
#        40         40         40
#    setosa versicolor  virginica
#        10         10         10


# Part C
control <- trainControl(method = "none")

set.seed(1401)
tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)
tree_fit

#CART
#
#120 samples
#  4 predictor
#  3 classes: 'setosa', 'versicolor', 'virginica'
#
#No pre-processing
#Resampling: None

rpart.plot(tree_fit$finalModel, extra = 0)

# Save the tree diagram
png("figures/q1_partC_tree.png", width = 700, height = 500)
rpart.plot(tree_fit$finalModel, extra = 0)
dev.off()

# Splits behind the diagram (exact cutoffs, the plot rounds them)
tree_fit$finalModel

#1) root 120 80 setosa (0.33333333 0.33333333 0.33333333)
#  2) Petal.Length< 2.35 40  0 setosa (1.00000000 0.00000000 0.00000000) *
#  3) Petal.Length>=2.35 80 40 versicolor (0.00000000 0.50000000 0.50000000)
#    6) Petal.Width< 1.75 42  3 versicolor (0.00000000 0.92857143 0.07142857) *
#    7) Petal.Width>=1.75 38  1 virginica (0.00000000 0.02631579 0.97368421) *


# Part D
tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)
head(tree_results)
length(tree_pred)

#  observed predicted
#1   setosa    setosa
#2   setosa    setosa
#3   setosa    setosa
#4   setosa    setosa
#5   setosa    setosa
#6   setosa    setosa
#[1] 30


# Part E
tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)
tree_cm$table

#            Reference
#Prediction   setosa versicolor virginica
#  setosa         10          0         0
#  versicolor      0         10         2
#  virginica       0          0         8


# Part F
# The first split is on Petal.Length at 2.35 cm (the diagram rounds it to 2.4), and flowers
# with Petal.Length < 2.35 go left into an end box that predicts setosa.


### Question 2

# Part A
# Same seed, data and settings for all three, only ntree changes
set.seed(1402)
forest_25 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 25, importance = TRUE
)

set.seed(1402)
forest_100 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 100, importance = TRUE
)

set.seed(1402)
forest_500 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 500, importance = TRUE
)
forest_500

#Random Forest
#
#120 samples
#  4 predictor
#  3 classes: 'setosa', 'versicolor', 'virginica'
#
#No pre-processing
#Resampling: None


# Part B
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)
forest_comparison

#  trees oob_error
#1    25      0.05
#2   100      0.05
#3   500      0.05

p_b <- ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw()
p_b
ggsave("figures/q2_partB_oob.png", p_b, width = 6, height = 4)


# Part C
# None of the forests is lower than the others, all three are tied at 0.05


# Part D
oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)

p_d <- ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far",
       y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw()
p_d
ggsave("figures/q2_partD_curve.png", p_d, width = 6, height = 4)

# Check where it stops moving
range(oob_curve$oob_error[1:100])
range(oob_curve$oob_error[100:500])
max(which(oob_curve$oob_error != 0.05))

#[1] 0.04494382 0.06521739
#[1] 0.05 0.05
#[1] 81

# Explanation
# within the first 100 trees the error jumps between about 0.045 and 0.065


# Part E
forest_importance <- varImp(forest_500)
plot(forest_importance)

png("figures/q2_partE_importance.png", width = 600, height = 500)
print(plot(forest_importance))
dev.off()

forest_importance

#             setosa versicolor virginica
#Petal.Width   54.09      81.32    100.00
#Petal.Length  61.76      75.32     66.17
#Sepal.Length  17.04      20.48     24.07
#Sepal.Width   12.75       0.00     19.29

# Explanation
# Petal.Width has the largest score and Petal.Length is close behind and is the top one for setosa


# Part F
forest_pred <- predict(forest_500, newdata = test_data)
length(forest_pred)

forest_cm <- confusionMatrix(
  data = forest_pred, reference = test_data$Species
)
forest_cm$table

#[1] 30
#Prediction   setosa versicolor virginica
#setosa         10          0         0
#versicolor      0         10         2
#virginica       0          0         8
