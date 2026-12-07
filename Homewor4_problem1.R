library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
#Question 1 
#1a
flowers <- datasets::iris
head(flowers)
dim(flowers)
table(flowers$Species)
#1b
set.seed(1400)
train_rows <- createDataPartition(flowers$Species, p = 0.80, list = FALSE)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]
data.frame(training_rows = nrow(train_data), test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)
#1c
set.seed(1400)
train_rows <- createDataPartition(flowers$Species, p = 0.80, list = FALSE)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]
data.frame(training_rows = nrow(train_data), test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)
#1d
tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(observed = test_data$Species, predicted = tree_pred)
head(tree_results)
length(tree_pred)
#1e
tree_cm <- confusionMatrix(data = tree_pred, reference = test_data$Species)
tree_cm$table
#1f
#The first split is on Petal.Length at a cutoff of 2.35 cm. The terminal node for Petal.Length below 2.35 predicts setosa.
