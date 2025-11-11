library(randomForest)
library(rpart)
library(rpart.plot)
library(gmodels)
library(pROC)

# ---- Загрузка данных ----
data <- read.csv("Titanic-Dataset.csv", sep = ",")
data$Survived <- as.factor(data$Survived)
data$Cabin <- NULL
data <- data[, c("Survived", "Pclass", "Sex", "Age", "SibSp", "Parch")]
data <- na.omit(data)
data[] <- lapply(data, function(x) if (is.character(x)) as.factor(x) else x)

# ---- Разделение на train/test ----
set.seed(123)
train_index <- sample(1:nrow(data), 0.7 * nrow(data))
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# ---- Random Forest ----
forest <- randomForest(
  formula = Survived ~ .,
  data = train_data,
  ntree = 500,
  mtry = 10,
  importance = TRUE
)
print(forest)

# ---- Важность признаков ----
varImpPlot(forest)

# ---- CART дерево ----
tree <- rpart(Survived ~ ., data = train_data)
rpart.plot(tree)

# ---- Предсказания ----
rf_predictions <- predict(forest, test_data, type = "class")
tree_predictions <- predict(tree, test_data, type = "class")

# ---- Матрицы ошибок ----
cat("\n📊 Random Forest confusion matrix:\n")
CrossTable(x = rf_predictions, y = test_data$Survived, prop.chisq = FALSE)

cat("\n📊 CART Tree confusion matrix:\n")
CrossTable(x = tree_predictions, y = test_data$Survived, prop.chisq = FALSE)

# ---- Accuracy ----
rf_accuracy <- mean(rf_predictions == test_data$Survived)
tree_accuracy <- mean(tree_predictions == test_data$Survived)

cat("\n✅ Accuracy Random Forest:", round(rf_accuracy, 3))
cat("\n✅ Accuracy CART Tree:", round(tree_accuracy, 3))

# ---- ROC-кривые ----
rf_probs <- predict(forest, test_data, type = "prob")[, 1]
tree_probs <- predict(tree, test_data, type = "prob")[, 1]

rf_roc <- roc(test_data$Survived, rf_probs, levels = c(0, 1))
tree_roc <- roc(test_data$Survived, tree_probs, levels = c(0, 1))

plot(rf_roc, col = "blue", lwd = 2, main = "ROC-кривые: Random Forest vs CART")
plot(tree_roc, col = "red", lwd = 2, add = TRUE)
legend("bottomright",
  legend = c("Random Forest", "CART Tree"),
  col = c("blue", "red"), lwd = 2
)

cat("\nAUC Random Forest:", auc(rf_roc))
cat("\nAUC CART Tree:", auc(tree_roc))
