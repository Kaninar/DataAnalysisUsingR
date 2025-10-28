install.packages(c("kernlab", "randomForest", "rpart", "rpart.plot", "gmodels", "pROC"))
library(kernlab) # датасет spam
library(randomForest) # Random Forest
library(rpart) # CART дерево
library(rpart.plot) # визуализация дерева
library(gmodels) # матрицы ошибок
library(pROC) # ROC-кривые

# ---- Загрузка данных ----
data(spam)
data <- spam
head(data)
str(data)
data$type <- factor(data$type) # целевая переменная: spam / nonspam

# ---- Разделение на train/test ----
set.seed(123)
train_index <- sample(1:nrow(data), 0.7 * nrow(data))
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# ---- Random Forest ----
forest <- randomForest(
    formula = type ~ .,
    data = train_data,
    ntree = 500,
    mtry = 10,
    importance = TRUE
)
print(forest)

# ---- Важность признаков ----
varImpPlot(forest)

# ---- CART дерево ----
tree <- rpart(type ~ ., data = train_data)
rpart.plot(tree) # визуализация дерева

# ---- Предсказания ----
rf_predictions <- predict(forest, test_data, type = "class")
tree_predictions <- predict(tree, test_data, type = "class")

# ---- Матрицы ошибок ----
cat("\n📊 Random Forest confusion matrix:\n")
CrossTable(x = rf_predictions, y = test_data$type, prop.chisq = FALSE)

cat("\n📊 CART Tree confusion matrix:\n")
CrossTable(x = tree_predictions, y = test_data$type, prop.chisq = FALSE)

# ---- Accuracy ----
rf_accuracy <- mean(rf_predictions == test_data$type)
tree_accuracy <- mean(tree_predictions == test_data$type)

cat("\n✅ Accuracy Random Forest:", round(rf_accuracy, 3))
cat("\n✅ Accuracy CART Tree:", round(tree_accuracy, 3))

# ---- ROC-кривые ----
rf_probs <- predict(forest, test_data, type = "prob")[, "spam"]
tree_probs <- predict(tree, test_data, type = "prob")[, "spam"]

rf_roc <- roc(test_data$type, rf_probs, levels = c("nonspam", "spam"))
tree_roc <- roc(test_data$type, tree_probs, levels = c("nonspam", "spam"))

plot(rf_roc, col = "blue", lwd = 2, main = "ROC-кривые: Random Forest vs CART")
plot(tree_roc, col = "red", lwd = 2, add = TRUE)
legend("bottomright",
    legend = c("Random Forest", "CART Tree"),
    col = c("blue", "red"), lwd = 2
)

cat("\nAUC Random Forest:", auc(rf_roc))
cat("\nAUC CART Tree:", auc(tree_roc))
