library(caret)
library(gbm)
library(dplyr)

data <- read.csv("Titanic-Dataset.csv", sep = ",")
data <- data[, c("Survived", "Pclass", "Sex", "Age", "SibSp", "Parch")]
data <- na.omit(data)
data[] <- lapply(data, function(x) if (is.character(x)) as.factor(x) else x)

set.seed(123)
trainIndex <- createDataPartition(data$Survived, p = 0.7, list = FALSE)
train <- data[trainIndex, ]
test <- data[-trainIndex, ]

gbm_model <- gbm(
    formula = Survived ~ .,
    distribution = "bernoulli",
    data = train,
    n.trees = 200,
    interaction.depth = 3,
    shrinkage = 0.05,
    n.minobsinnode = 10,
    cv.folds = 5,
    verbose = FALSE
)

best_iter <- gbm.perf(gbm_model, method = "cv")
cat("Оптимальное число деревьев:", best_iter, "\n")

pred_probs <- predict(gbm_model, newdata = test, n.trees = best_iter, type = "response")
pred_class <- ifelse(pred_probs > 0.5, "yes", "no")

conf_mat <- confusionMatrix(as.factor(pred_class), as.factor(ifelse(test$Survived == 1, "yes", "no")))
print(conf_mat)
