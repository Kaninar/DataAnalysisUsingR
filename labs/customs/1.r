install.packages("gbm")
install.packages("ggplot2")
library(caret)
library(gbm)
library(kernlab)
data(spam, package = "kernlab")
spam$label <- ifelse(spam$type == "spam", 1, 0)
set.seed(123)
trainIndex <- createDataPartition(spam$label, p = 0.7, list = FALSE)
train <- spam[trainIndex, ]
test <- spam[-trainIndex, ]
gbm_model <- gbm(
    formula = label ~ . - type,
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
pred_class <- ifelse(pred_probs > 0.5, "spam", "nonspam")
conf_mat <- confusionMatrix(as.factor(pred_class), as.factor(test$type))
print(conf_mat)
