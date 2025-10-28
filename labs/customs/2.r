# Устанавливаем пакеты (если ещё не установлены)
install.packages("adabag")
install.packages("caret")
install.packages("e1071")
install.packages("rpart")
install.packages("ggplot2")
install.packages("lattice")
install.packages("foreach")
install.packages("doParallel")
install.packages("iterators")

library(adabag) # для AdaBoost
library(caret) # для разбиения и оценки
library(e1071)
# Загружаем встроенный датасет spam из пакета kernlab
# (альтернативно можно использовать UCI Spambase)
data(spam, package = "kernlab")
# Подготовка данных
set.seed(123)
trainIndex <- createDataPartition(spam$type, p = 0.7, list = FALSE)
train <- spam[trainIndex, ]
test <- spam[-trainIndex, ]
# Строим модель AdaBoost
ada_model <- boosting(
    type ~ ., # формула (целевой столбец "type")
    data = train,
    boos = TRUE, # включаем адаптивное обновление весов
    mfinal = 50 # количество слабых классификаторов
)
# Предсказания
pred <- predict.boosting(ada_model, newdata = test)
# Оценка качества
conf_mat <- confusionMatrix(as.factor(pred$class), as.factor(test$type))
print(conf_mat)
