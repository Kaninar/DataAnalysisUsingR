# Загрузить данные о моллюсках вида abalone из репозитория:
# http://archive.ics.uci.edu/ml/machine-learning-
# databases/abalone/abalone.data. Построить однофакторную
# регрессионную модель, чтобы выявить, как зависит диаметр
# раковины от длины особи и каково прогнозное значение
# диаметра раковины моллюска  при его длине раной 2,3 см.


abalone <- read.csv("./labs/11/abalone/abalone.csv", sep = ",", header = TRUE)
head(abalone)
Length <- abalone$Length
SheelDiameter <- abalone$Diameter
plot(Length, SheelDiameter,
    col = "red", type = "p", pch = 16,
    xlab = "Length", ylab = "ShellDiameter", main = "Зависимость диаметра раковины от длины особи"
)

fregress <- lm(formula = SheelDiameter ~ Length)
fregress

abline(fregress, col = "blue", lwd = "3")

confint <- predict(fregress,
    newdata = data.frame(Length = 2.5),
    interval = "confidence"
)

confint
