# 1. Загрузить фрейм данных mtcars. Отсортировать фрейм
# данных mtcars по лошадиным силам автомобиля (столбец
# hp).
data <- mtcars
orderedHp <- order(data[, "hp"])
data[ordered_hp, ]
