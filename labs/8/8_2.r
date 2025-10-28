# 2. Задана факторная переменная A <- factor(c("b", "a", "b",
# "d", "a")), с уровнями - a, b, d, изменить уровень d на c.

A <- factor(c("b", "a", "b", "d", "a"), levels = c("a", "b", "d"))
A
levels(A)[levels(A) == "d"] <- "c"
levels(A)
