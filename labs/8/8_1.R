# 1. Создать  факторную  переменную,  имеющую  четыре
# уровня: "flower", " tree", " mushroom", " berry". Включить в
# нее по три объекта, соответствующих каждому уровню.
fctr <- c("flower", "tree", "mushroom", "berry", "flower", "tree", "mushroom", "berry", "flower", "tree", "mushroom", "berry", "flower", "tree", "mushroom", "berry", "flower", "tree", "mushroom", "berry")
fctr
levels(factor(fctr))
