diet <- data.frame(
    "name" = c("a", "b"),
    "gender" = c("M", "F"),
    "age" = c(34, 42),
    "treatment.group" = c("a", "b"),
    "weight.before" = c(101, 82),
    "weight.after" = c(90, 70)
)

diet

diet$weight.loss <- diet$weight.before - diet$weight.after

diet
