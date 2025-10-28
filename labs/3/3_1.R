input_valid <- FALSE
while (!input_valid) {
    input <- readline("Введите числа через пробел: ")
    numbers <- as.numeric(unlist(strsplit(input, " ")))

    if (any(is.na(numbers))) {
        cat("Обнаружены нечисловые значения. Попробуйте снова.\n")
    } else {
        input_valid <- TRUE
    }
}

for (num in numbers) {
    if (num < 0) {
        print(5)
    } else {
        print(num^2)
    }
}
