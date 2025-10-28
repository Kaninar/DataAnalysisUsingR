# №1
# Вычислить S = \Sigma^{n}_{k=3}\frac{(-9)^(3k+1)}{}
#
# страница 69

n <- scan(what = integer(), n = 1)
x <- scan(what = integer(), n = 1)
sum <- 0

for (k in 3:n) {
    prod <- 1
    for (m in 5:(k + 1))
    {
        prod <- prod * ((m^3 - 7) / (m + 2))
    }

    sum <- sum + ((-9)^(3 * k + 1) / (8 * (k + 1) * x^(3 * k + 1)) + prod)
}

sum
