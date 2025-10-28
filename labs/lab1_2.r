vector_printer <- function() {
    v <- 1:20
    v
}

vector_pq <- function() {
    p <- c(13, 41, 79, 8)
    q <- c(25, 1, 79, 15)
    n <- p / q
    n
}

vector_power <- function(n, m) {
    p <- c(13, 41, 79, 8)
    q <- c(25, 1, 79, 15)
    n <- rbind(p, q)
    n <- replace(n, n < 10, NA)

    return(n)
}

vector_msm <- function() {
    v <- 1:10
    as.integer(v)

    print(min(v))
    print(max(v))
}

vector_grtr_than <- function() {
    v <- 1:10
    return(5 %in% v)
}

vector_printer()
vector_pq()
vector_power(1, 10)
vector_msm()
vector_grtr_than()
