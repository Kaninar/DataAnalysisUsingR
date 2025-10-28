DecimalToBinary <- function(x) {
    paste(as.integer(rev(intToBits(x))), collapse = "")
}

DecimalToBinary(1)
DecimalToBinary(3)
